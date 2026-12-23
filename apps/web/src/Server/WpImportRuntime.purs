-- | Production runtime wiring for Phase 5 WordPress / WooCommerce migration routes & cron.
-- | Adapts `packages/wordpress` to `Morevi.Shop.WpImport.WpSourceService`, optionally
-- | transfers photos through `sharp` -> Vercel Blob when `BLOB_READ_WRITE_TOKEN` is set,
-- | and invalidates `redirects` + `catalogue` + `product:<id>` CDN tags on commit.
module Server.WpImportRuntime
  ( resolveOptionalWpImportApiEnv
  , resolveWpImportApiEnv
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (trim)
import Data.Traversable (traverse)
import Effect.Aff (Aff)
import Morevi.Shop.Import (FetchChunkOutcome(..))
import Morevi.Shop.Types (CacheService)
import Morevi.Shop.WpImport (WpIdService, WpSourceService)
import Morevi.WordPress (WpCustomerSource, WpOrderSource, WpProductSource)
import Server.Cache (invalidateCacheTagsAff)
import Server.Crypto (randomHex)
import Server.Image (BlobPhotoConfig, transferPhotoIfConfigured)
import Server.ShopAdapters (liveClockService)
import Server.ShopApi (authorizeAdminRequest)
import Server.ShopRuntime (resolveShopApiEnv)
import Server.WpImportApi (WpImportApiEnv)
import TanStack.Start
  ( ApiRequest
  , ApiResponse
  , HttpStatus(..)
  , ServerM
  , getServerEnv
  , jsonResponse
  , withResponseHeader
  )
import Turso (Database)
import Turso.WpImport (existingWpProductIds, wpImportDatabaseService)
import WordPress
  ( WpChunkBudget
  , WpChunkStopReason(..)
  , WpConfig
  , WpCustomer
  , WpOrder
  , WpProduct
  , decodeImportCursor
  , defaultChunkBudget
  , defaultConfig
  , encodeImportCursor
  , fetchImportChunk
  , isRetryableError
  , validateConfig
  )

defaultBlobApiBaseUrl :: String
defaultBlobApiBaseUrl = "https://blob.vercel-storage.com"

wpCacheService :: CacheService
wpCacheService =
  { invalidateProducts: \pids ->
      void (invalidateCacheTagsAff ([ "catalogue", "redirects" ] <> map ("product:" <> _) pids))
  }

liveWpIdService :: WpIdService
liveWpIdService =
  { newRunId: map ("wpimp_" <> _) (randomHex 16)
  , newLeaseToken: map ("wplse_" <> _) (randomHex 16)
  , newProductId: map ("wpprd_" <> _) (randomHex 16)
  , newCategoryId: map ("wpcat_" <> _) (randomHex 12)
  , newLegacyOrderId: map ("wpleg_" <> _) (randomHex 16)
  }

wpSourceFromConfig :: Database -> WpConfig -> WpChunkBudget -> BlobPhotoConfig -> WpSourceService
wpSourceFromConfig db cfg budget blobCfg =
  { fetchChunk: \{ cursor } -> case decodeImportCursor cursor of
      Left err ->
        pure
          { products: []
          , customers: []
          , orders: []
          , nextCursor: cursor
          , outcome: FetchFatalError ("Invalid WordPress import cursor: " <> err)
          }
      Right parsedCursor -> do
        res <- fetchImportChunk cfg budget parsedCursor
        existingIds <- existingWpProductIds db (map _.id res.products)
        products <- traverse (\p -> toProductSource blobCfg (Array.elem p.id existingIds) p) res.products
        let
          customers = map toCustomerSource res.customers
          orders = map toOrderSource res.orders
          outcome = case res.stopReason of
            WpChunkCompleted -> FetchCompleted
            WpChunkPageBudgetReached -> FetchPausedRetryable "page_budget_reached"
            WpChunkTimeBudgetReached -> FetchPausedRetryable "time_budget_reached"
            WpChunkError err ->
              if isRetryableError err then
                FetchPausedRetryable (show err)
              else
                FetchFatalError (show err)
        pure
          { products
          , customers
          , orders
          , nextCursor: encodeImportCursor res.nextCursor
          , outcome
          }
  }

toProductSource :: BlobPhotoConfig -> Boolean -> WpProduct -> Aff WpProductSource
toProductSource blobCfg alreadyImported p = do
  imageUrls <-
    if alreadyImported then
      pure (map _.src p.images)
    else
      Array.mapWithIndex (\idx img -> { idx, src: img.src }) p.images # traverse \entry ->
        transferPhotoIfConfigured blobCfg
          { wpProductId: p.id
          , index: entry.idx
          , sourceUrl: entry.src
          }
  pure
    { legacyWpId: p.id
    , name: p.name
    , slug: p.slug
    , permalink: p.permalink
    , status: p.status
    , shortDescription: p.shortDescription
    , description: p.description
    , price: p.price
    , regularPrice: p.regularPrice
    , manageStock: p.manageStock
    , stockQuantity: p.stockQuantity
    , stockStatus: p.stockStatus
    , imageUrls
    , categories: map (\c -> { name: c.name, slug: c.slug }) p.categories
    }

toCustomerSource :: WpCustomer -> WpCustomerSource
toCustomerSource c =
  { legacyWpId: c.id
  , email: c.email
  , firstName: c.firstName
  , lastName: c.lastName
  , phone: c.phone
  }

toOrderSource :: WpOrder -> WpOrderSource
toOrderSource o =
  { legacyWpId: o.id
  , number: o.number
  , status: o.status
  , currency: o.currency
  , total: o.total
  , customerEmail: o.customerEmail
  , customerName: o.customerName
  , customerPhone: o.customerPhone
  , items: o.items
  }

-- | Resolves `WpImportApiEnv` for admin WordPress migration endpoints.
resolveWpImportApiEnv :: ApiRequest -> ServerM (Either ApiResponse WpImportApiEnv)
resolveWpImportApiEnv request = do
  mDbUrl <- getNonEmptyEnv "TURSO_DATABASE_URL"
  case mDbUrl of
    Nothing ->
      pure
        $ Left
        $ withResponseHeader "cache-control" "no-store"
        $ jsonResponse StatusServiceUnavailable
            { ok: false
            , error: "database_not_configured"
            , message: "TURSO_DATABASE_URL is not configured"
            }
    Just url -> do
      eShopEnv <- resolveShopApiEnv request
      case eShopEnv of
        Left errRes -> pure (Left errRes)
        Right shopEnv -> do
          authToken <- fromMaybe "" <$> getServerEnv "TURSO_AUTH_TOKEN"
          let db = { url, authToken }
          env <- buildWpImportApiEnv db (authorizeAdminRequest shopEnv)
          pure (Right env)

-- | Resolves `WpImportApiEnv` for `/api/cron` ONLY when `TURSO_DATABASE_URL`, `WP_HOST`,
-- | `WP_KEY`, and `WP_SECRET` are all configured.
resolveOptionalWpImportApiEnv :: ApiRequest -> ServerM (Maybe WpImportApiEnv)
resolveOptionalWpImportApiEnv request = do
  mDbUrl <- getNonEmptyEnv "TURSO_DATABASE_URL"
  mHost <- getNonEmptyEnv "WP_HOST"
  mKey <- getNonEmptyEnv "WP_KEY"
  mSecret <- getNonEmptyEnv "WP_SECRET"
  case mDbUrl, mHost, mKey, mSecret of
    Just url, Just _, Just _, Just _ -> do
      authToken <- fromMaybe "" <$> getServerEnv "TURSO_AUTH_TOKEN"
      let db = { url, authToken }
      eShopEnv <- resolveShopApiEnv request
      let
        adminCheck = case eShopEnv of
          Right shopEnv -> authorizeAdminRequest shopEnv
          Left errRes -> \_ -> pure (Left errRes)
      Just <$> buildWpImportApiEnv db adminCheck
    _, _, _, _ -> pure Nothing

buildWpImportApiEnv
  :: { url :: String, authToken :: String }
  -> ({ cookieHeader :: Maybe String, authHeader :: Maybe String } -> Aff (Either ApiResponse Unit))
  -> ServerM WpImportApiEnv
buildWpImportApiEnv db isAdminAuth = do
  host <- fromMaybe "" <$> getNonEmptyEnv "WP_HOST"
  consumerKey <- fromMaybe "" <$> getNonEmptyEnv "WP_KEY"
  consumerSecret <- fromMaybe "" <$> getNonEmptyEnv "WP_SECRET"
  maxPages <- fromMaybe defaultChunkBudget.maxPages <<< (_ >>= Int.fromString) <$> getNonEmptyEnv "WP_MAX_PAGES"
  defaultPerPage <- clamp 1 100 <<< fromMaybe 50 <<< (_ >>= Int.fromString) <$> getNonEmptyEnv "WP_PER_PAGE"
  blobToken <- getNonEmptyEnv "BLOB_READ_WRITE_TOKEN"
  blobBaseUrl <- fromMaybe defaultBlobApiBaseUrl <$> getNonEmptyEnv "BLOB_API_BASE_URL"
  let
    cfg = defaultConfig { host, consumerKey, consumerSecret }
    budget = defaultChunkBudget { maxPages = max 1 maxPages }
    blobCfg = { token: blobToken, apiBaseUrl: blobBaseUrl, maxDimension: 1200 }
    wpConfigured = case validateConfig cfg of
      Right _ -> true
      Left _ -> false
  pure
    { services:
        { db: wpImportDatabaseService db
        , wp: wpSourceFromConfig db cfg budget blobCfg
        , clock: liveClockService
        , ids: liveWpIdService
        , cache: wpCacheService
        }
    , wpConfigured
    , wpHost: cfg.host
    , defaultPerPage
    , isAdminAuth
    }

getNonEmptyEnv :: String -> ServerM (Maybe String)
getNonEmptyEnv name = do
  mVal <- getServerEnv name
  pure case mVal of
    Just v | trim v /= "" -> Just (trim v)
    _ -> Nothing
