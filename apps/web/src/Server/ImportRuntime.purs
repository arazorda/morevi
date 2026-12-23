-- | Production runtime wiring for Phase 4 Discogs import & draft review API routes.
-- | Adapts `Discogs.DiscogsClient` to `Morevi.Shop.Import.DiscogsSourceService` and plugs
-- | in `Turso.Import` + `Server.ShopRuntime`'s admin auth guard.
module Server.ImportRuntime
  ( discogsSourceFromClient
  , resolveImportApiEnv
  , resolveOptionalImportApiEnv
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (trim)
import Discogs
  ( ChunkBudget
  , ChunkStopReason(..)
  , DiscogsClient
  , ImportedItem
  , decodeImportCursor
  , defaultApiBaseUrl
  , defaultChunkBudget
  , defaultConfig
  , encodeImportCursor
  , importFolderChunk
  , isRetryableError
  , listFolders
  , newClient
  )
import Effect.Aff (Aff)
import Morevi.Discogs (DiscogsDraftSource)
import Morevi.Shop.Import (DiscogsSourceService, FetchChunkOutcome(..), ImportIdService)
import Server.Crypto (randomHex)
import Server.ImportApi (ImportApiEnv)
import Server.ShopAdapters (liveCacheService, liveClockService)
import Server.ShopApi (authorizeAdminRequest)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( ApiRequest
  , ApiResponse
  , HttpStatus(..)
  , ServerM
  , getServerEnv
  , jsonResponse
  , withResponseHeader
  )
import Turso.Import (importDatabaseService, importQueries)

defaultDiscogsUsername :: String
defaultDiscogsUsername = "MoreviTBS"

defaultDiscogsUserAgent :: String
defaultDiscogsUserAgent = "MoreviShop/1.0 +https://morevi.ge"

-- | Adapts `Discogs.DiscogsClient` into the pure `DiscogsSourceService` contract used by
-- | `Morevi.Shop.Import`, preserving release cover/gallery image URLs and YouTube video links.
discogsSourceFromClient :: DiscogsClient -> ChunkBudget -> DiscogsSourceService
discogsSourceFromClient client budget =
  { fetchChunk: \{ cursor } -> case decodeImportCursor cursor of
      Left err ->
        pure
          { items: []
          , nextCursor: cursor
          , outcome: FetchFatalError ("Invalid Discogs import cursor: " <> err)
          }
      Right parsedCursor -> do
        res <- importFolderChunk client budget parsedCursor
        let
          outcome = case res.stopReason of
            Completed -> FetchCompleted
            RequestBudgetReached -> FetchPausedRetryable "request_budget_reached"
            TimeBudgetReached -> FetchPausedRetryable "time_budget_reached"
            RateLimitHeadroomReached { remaining } ->
              FetchPausedRetryable ("rate_limit_headroom:" <> show remaining)
            RateLimitedStop { retryAfterSeconds } ->
              FetchPausedRetryable ("rate_limited:" <> show (fromMaybe 60 retryAfterSeconds))
            ChunkError err ->
              if isRetryableError err then
                FetchPausedRetryable (show err)
              else
                FetchFatalError (show err)
        pure
          { items: map toDraftSource res.items
          , nextCursor: encodeImportCursor res.nextCursor
          , outcome
          }
  }

toDraftSource :: ImportedItem -> DiscogsDraftSource
toDraftSource { collectionItem: ci, release: mRel } =
  let
    basic = ci.basicInfo
  in
    case mRel of
      Nothing ->
        { releaseId: ci.releaseId
        , instanceId: ci.instanceId
        , folderId: ci.folderId
        , title: basic.title
        , year: basic.year
        , country: Nothing
        , artists: basic.artists
        , labels: basic.labels
        , formats: basic.formats
        , genres: basic.genres
        , styles: basic.styles
        , notes: ci.notes
        , tracklist: []
        , images: []
        , coverImage: basic.coverImage
        , thumb: basic.thumb
        , videos: []
        }
      Just rel ->
        { releaseId: ci.releaseId
        , instanceId: ci.instanceId
        , folderId: ci.folderId
        , title: if trim rel.title /= "" then rel.title else basic.title
        , year: case rel.year of
            Just y -> Just y
            Nothing -> basic.year
        , country: rel.country
        , artists: if Array.null rel.artists then basic.artists else rel.artists
        , labels: if Array.null rel.labels then basic.labels else rel.labels
        , formats: if Array.null rel.formats then basic.formats else rel.formats
        , genres: if Array.null rel.genres then basic.genres else rel.genres
        , styles: if Array.null rel.styles then basic.styles else rel.styles
        , notes: ci.notes
        , tracklist: rel.tracklist
        , images: map (\img -> { imageType: img.imageType, uri: img.uri }) rel.images
        , coverImage: basic.coverImage
        , thumb: basic.thumb
        , videos: map (\v -> { uri: v.uri, title: v.title }) rel.videos
        }

liveImportIdService :: ImportIdService
liveImportIdService =
  { newRunId: map ("imp_" <> _) (randomHex 16)
  , newLeaseToken: map ("lse_" <> _) (randomHex 16)
  , newProductId: map ("prd_" <> _) (randomHex 16)
  , newCategoryId: map ("cat_" <> _) (randomHex 12)
  }

-- | Resolves `ImportApiEnv` for admin Discogs & draft endpoints. Returns `503` if Turso is
-- | not configured; Discogs API calls return `503` if `DISCOGS_TOKEN` is missing while draft
-- | review/editing/publishing still works with Turso alone.
resolveImportApiEnv :: ApiRequest -> ServerM (Either ApiResponse ImportApiEnv)
resolveImportApiEnv request = do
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
          env <- buildImportApiEnv db (authorizeAdminRequest shopEnv)
          pure (Right env)

-- | Resolves `ImportApiEnv` for `/api/cron` ONLY when both `TURSO_DATABASE_URL` and
-- | `DISCOGS_TOKEN` are configured (leaving skeleton tests without Discogs unaffected).
resolveOptionalImportApiEnv :: ApiRequest -> ServerM (Maybe ImportApiEnv)
resolveOptionalImportApiEnv request = do
  mDbUrl <- getNonEmptyEnv "TURSO_DATABASE_URL"
  mToken <- getNonEmptyEnv "DISCOGS_TOKEN"
  case mDbUrl, mToken of
    Just url, Just _ -> do
      authToken <- fromMaybe "" <$> getServerEnv "TURSO_AUTH_TOKEN"
      let db = { url, authToken }
      eShopEnv <- resolveShopApiEnv request
      let
        adminCheck = case eShopEnv of
          Right shopEnv -> authorizeAdminRequest shopEnv
          Left errRes -> \_ -> pure (Left errRes)
      Just <$> buildImportApiEnv db adminCheck
    _, _ -> pure Nothing

buildImportApiEnv
  :: { url :: String, authToken :: String }
  -> ({ cookieHeader :: Maybe String, authHeader :: Maybe String } -> Aff (Either ApiResponse Unit))
  -> ServerM ImportApiEnv
buildImportApiEnv db isAdminAuth = do
  token <- fromMaybe "" <$> getNonEmptyEnv "DISCOGS_TOKEN"
  defaultUsername <- fromMaybe defaultDiscogsUsername <$> getNonEmptyEnv "DISCOGS_USERNAME"
  userAgent <- fromMaybe defaultDiscogsUserAgent <$> getNonEmptyEnv "DISCOGS_USER_AGENT"
  apiBaseUrl <- fromMaybe defaultApiBaseUrl <$> getNonEmptyEnv "DISCOGS_API_BASE_URL"
  maxRequests <- fromMaybe defaultChunkBudget.maxRequests <<< (_ >>= Int.fromString) <$> getNonEmptyEnv "DISCOGS_MAX_REQUESTS"
  minRemaining <- fromMaybe defaultChunkBudget.minRemainingRateLimit <<< (_ >>= Int.fromString) <$> getNonEmptyEnv "DISCOGS_MIN_REMAINING"
  defaultPerPage <- clamp 1 100 <<< fromMaybe 50 <<< (_ >>= Int.fromString) <$> getNonEmptyEnv "DISCOGS_PER_PAGE"
  let
    config = (defaultConfig { token, userAgent }) { apiBaseUrl = apiBaseUrl }
    client = newClient config
    budget = defaultChunkBudget
      { maxRequests = max 1 maxRequests
      , minRemainingRateLimit = max 0 minRemaining
      }
  pure
    { services:
        { db: importDatabaseService db
        , discogs: discogsSourceFromClient client budget
        , clock: liveClockService
        , ids: liveImportIdService
        , cache: liveCacheService
        }
    , queries: importQueries db
    , listFolders: \username -> map (map _.value) (listFolders client username)
    , discogsConfigured: trim token /= ""
    , defaultUsername
    , defaultPerPage
    , isAdminAuth
    }

getNonEmptyEnv :: String -> ServerM (Maybe String)
getNonEmptyEnv name = do
  mVal <- getServerEnv name
  pure case mVal of
    Just v | trim v /= "" -> Just (trim v)
    _ -> Nothing
