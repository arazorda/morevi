-- | Resumable, single-runner WordPress / WooCommerce import workflow in `Aff` over
-- | service records (zero driver or npm imports so `purs-prove --backend-es` can explore
-- | every concurrent interleaving and crash point).
-- | Imports products (with `301` old-URL redirects), customers, and historical `legacy_orders`
-- | while guaranteeing historical orders never touch live `orders`, `outbox`, or `products.stock`.
module Morevi.Shop.WpImport
  ( CommitWpChunkInput
  , CommitWpChunkResult
  , FetchedWpChunk
  , WpIdService
  , WpImportDatabaseService
  , WpImportServices
  , WpOrderInsertInput
  , WpProductInsertInput
  , WpSourceService
  , cancelWordPressImport
  , startWordPressImport
  , stepWordPressImport
  , wordpressImportSource
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Effect.Aff (Aff, attempt)
import Morevi.Discogs (trimAscii)
import Morevi.Shop.Import
  ( CommitChunkOutcome(..)
  , FetchChunkOutcome(..)
  , ImportRunRecord
  , ImportRunState(..)
  , NewImportRun
  , StartImportError(..)
  , StepImportResult(..)
  , importLeaseDuration
  )
import Morevi.Shop.Types (CacheService, ClockService)
import Morevi.Time (Timestamp)
import Morevi.Time as Time
import Morevi.WordPress
  ( MappedWpCustomer
  , MappedWpLegacyOrder
  , MappedWpProduct
  , RedirectEntry
  , WpCustomerSource
  , WpOrderSource
  , WpProductSource
  , mapWpCustomer
  , mapWpOrder
  , mapWpProduct
  , staticWpRedirects
  )

wordpressImportSource :: String
wordpressImportSource = "wordpress"

type WpProductInsertInput =
  { productId :: String
  , product :: MappedWpProduct
  , categoryIds :: Array { slug :: String, id :: String, name :: String }
  }

type WpOrderInsertInput =
  { orderId :: String
  , order :: MappedWpLegacyOrder
  }

type FetchedWpChunk =
  { products :: Array WpProductSource
  , customers :: Array WpCustomerSource
  , orders :: Array WpOrderSource
  , nextCursor :: String
  , outcome :: FetchChunkOutcome
  }

type CommitWpChunkInput =
  { runId :: String
  , leaseToken :: String
  , products :: Array WpProductInsertInput
  , customers :: Array MappedWpCustomer
  , orders :: Array WpOrderInsertInput
  , staticRedirects :: Array RedirectEntry
  , nextCursor :: String
  , nextState :: ImportRunState
  , lastError :: String
  , now :: Timestamp
  }

type CommitWpChunkResult =
  { outcome :: CommitChunkOutcome
  , created :: Int
  , skipped :: Int
  , createdProductIds :: Array String
  , wroteRedirects :: Boolean
  }

type WpImportDatabaseService =
  { startImportRun :: NewImportRun -> Aff (Either StartImportError ImportRunRecord)
  , claimImportChunk ::
      { source :: String
      , leaseToken :: String
      , now :: Timestamp
      , leasedUntil :: Timestamp
      }
      -> Aff (Maybe ImportRunRecord)
  , commitWpChunk :: CommitWpChunkInput -> Aff CommitWpChunkResult
  , cancelImportRun ::
      { runId :: String
      , reason :: String
      , now :: Timestamp
      }
      -> Aff (Maybe ImportRunRecord)
  , findActiveImportRun :: String -> Aff (Maybe ImportRunRecord)
  , listImportRuns :: { source :: String, limit :: Int } -> Aff (Array ImportRunRecord)
  }

type WpSourceService =
  { fetchChunk :: { cursor :: String } -> Aff FetchedWpChunk
  }

type WpIdService =
  { newRunId :: Aff String
  , newLeaseToken :: Aff String
  , newProductId :: Aff String
  , newCategoryId :: Aff String
  , newLegacyOrderId :: Aff String
  }

type WpImportServices =
  { db :: WpImportDatabaseService
  , wp :: WpSourceService
  , clock :: ClockService
  , ids :: WpIdService
  , cache :: CacheService
  }

-- | Starts a new WordPress migration run. Enforces at most one active `"wordpress"` run via
-- | `UNIQUE (active_source)` without blocking a concurrent `"discogs"` run.
startWordPressImport
  :: WpImportServices
  -> { host :: String, initialCursor :: String }
  -> Aff (Either StartImportError ImportRunRecord)
startWordPressImport services { host, initialCursor } =
  let
    cleanHost = trimAscii host
    cleanCursor = trimAscii initialCursor
  in
    if cleanHost == "" then
      pure (Left (ImportInvalidInput "WordPress host must not be empty"))
    else if cleanCursor == "" then
      pure (Left (ImportInvalidInput "Initial cursor must not be empty"))
    else do
      runId <- services.ids.newRunId
      now <- services.clock.now
      services.db.startImportRun
        { id: runId
        , source: wordpressImportSource
        , username: cleanHost
        , folderId: 0
        , initialCursor: cleanCursor
        , now
        }

-- | Advances an active WordPress import by one bounded chunk:
-- | cheap read fast-path -> 5-minute lease -> HTTP fetch outside DB -> atomic fenced batch
-- | commit -> best-effort CDN invalidation if products or redirects changed.
stepWordPressImport :: WpImportServices -> Aff StepImportResult
stepWordPressImport services = do
  mInitialActive <- services.db.findActiveImportRun wordpressImportSource
  case mInitialActive of
    Nothing -> pure StepNoActiveRun
    Just _ -> do
      now <- services.clock.now
      leaseToken <- services.ids.newLeaseToken
      let leasedUntil = Time.addDuration now importLeaseDuration
      mClaimed <- services.db.claimImportChunk
        { source: wordpressImportSource
        , leaseToken
        , now
        , leasedUntil
        }
      case mClaimed of
        Nothing -> do
          mActive <- services.db.findActiveImportRun wordpressImportSource
          pure case mActive of
            Just _ -> StepBusy
            Nothing -> StepNoActiveRun
        Just run -> do
          chunk <- services.wp.fetchChunk { cursor: run.cursor }
          products <- traverse prepareProduct chunk.products
          let customers = Array.mapMaybe mapWpCustomer chunk.customers
          orders <- traverse prepareOrder chunk.orders
          let
            nextState = case chunk.outcome of
              FetchCompleted -> ImportCompleted
              FetchPausedRetryable _ -> ImportRunning
              FetchFatalError _ -> ImportFailed
            lastError = case chunk.outcome of
              FetchCompleted -> ""
              FetchPausedRetryable msg -> msg
              FetchFatalError msg -> msg
          commitNow <- services.clock.now
          committed <- services.db.commitWpChunk
            { runId: run.id
            , leaseToken
            , products
            , customers
            , orders
            , staticRedirects: staticWpRedirects
            , nextCursor: chunk.nextCursor
            , nextState
            , lastError
            , now: commitNow
            }
          case committed.outcome of
            CommitLeaseLost -> pure StepLeaseLost
            CommitApplied updatedRun -> do
              when (not (Array.null committed.createdProductIds) || committed.wroteRedirects) do
                void (attempt (services.cache.invalidateProducts committed.createdProductIds))
              pure $ StepProgressed
                { run: updatedRun
                , chunkCreated: committed.created
                , chunkSkipped: committed.skipped
                , outcome: chunk.outcome
                }
  where
  prepareProduct :: WpProductSource -> Aff WpProductInsertInput
  prepareProduct src = do
    let product = mapWpProduct src
    productId <- services.ids.newProductId
    categoryIds <- traverse
      ( \cat -> do
          catId <- services.ids.newCategoryId
          pure { slug: cat.slug, id: catId, name: cat.name }
      )
      product.categories
    pure { productId, product, categoryIds }

  prepareOrder :: WpOrderSource -> Aff WpOrderInsertInput
  prepareOrder src = do
    orderId <- services.ids.newLegacyOrderId
    pure { orderId, order: mapWpOrder src }

-- | Cancels a running WordPress import and clears its `active_source` lock immediately.
cancelWordPressImport
  :: WpImportServices
  -> { runId :: String, reason :: String }
  -> Aff (Maybe ImportRunRecord)
cancelWordPressImport services { runId, reason } = do
  now <- services.clock.now
  let cleanReason = if trimAscii reason == "" then "Cancelled by admin" else trimAscii reason
  services.db.cancelImportRun { runId, reason: cleanReason, now }
