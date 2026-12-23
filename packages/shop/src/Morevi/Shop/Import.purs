-- | Resumable, single-runner Discogs collection import workflow and draft publishing in `Aff`
-- | over service records (zero driver or npm imports so `purs-prove --backend-es` can explore
-- | every concurrent interleaving and crash point).
module Morevi.Shop.Import
  ( CommitChunkInput
  , CommitChunkOutcome(..)
  , DiscogsSourceService
  , DraftInsertInput
  , FetchChunkOutcome(..)
  , FetchedImportChunk
  , ImportDatabaseService
  , ImportIdService
  , ImportRunRecord
  , ImportRunState(..)
  , ImportServices
  , NewImportRun
  , PublishDraftError(..)
  , StartImportError(..)
  , StepImportResult(..)
  , cancelDiscogsImport
  , discogsImportSource
  , importLeaseDuration
  , publishDraftProduct
  , startDiscogsImport
  , stepDiscogsImport
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Effect.Aff (Aff, attempt)
import Morevi.Discogs (DiscogsDraftSource, DraftProduct, PublishError, mapDiscogsItemToDraft, trimAscii)
import Morevi.Shop.Types (CacheService, ClockService)
import Morevi.Time (Duration, Timestamp)
import Morevi.Time as Time

-- | Source identifier stored in `import_runs.source` and `import_runs.active_source`.
discogsImportSource :: String
discogsImportSource = "discogs"

-- | Lease duration for an active chunk worker. Matches Vercel's default 5-minute function
-- | timeout so a crashed runner's lease expires cleanly and the next cron tick resumes.
importLeaseDuration :: Duration
importLeaseDuration = Time.minutes 5.0

data ImportRunState
  = ImportRunning
  | ImportCompleted
  | ImportFailed

derive instance Eq ImportRunState
derive instance Ord ImportRunState

instance Show ImportRunState where
  show = case _ of
    ImportRunning -> "ImportRunning"
    ImportCompleted -> "ImportCompleted"
    ImportFailed -> "ImportFailed"

type ImportRunRecord =
  { id :: String
  , source :: String
  , username :: String
  , folderId :: Int
  , state :: ImportRunState
  , cursor :: String
  , processedCount :: Int
  , createdCount :: Int
  , skippedCount :: Int
  , leaseToken :: Maybe String
  , leasedUntil :: Maybe Timestamp
  , lastError :: String
  , startedAt :: Timestamp
  , updatedAt :: Timestamp
  }

data StartImportError
  = ImportAlreadyRunning
  | ImportInvalidInput String

derive instance Eq StartImportError

instance Show StartImportError where
  show = case _ of
    ImportAlreadyRunning -> "ImportAlreadyRunning"
    ImportInvalidInput msg -> "ImportInvalidInput " <> show msg

data FetchChunkOutcome
  = FetchCompleted
  | FetchPausedRetryable String
  | FetchFatalError String

derive instance Eq FetchChunkOutcome

instance Show FetchChunkOutcome where
  show = case _ of
    FetchCompleted -> "FetchCompleted"
    FetchPausedRetryable msg -> "FetchPausedRetryable " <> show msg
    FetchFatalError msg -> "FetchFatalError " <> show msg

type FetchedImportChunk =
  { items :: Array DiscogsDraftSource
  , nextCursor :: String
  , outcome :: FetchChunkOutcome
  }

data CommitChunkOutcome
  = CommitApplied ImportRunRecord
  | CommitLeaseLost

derive instance Eq CommitChunkOutcome

instance Show CommitChunkOutcome where
  show = case _ of
    CommitApplied run -> "CommitApplied " <> show run.id
    CommitLeaseLost -> "CommitLeaseLost"

data StepImportResult
  = StepNoActiveRun
  | StepBusy
  | StepProgressed
      { run :: ImportRunRecord
      , chunkCreated :: Int
      , chunkSkipped :: Int
      , outcome :: FetchChunkOutcome
      }
  | StepLeaseLost

derive instance Eq StepImportResult

instance Show StepImportResult where
  show = case _ of
    StepNoActiveRun -> "StepNoActiveRun"
    StepBusy -> "StepBusy"
    StepProgressed r ->
      "StepProgressed { run: "
        <> show r.run.id
        <> ", created: "
        <> show r.chunkCreated
        <> ", skipped: "
        <> show r.chunkSkipped
        <> ", outcome: "
        <> show r.outcome
        <> " }"
    StepLeaseLost -> "StepLeaseLost"

data PublishDraftError
  = PublishDraftNotFound
  | PublishDraftInvalid PublishError

derive instance Eq PublishDraftError

instance Show PublishDraftError where
  show = case _ of
    PublishDraftNotFound -> "PublishDraftNotFound"
    PublishDraftInvalid err -> "PublishDraftInvalid (" <> show err <> ")"

type NewImportRun =
  { id :: String
  , source :: String
  , username :: String
  , folderId :: Int
  , initialCursor :: String
  , now :: Timestamp
  }

type DraftInsertInput =
  { productId :: String
  , draft :: DraftProduct
  , categoryIds :: Array { slug :: String, id :: String, name :: String }
  }

type CommitChunkInput =
  { runId :: String
  , leaseToken :: String
  , drafts :: Array DraftInsertInput
  , nextCursor :: String
  , nextState :: ImportRunState
  , lastError :: String
  , now :: Timestamp
  }

type ImportDatabaseService =
  { startImportRun :: NewImportRun -> Aff (Either StartImportError ImportRunRecord)
  , claimImportChunk ::
      { source :: String
      , leaseToken :: String
      , now :: Timestamp
      , leasedUntil :: Timestamp
      }
      -> Aff (Maybe ImportRunRecord)
  , commitImportChunk ::
      CommitChunkInput
      -> Aff { outcome :: CommitChunkOutcome, created :: Int, skipped :: Int }
  , cancelImportRun ::
      { runId :: String
      , reason :: String
      , now :: Timestamp
      }
      -> Aff (Maybe ImportRunRecord)
  , findActiveImportRun :: String -> Aff (Maybe ImportRunRecord)
  , listImportRuns :: { source :: String, limit :: Int } -> Aff (Array ImportRunRecord)
  , publishDraft :: { productId :: String, now :: Timestamp } -> Aff (Either PublishDraftError Unit)
  }

type DiscogsSourceService =
  { fetchChunk ::
      { username :: String
      , folderId :: Int
      , cursor :: String
      }
      -> Aff FetchedImportChunk
  }

type ImportIdService =
  { newRunId :: Aff String
  , newLeaseToken :: Aff String
  , newProductId :: Aff String
  , newCategoryId :: Aff String
  }

type ImportServices =
  { db :: ImportDatabaseService
  , discogs :: DiscogsSourceService
  , clock :: ClockService
  , ids :: ImportIdService
  , cache :: CacheService
  }

-- | Starts a new Discogs collection import run. Enforces at most one active Discogs run at
-- | a time via the database `UNIQUE (active_source)` constraint.
startDiscogsImport
  :: ImportServices
  -> { username :: String, folderId :: Int, initialCursor :: String }
  -> Aff (Either StartImportError ImportRunRecord)
startDiscogsImport services { username, folderId, initialCursor } =
  let
    cleanUser = trimAscii username
    cleanCursor = trimAscii initialCursor
  in
    if cleanUser == "" then
      pure (Left (ImportInvalidInput "Discogs username must not be empty"))
    else if folderId < 0 then
      pure (Left (ImportInvalidInput "Discogs folderId must be non-negative"))
    else if cleanCursor == "" then
      pure (Left (ImportInvalidInput "Initial cursor must not be empty"))
    else do
      runId <- services.ids.newRunId
      now <- services.clock.now
      services.db.startImportRun
        { id: runId
        , source: discogsImportSource
        , username: cleanUser
        , folderId
        , initialCursor: cleanCursor
        , now
        }

-- | Checks for an active Discogs import with a cheap read first (avoiding idle write
-- | transactions on every 1-minute cron tick), then claims a lease on the active run,
-- | fetches one bounded chunk from Discogs outside any DB transaction, maps each release to
-- | a `ProductDraft`, and commits all new drafts + cursor advancement + lease release in one
-- | single atomic batch guarded by `leaseToken`.
stepDiscogsImport :: ImportServices -> Aff StepImportResult
stepDiscogsImport services = do
  mInitialActive <- services.db.findActiveImportRun discogsImportSource
  case mInitialActive of
    Nothing -> pure StepNoActiveRun
    Just _ -> do
      now <- services.clock.now
      leaseToken <- services.ids.newLeaseToken
      let leasedUntil = Time.addDuration now importLeaseDuration
      mClaimed <- services.db.claimImportChunk
        { source: discogsImportSource
        , leaseToken
        , now
        , leasedUntil
        }
      case mClaimed of
        Nothing -> do
          mActive <- services.db.findActiveImportRun discogsImportSource
          pure case mActive of
            Just _ -> StepBusy
            Nothing -> StepNoActiveRun
        Just run -> do
          chunk <- services.discogs.fetchChunk
            { username: run.username
            , folderId: run.folderId
            , cursor: run.cursor
            }
          drafts <- traverse prepareDraft chunk.items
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
          committed <- services.db.commitImportChunk
            { runId: run.id
            , leaseToken
            , drafts
            , nextCursor: chunk.nextCursor
            , nextState
            , lastError
            , now: commitNow
            }
          pure case committed.outcome of
            CommitLeaseLost -> StepLeaseLost
            CommitApplied updatedRun ->
              StepProgressed
                { run: updatedRun
                , chunkCreated: committed.created
                , chunkSkipped: committed.skipped
                , outcome: chunk.outcome
                }
  where
  prepareDraft :: DiscogsDraftSource -> Aff DraftInsertInput
  prepareDraft src = do
    let draft = mapDiscogsItemToDraft src
    productId <- services.ids.newProductId
    categoryIds <- traverse
      ( \cat -> do
          catId <- services.ids.newCategoryId
          pure { slug: cat.slug, id: catId, name: cat.name }
      )
      draft.categories
    pure { productId, draft, categoryIds }

-- | Cancels a running Discogs import and immediately clears its `active_source` lock.
cancelDiscogsImport
  :: ImportServices
  -> { runId :: String, reason :: String }
  -> Aff (Maybe ImportRunRecord)
cancelDiscogsImport services { runId, reason } = do
  now <- services.clock.now
  let cleanReason = if trimAscii reason == "" then "Cancelled by admin" else trimAscii reason
  services.db.cancelImportRun { runId, reason: cleanReason, now }

-- | Publishes a reviewed draft (`draft` -> `active`), enforcing a positive price and non-empty
-- | title, then invalidates `catalogue` and `product:<id>` CDN cache tags best-effort.
publishDraftProduct :: ImportServices -> String -> Aff (Either PublishDraftError Unit)
publishDraftProduct services productId = do
  now <- services.clock.now
  res <- services.db.publishDraft { productId, now }
  case res of
    Left err -> pure (Left err)
    Right unit -> do
      void (attempt (services.cache.invalidateProducts [ productId ]))
      pure (Right unit)
