-- | Faithful `Proof.Turso` database model and mock Discogs source for concurrent,
-- | crash-anywhere `EveryOrder` checks of `Morevi.Shop.Import`.
-- | Every write is a single `Applicative` `Batch` matching the exact statement order and
-- | SQLite constraints of `Turso.Import` (`0002_discogs_import`).
module Morevi.Shop.ImportWorld
  ( CategoryRow
  , DiscogsMockMode(..)
  , DiscogsMockState
  , ImportProductRow
  , ImportRunRow
  , ImportWorld
  , ProductCategoryRow
  , advanceImportClock
  , importServicesOf
  , importServicesWithLostDbAnswers
  , newImportWorld
  , setDiscogsMode
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, throwError)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Morevi.Discogs
  ( DiscogsDraftSource
  , ProductStatus(..)
  , RecordCondition
  , canPublishDraft
  )
import Morevi.Money (Money, toTetri)
import Morevi.Shop.Import
  ( CommitChunkOutcome(..)
  , DiscogsSourceService
  , DraftInsertInput
  , FetchChunkOutcome(..)
  , ImportDatabaseService
  , ImportIdService
  , ImportRunRecord
  , ImportRunState(..)
  , ImportServices
  , PublishDraftError(..)
  , StartImportError(..)
  )
import Morevi.Shop.Types (CacheService, ClockService)
import Morevi.Time (Duration, Timestamp(..))
import Morevi.Time as Time
import Proof.Concurrent (anyTime)
import Proof.Turso
  ( Batch
  , Database
  , Table
  , Violation(..)
  , batch
  , check
  , from
  , insert
  , insertFrom
  , insertIfNewFrom
  , mayLoseAnswers
  , newDatabase
  , references
  , select
  , table
  , unique
  , uniqueMaybe
  , update
  , updateFrom
  , updateReturning
  )

type ImportRunRow =
  { id :: String
  , source :: String
  , username :: String
  , folderId :: Int
  , state :: ImportRunState
  , cursor :: String
  , processedCount :: Int
  , createdCount :: Int
  , skippedCount :: Int
  , activeSource :: Maybe String
  , leaseToken :: Maybe String
  , leasedUntil :: Maybe Timestamp
  , lastError :: String
  , startedAt :: Timestamp
  , updatedAt :: Timestamp
  }

type ImportProductRow =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , condition :: RecordCondition
  , price :: Money
  , stock :: Int
  , status :: ProductStatus
  , coverImageUrl :: String
  , discogsReleaseId :: Maybe Int
  , discogsInstanceId :: Maybe Int
  , discogsFolderId :: Maybe Int
  , updatedAt :: Timestamp
  }

type CategoryRow =
  { id :: String
  , slug :: String
  , name :: String
  }

type ProductCategoryRow =
  { productId :: String
  , categoryId :: String
  }

data DiscogsMockMode
  = DiscogsNormal
  | DiscogsPauseOnceAt { atIndex :: Int, triggered :: Boolean, reason :: String }
  | DiscogsFatalAt { atIndex :: Int, reason :: String }

derive instance Eq DiscogsMockMode

type DiscogsMockState =
  { items :: Array DiscogsDraftSource
  , chunkSize :: Int
  , mode :: DiscogsMockMode
  , fetchCalls :: Int
  }

type ImportWorld =
  { db :: Database
  , importRuns :: Table ImportRunRow
  , products :: Table ImportProductRow
  , categories :: Table CategoryRow
  , productCategories :: Table ProductCategoryRow
  , discogsRef :: Ref DiscogsMockState
  , clockRef :: Ref Timestamp
  , seqRef :: Ref Int
  , cacheInvalidationsRef :: Ref (Array (Array String))
  }

activeSourceOf :: ImportRunState -> String -> Maybe String
activeSourceOf state source = case state of
  ImportRunning -> Just source
  _ -> Nothing

toRunRecord :: ImportRunRow -> ImportRunRecord
toRunRecord r =
  { id: r.id
  , source: r.source
  , username: r.username
  , folderId: r.folderId
  , state: r.state
  , cursor: r.cursor
  , processedCount: r.processedCount
  , createdCount: r.createdCount
  , skippedCount: r.skippedCount
  , leaseToken: r.leaseToken
  , leasedUntil: r.leasedUntil
  , lastError: r.lastError
  , startedAt: r.startedAt
  , updatedAt: r.updatedAt
  }

newImportWorld
  :: { items :: Array DiscogsDraftSource
     , chunkSize :: Int
     , mode :: DiscogsMockMode
     }
  -> Aff ImportWorld
newImportWorld cfg = do
  db <- newDatabase
  importRuns <- table db
    [ check "import_run_active_consistent" \r ->
        (r.state == ImportRunning && r.activeSource == Just r.source)
          || (r.state /= ImportRunning && r.activeSource == Nothing)
    , unique "import_runs.id" _.id
    , uniqueMaybe "import_runs.active_source" _.activeSource
    ]
    []
  products <- table db
    [ check "stock_non_negative" \p -> p.stock >= 0
    , unique "products.id" _.id
    , unique "products.slug" _.slug
    , uniqueMaybe "products.discogs_instance_id" _.discogsInstanceId
    ]
    []
  categories <- table db
    [ unique "categories.id" _.id
    , unique "categories.slug" _.slug
    ]
    []
  productCategories <- table db
    [ references _.productId products _.id
    , references _.categoryId categories _.id
    , unique "product_categories.pk" \pc -> Tuple pc.productId pc.categoryId
    ]
    []
  discogsRef <- liftEffect $ Ref.new
    { items: cfg.items
    , chunkSize: max 1 cfg.chunkSize
    , mode: cfg.mode
    , fetchCalls: 0
    }
  clockRef <- liftEffect $ Ref.new (Timestamp 1_766_400_000_000.0)
  seqRef <- liftEffect $ Ref.new 0
  cacheInvalidationsRef <- liftEffect $ Ref.new []
  pure
    { db
    , importRuns
    , products
    , categories
    , productCategories
    , discogsRef
    , clockRef
    , seqRef
    , cacheInvalidationsRef
    }

advanceImportClock :: ImportWorld -> Duration -> Effect Unit
advanceImportClock world dur =
  Ref.modify_ (\t -> Time.addDuration t dur) world.clockRef

setDiscogsMode :: ImportWorld -> DiscogsMockMode -> Effect Unit
setDiscogsMode world mode =
  Ref.modify_ (_ { mode = mode }) world.discogsRef

importServicesOf :: ImportWorld -> ImportServices
importServicesOf world = mkImportServices world world.db

importServicesWithLostDbAnswers :: ImportWorld -> ImportServices
importServicesWithLostDbAnswers world = mkImportServices world (mayLoseAnswers world.db)

mkImportServices :: ImportWorld -> Database -> ImportServices
mkImportServices world db =
  { db: mkImportDbService world db
  , discogs: mkDiscogsSourceService world
  , clock: mkClockService world
  , ids: mkImportIdService world
  , cache: mkCacheService world
  }

mkClockService :: ImportWorld -> ClockService
mkClockService world =
  { now: liftEffect (Ref.read world.clockRef)
  }

mkImportIdService :: ImportWorld -> ImportIdService
mkImportIdService world =
  let
    nextId prefix = liftEffect do
      n <- Ref.modify (_ + 1) world.seqRef
      pure (prefix <> "-" <> show n)
  in
    { newRunId: nextId "run"
    , newLeaseToken: nextId "lease"
    , newProductId: nextId "prod"
    , newCategoryId: nextId "cat"
    }

mkCacheService :: ImportWorld -> CacheService
mkCacheService world =
  { invalidateProducts: \pids ->
      liftEffect $ Ref.modify_ (\xs -> Array.snoc xs pids) world.cacheInvalidationsRef
  }

mkDiscogsSourceService :: ImportWorld -> DiscogsSourceService
mkDiscogsSourceService world =
  { fetchChunk: \{ cursor } -> do
      anyTime ("discogs.fetchChunk " <> cursor)
      liftEffect do
        st <- Ref.read world.discogsRef
        let
          offset = fromMaybe 0 (Int.fromString cursor)
          remaining = Array.drop offset st.items
          batchItems = Array.take st.chunkSize remaining
          nextOffset = offset + Array.length batchItems
          totalItems = Array.length st.items
        case st.mode of
          DiscogsFatalAt r | offset >= r.atIndex -> do
            Ref.write (st { fetchCalls = st.fetchCalls + 1 }) world.discogsRef
            pure
              { items: []
              , nextCursor: show offset
              , outcome: FetchFatalError r.reason
              }
          DiscogsPauseOnceAt r | not r.triggered && offset >= r.atIndex -> do
            Ref.write
              ( st
                  { fetchCalls = st.fetchCalls + 1
                  , mode = DiscogsPauseOnceAt (r { triggered = true })
                  }
              )
              world.discogsRef
            pure
              { items: []
              , nextCursor: show offset
              , outcome: FetchPausedRetryable r.reason
              }
          _ -> do
            Ref.write (st { fetchCalls = st.fetchCalls + 1 }) world.discogsRef
            let
              outcome =
                if nextOffset >= totalItems then FetchCompleted
                else FetchPausedRetryable "chunk_budget_reached"
            pure
              { items: batchItems
              , nextCursor: show nextOffset
              , outcome
              }
  }

mkImportDbService :: ImportWorld -> Database -> ImportDatabaseService
mkImportDbService world db =
  { startImportRun: \newRun -> do
      let
        row :: ImportRunRow
        row =
          { id: newRun.id
          , source: newRun.source
          , username: newRun.username
          , folderId: newRun.folderId
          , state: ImportRunning
          , cursor: newRun.initialCursor
          , processedCount: 0
          , createdCount: 0
          , skippedCount: 0
          , activeSource: Just newRun.source
          , leaseToken: Nothing
          , leasedUntil: Nothing
          , lastError: ""
          , startedAt: newRun.now
          , updatedAt: newRun.now
          }
      res <- batch db ("startImportRun " <> newRun.id) (insert world.importRuns row)
      pure case res of
        Right _ -> Right (toRunRecord row)
        Left (Unique "import_runs.active_source") -> Left ImportAlreadyRunning
        Left other -> Left (ImportInvalidInput (show other))

  , claimImportChunk: \{ source, leaseToken, now, leasedUntil } -> do
      claimed <- mustBatch db ("claimImportChunk " <> leaseToken)
        ( updateReturning world.importRuns
            ( \r ->
                r.source == source
                  && r.state == ImportRunning
                  && case r.leasedUntil of
                    Nothing -> true
                    Just until -> until <= now
            )
            ( \r ->
                r
                  { leaseToken = Just leaseToken
                  , leasedUntil = Just leasedUntil
                  , updatedAt = now
                  }
            )
        )
      pure (map toRunRecord (Array.head claimed))

  , commitImportChunk: \input -> do
      let
        chunkTotal = Array.length input.drafts
        chunkProductIds = map _.productId input.drafts
        countNewlyCreated prods =
          Array.length (Array.filter (\p -> Array.elem p.id chunkProductIds) prods)
      res <- mustBatch db ("commitImportChunk " <> input.runId) ado
        createdCounts <- traverse (insertOneDraft world input.runId input.leaseToken input.now) input.drafts
        updatedCount <- updateFrom
          (countNewlyCreated <$> from world.products)
          world.importRuns
          (\_ r -> r.id == input.runId && r.state == ImportRunning && r.leaseToken == Just input.leaseToken)
          ( \created r ->
              let
                skipped = chunkTotal - created
              in
                r
                  { cursor = input.nextCursor
                  , processedCount = r.processedCount + chunkTotal
                  , createdCount = r.createdCount + created
                  , skippedCount = r.skippedCount + skipped
                  , state = input.nextState
                  , activeSource = activeSourceOf input.nextState r.source
                  , leaseToken = Nothing
                  , leasedUntil = Nothing
                  , lastError = input.lastError
                  , updatedAt = input.now
                  }
          )
        runAfter <- select (Array.find (\r -> r.id == input.runId) <$> from world.importRuns)
        in
          { updatedCount
          , created: sum createdCounts
          , runAfter
          }
      pure case res.updatedCount > 0, res.runAfter of
        true, Just runRow ->
          { outcome: CommitApplied (toRunRecord runRow)
          , created: res.created
          , skipped: chunkTotal - res.created
          }
        _, _ ->
          { outcome: CommitLeaseLost
          , created: 0
          , skipped: 0
          }

  , cancelImportRun: \{ runId, reason, now } -> do
      updated <- mustBatch db ("cancelImportRun " <> runId)
        ( updateReturning world.importRuns
            (\r -> r.id == runId && r.state == ImportRunning)
            ( \r ->
                r
                  { state = ImportFailed
                  , activeSource = Nothing
                  , leaseToken = Nothing
                  , leasedUntil = Nothing
                  , lastError = reason
                  , updatedAt = now
                  }
            )
        )
      pure (map toRunRecord (Array.head updated))

  , findActiveImportRun: \source ->
      mustBatch db ("findActiveImportRun " <> source)
        (select (map toRunRecord <<< Array.find (\r -> r.source == source && r.state == ImportRunning) <$> from world.importRuns))

  , listImportRuns: \{ source, limit } ->
      mustBatch db ("listImportRuns " <> source)
        (select (Array.take limit <<< map toRunRecord <<< Array.filter (\r -> r.source == source) <$> from world.importRuns))

  , publishDraft: \{ productId, now } -> do
      { before, updated } <- mustBatch db ("publishDraft " <> productId) ado
        before <- select (Array.find (\p -> p.id == productId) <$> from world.products)
        updated <- update world.products
          (\p -> p.id == productId && p.status == ProductDraft && p.title /= "" && toTetri p.price > 0)
          (\p -> p { status = ProductActive, updatedAt = now })
        in { before, updated }
      pure case before of
        Nothing -> Left PublishDraftNotFound
        Just prod
          | updated > 0 -> Right unit
          | otherwise -> case canPublishDraft { status: prod.status, title: prod.title, price: prod.price } of
              Left err -> Left (PublishDraftInvalid err)
              Right unit -> Right unit
  }

-- | Inserts one draft + its categories in SQL-batch order, guarded by active lease AND
-- | `NOT EXISTS (discogs_instance_id)`, mirroring `Turso.Import` 1-to-1.
insertOneDraft
  :: ImportWorld
  -> String
  -> String
  -> Timestamp
  -> DraftInsertInput
  -> Batch Int
insertOneDraft world runId leaseToken now item = ado
  inserted <- insertFrom world.products (buildProductRow <$> from world.importRuns <*> from world.products)
  _ <- for_ item.categoryIds \cat -> ado
    _ <- insertIfNewFrom world.categories (buildCategoryRow cat <$> from world.products)
    _ <- insertIfNewFrom world.productCategories (buildLinkRow cat.slug <$> from world.products <*> from world.categories)
    in unit
  in inserted
  where
  buildProductRow runs prods =
    let
      leaseHeld = Array.any
        (\r -> r.id == runId && r.state == ImportRunning && r.leaseToken == Just leaseToken)
        runs
      alreadyExists = Array.any
        (\p -> p.discogsInstanceId == Just item.draft.discogsInstanceId)
        prods
      cands = item.draft.slugCandidates
      hasSlug s = Array.any (\p -> p.slug == s) prods
      chosenSlug =
        if not (hasSlug cands.primary) then cands.primary
        else if not (hasSlug cands.fallbackRelease) then cands.fallbackRelease
        else cands.fallbackInstance
    in
      if not leaseHeld || alreadyExists then
        []
      else
        [ { id: item.productId
          , slug: chosenSlug
          , artist: item.draft.artist
          , title: item.draft.title
          , label: item.draft.label
          , catno: item.draft.catno
          , condition: item.draft.condition
          , price: item.draft.price
          , stock: item.draft.stock
          , status: item.draft.status
          , coverImageUrl: item.draft.coverImageUrl
          , discogsReleaseId: Just item.draft.discogsReleaseId
          , discogsInstanceId: Just item.draft.discogsInstanceId
          , discogsFolderId: Just item.draft.discogsFolderId
          , updatedAt: now
          }
        ]

  buildCategoryRow cat prods =
    if Array.any (\p -> p.id == item.productId) prods then
      [ { id: cat.id, slug: cat.slug, name: cat.name } ]
    else
      []

  buildLinkRow catSlug prods cats =
    if not (Array.any (\p -> p.id == item.productId) prods) then
      []
    else
      case Array.find (\c -> c.slug == catSlug) cats of
        Nothing -> []
        Just cat -> [ { productId: item.productId, categoryId: cat.id } ]

mustBatch :: forall a. Database -> String -> Batch a -> Aff a
mustBatch db label action =
  batch db label action >>= case _ of
    Right a -> pure a
    Left violation -> throwError (error ("unexpected batch violation (" <> label <> "): " <> show violation))
