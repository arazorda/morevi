-- | Faithful `Proof.Turso` database model and mock WordPress source for concurrent,
-- | crash-anywhere `EveryOrder` checks of `Morevi.Shop.WpImport`.
-- | Mirrors `Turso.WpImport` (`0003_wordpress_import`) 1-to-1, including isolation of
-- | `legacy_orders` from live `orders` and `products.stock`.
module Morevi.Shop.WpImportWorld
  ( WpCategoryRow
  , WpCustomerRow
  , WpLegacyOrderRow
  , WpLiveOrderRow
  , WpMockMode(..)
  , WpMockState
  , WpProductCategoryRow
  , WpProductRow
  , WpRedirectRow
  , WpRunRow
  , WpImportWorld
  , advanceWpClock
  , newWpImportWorld
  , setWpMockMode
  , wpServicesOf
  , wpServicesWithLostDbAnswers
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
import Morevi.Discogs (ProductStatus, RecordCondition)
import Morevi.Money (Money)
import Morevi.Shop.Import
  ( CommitChunkOutcome(..)
  , FetchChunkOutcome(..)
  , ImportRunRecord
  , ImportRunState(..)
  , StartImportError(..)
  )
import Morevi.Shop.Types (CacheService, ClockService)
import Morevi.Shop.WpImport
  ( WpIdService
  , WpImportDatabaseService
  , WpImportServices
  , WpOrderInsertInput
  , WpProductInsertInput
  , WpSourceService
  )
import Morevi.Time (Duration, Timestamp(..))
import Morevi.Time as Time
import Morevi.WordPress
  ( MappedWpCustomer
  , RedirectEntry
  , WpCustomerSource
  , WpOrderSource
  , WpProductSource
  , buildProductRedirects
  , isSafeRedirectTarget
  )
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
  , updateFromReturning
  , updateReturning
  )

type WpRunRow =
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

type WpProductRow =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , condition :: RecordCondition
  , price :: Money
  , stock :: Int
  , status :: ProductStatus
  , legacyWpId :: Maybe Int
  , updatedAt :: Timestamp
  }

type WpCategoryRow =
  { id :: String
  , slug :: String
  , name :: String
  }

type WpProductCategoryRow =
  { productId :: String
  , categoryId :: String
  }

type WpCustomerRow =
  { email :: String
  , name :: String
  , phone :: String
  , legacyWpId :: Maybe Int
  , createdAt :: Timestamp
  }

type WpLegacyOrderRow =
  { id :: String
  , legacyWpId :: Maybe Int
  , orderNumber :: String
  , customerEmail :: String
  , status :: String
  , totalTetri :: Int
  , currency :: String
  , createdAt :: Timestamp
  }

type WpRedirectRow =
  { oldPath :: String
  , newPath :: String
  , statusCode :: Int
  , createdAt :: Timestamp
  }

-- | Live `orders` table sentinel proving `WpImport` never touches live orders.
type WpLiveOrderRow =
  { id :: String
  }

data WpMockMode
  = WpNormal
  | WpPauseOnceAt { atStep :: Int, triggered :: Boolean, reason :: String }
  | WpFatalAt { atStep :: Int, reason :: String }

derive instance Eq WpMockMode

type WpMockState =
  { products :: Array WpProductSource
  , customers :: Array WpCustomerSource
  , orders :: Array WpOrderSource
  , chunkSize :: Int
  , mode :: WpMockMode
  , fetchCalls :: Int
  }

type WpImportWorld =
  { db :: Database
  , importRuns :: Table WpRunRow
  , products :: Table WpProductRow
  , categories :: Table WpCategoryRow
  , productCategories :: Table WpProductCategoryRow
  , customers :: Table WpCustomerRow
  , legacyOrders :: Table WpLegacyOrderRow
  , urlRedirects :: Table WpRedirectRow
  , liveOrders :: Table WpLiveOrderRow
  , wpRef :: Ref WpMockState
  , clockRef :: Ref Timestamp
  , seqRef :: Ref Int
  , cacheInvalidationsRef :: Ref (Array (Array String))
  }

activeSourceOf :: ImportRunState -> String -> Maybe String
activeSourceOf state source = case state of
  ImportRunning -> Just source
  _ -> Nothing

toRunRecord :: WpRunRow -> ImportRunRecord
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

newWpImportWorld
  :: { products :: Array WpProductSource
     , customers :: Array WpCustomerSource
     , orders :: Array WpOrderSource
     , chunkSize :: Int
     , mode :: WpMockMode
     }
  -> Aff WpImportWorld
newWpImportWorld cfg = do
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
    , uniqueMaybe "products.legacy_wp_id" _.legacyWpId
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
  customers <- table db
    [ unique "customers.email" _.email
    , uniqueMaybe "customers.legacy_wp_id" _.legacyWpId
    ]
    []
  legacyOrders <- table db
    [ check "legacy_order_total_non_negative" \o -> o.totalTetri >= 0
    , unique "legacy_orders.id" _.id
    , uniqueMaybe "legacy_orders.legacy_wp_id" _.legacyWpId
    ]
    []
  urlRedirects <- table db
    [ check "redirect_target_safe" \r -> isSafeRedirectTarget r.newPath
    , unique "url_redirects.old_path" _.oldPath
    ]
    []
  liveOrders <- table db [ unique "orders.id" _.id ] []
  wpRef <- liftEffect $ Ref.new
    { products: cfg.products
    , customers: cfg.customers
    , orders: cfg.orders
    , chunkSize: max 1 cfg.chunkSize
    , mode: cfg.mode
    , fetchCalls: 0
    }
  clockRef <- liftEffect $ Ref.new (Timestamp 1_766_500_000_000.0)
  seqRef <- liftEffect $ Ref.new 0
  cacheInvalidationsRef <- liftEffect $ Ref.new []
  pure
    { db
    , importRuns
    , products
    , categories
    , productCategories
    , customers
    , legacyOrders
    , urlRedirects
    , liveOrders
    , wpRef
    , clockRef
    , seqRef
    , cacheInvalidationsRef
    }

advanceWpClock :: WpImportWorld -> Duration -> Effect Unit
advanceWpClock world dur = Ref.modify_ (\t -> Time.addDuration t dur) world.clockRef

setWpMockMode :: WpImportWorld -> WpMockMode -> Effect Unit
setWpMockMode world mode = Ref.modify_ (_ { mode = mode }) world.wpRef

wpServicesOf :: WpImportWorld -> WpImportServices
wpServicesOf world = mkWpServices world world.db

wpServicesWithLostDbAnswers :: WpImportWorld -> WpImportServices
wpServicesWithLostDbAnswers world = mkWpServices world (mayLoseAnswers world.db)

mkWpServices :: WpImportWorld -> Database -> WpImportServices
mkWpServices world db =
  { db: mkWpDbService world db
  , wp: mkWpSourceService world
  , clock: mkClockService world
  , ids: mkWpIdService world
  , cache: mkCacheService world
  }

mkClockService :: WpImportWorld -> ClockService
mkClockService world = { now: liftEffect (Ref.read world.clockRef) }

mkWpIdService :: WpImportWorld -> WpIdService
mkWpIdService world =
  let
    nextId prefix = liftEffect do
      n <- Ref.modify (_ + 1) world.seqRef
      pure (prefix <> "-" <> show n)
  in
    { newRunId: nextId "wprun"
    , newLeaseToken: nextId "wplease"
    , newProductId: nextId "wpprod"
    , newCategoryId: nextId "wpcat"
    , newLegacyOrderId: nextId "wpleg"
    }

mkCacheService :: WpImportWorld -> CacheService
mkCacheService world =
  { invalidateProducts: \pids ->
      liftEffect $ Ref.modify_ (\xs -> Array.snoc xs pids) world.cacheInvalidationsRef
  }

-- | Encodes simple integer step cursor: `0` -> products chunks, then customers, then orders.
mkWpSourceService :: WpImportWorld -> WpSourceService
mkWpSourceService world =
  { fetchChunk: \{ cursor } -> do
      anyTime ("wp.fetchChunk " <> cursor)
      liftEffect do
        st <- Ref.read world.wpRef
        let
          step = fromMaybe 0 (Int.fromString cursor)
          pCount = Array.length st.products
          cCount = Array.length st.customers
          oCount = Array.length st.orders
          total = pCount + cCount + oCount
        case st.mode of
          WpFatalAt r | step >= r.atStep -> do
            Ref.write (st { fetchCalls = st.fetchCalls + 1 }) world.wpRef
            pure
              { products: []
              , customers: []
              , orders: []
              , nextCursor: show step
              , outcome: FetchFatalError r.reason
              }
          WpPauseOnceAt r | not r.triggered && step >= r.atStep -> do
            Ref.write (st { fetchCalls = st.fetchCalls + 1, mode = WpPauseOnceAt (r { triggered = true }) }) world.wpRef
            pure
              { products: []
              , customers: []
              , orders: []
              , nextCursor: show step
              , outcome: FetchPausedRetryable r.reason
              }
          _ -> do
            Ref.write (st { fetchCalls = st.fetchCalls + 1 }) world.wpRef
            let
              takeRange :: forall a. Int -> Array a -> Array a
              takeRange start arr =
                if start >= Array.length arr then []
                else Array.take st.chunkSize (Array.drop start arr)
              chunk =
                if step < pCount then
                  let
                    ps = takeRange step st.products
                  in
                    { products: ps, customers: [], orders: [], nextStep: step + Array.length ps }
                else if step < pCount + cCount then
                  let
                    cs = takeRange (step - pCount) st.customers
                  in
                    { products: [], customers: cs, orders: [], nextStep: step + Array.length cs }
                else
                  let
                    os = takeRange (step - pCount - cCount) st.orders
                  in
                    { products: [], customers: [], orders: os, nextStep: step + Array.length os }
              outcome =
                if chunk.nextStep >= total then FetchCompleted
                else FetchPausedRetryable "page_budget_reached"
            pure
              { products: chunk.products
              , customers: chunk.customers
              , orders: chunk.orders
              , nextCursor: show chunk.nextStep
              , outcome
              }
  }

mkWpDbService :: WpImportWorld -> Database -> WpImportDatabaseService
mkWpDbService world db =
  { startImportRun: \newRun -> do
      let
        row :: WpRunRow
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
      res <- batch db ("wp.startImportRun " <> newRun.id) (insert world.importRuns row)
      pure case res of
        Right _ -> Right (toRunRecord row)
        Left (Unique "import_runs.active_source") -> Left ImportAlreadyRunning
        Left other -> Left (ImportInvalidInput (show other))

  , claimImportChunk: \{ source, leaseToken, now, leasedUntil } -> do
      claimed <- mustBatch db ("wp.claimImportChunk " <> leaseToken)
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

  , commitWpChunk: \input -> do
      let
        chunkTotal = Array.length input.products + Array.length input.customers + Array.length input.orders
        chunkProductIds = map _.productId input.products
        chunkOrderIds = map _.orderId input.orders
        countCreated prods custs ords =
          Array.length (Array.filter (\p -> Array.elem p.id chunkProductIds) prods)
            + Array.length (Array.filter (\c -> Array.any (\ic -> ic.email == c.email && c.createdAt == input.now) input.customers) custs)
            + Array.length (Array.filter (\o -> Array.elem o.id chunkOrderIds) ords)
      res <- mustBatch db ("wp.commitWpChunk " <> input.runId) ado
        pCounts <- traverse (insertOneWpProduct world input.runId input.leaseToken input.now) input.products
        cCounts <- traverse (insertOneWpCustomer world input.runId input.leaseToken input.now) input.customers
        oCounts <- traverse (insertOneWpOrder world input.runId input.leaseToken input.now) input.orders
        staticRedirCounts <- traverse (insertOneRedirect world input.runId input.leaseToken input.now) input.staticRedirects
        updatedRuns <- updateFromReturning
          (countCreated <$> from world.products <*> from world.customers <*> from world.legacyOrders)
          world.importRuns
          (\_ r -> r.id == input.runId && r.state == ImportRunning && r.leaseToken == Just input.leaseToken)
          ( \createdCountDelta r ->
              let
                cDelta = min chunkTotal createdCountDelta
                sDelta = chunkTotal - cDelta
              in
                r
                  { cursor = input.nextCursor
                  , processedCount = r.processedCount + chunkTotal
                  , createdCount = r.createdCount + cDelta
                  , skippedCount = r.skippedCount + sDelta
                  , state = input.nextState
                  , activeSource = activeSourceOf input.nextState r.source
                  , leaseToken = Nothing
                  , leasedUntil = Nothing
                  , lastError = input.lastError
                  , updatedAt = input.now
                  }
          )
        in
          { updatedRun: Array.head updatedRuns
          , pCounts
          , created: sum (map _.created pCounts) + sum cCounts + sum oCounts
          , wroteRedirects: sum (map _.redirects pCounts) + sum staticRedirCounts > 0
          }
      pure case res.updatedRun of
        Just runRow ->
          { outcome: CommitApplied (toRunRecord runRow)
          , created: res.created
          , skipped: max 0 (chunkTotal - res.created)
          , createdProductIds: Array.mapMaybe (\x -> if x.created > 0 then Just x.productId else Nothing) res.pCounts
          , wroteRedirects: res.wroteRedirects
          }
        Nothing ->
          { outcome: CommitLeaseLost
          , created: 0
          , skipped: 0
          , createdProductIds: []
          , wroteRedirects: false
          }

  , cancelImportRun: \{ runId, reason, now } -> do
      updated <- mustBatch db ("wp.cancelImportRun " <> runId)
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
      mustBatch db ("wp.findActiveImportRun " <> source)
        (select (map toRunRecord <<< Array.find (\r -> r.source == source && r.state == ImportRunning) <$> from world.importRuns))

  , listImportRuns: \{ source, limit } ->
      mustBatch db ("wp.listImportRuns " <> source)
        (select (Array.take limit <<< map toRunRecord <<< Array.filter (\r -> r.source == source) <$> from world.importRuns))
  }

leaseActive :: String -> String -> Array WpRunRow -> Boolean
leaseActive runId leaseToken runs =
  Array.any (\r -> r.id == runId && r.state == ImportRunning && r.leaseToken == Just leaseToken) runs

insertOneWpProduct
  :: WpImportWorld
  -> String
  -> String
  -> Timestamp
  -> WpProductInsertInput
  -> Batch { productId :: String, created :: Int, redirects :: Int }
insertOneWpProduct world runId leaseToken now item = ado
  inserted <- insertFrom world.products (buildProd <$> from world.importRuns <*> from world.products)
  _ <- for_ item.categoryIds \cat -> ado
    _ <- insertIfNewFrom world.categories (buildCat cat <$> from world.products)
    _ <- insertIfNewFrom world.productCategories (buildLink cat.slug <$> from world.products <*> from world.categories)
    in unit
  redirCount <- insertIfNewFrom world.urlRedirects (buildRedirs <$> from world.importRuns <*> from world.products)
  in { productId: item.productId, created: inserted, redirects: redirCount }
  where
  buildProd runs prods =
    let
      already = Array.any (\p -> p.legacyWpId == Just item.product.legacyWpId) prods
      cands = item.product.slugCandidates
      hasSlug s = Array.any (\p -> p.slug == s) prods
      chosenSlug = if not (hasSlug cands.primary) then cands.primary else cands.fallbackWp
    in
      if not (leaseActive runId leaseToken runs) || already then
        []
      else
        [ { id: item.productId
          , slug: chosenSlug
          , artist: item.product.artist
          , title: item.product.title
          , label: item.product.label
          , condition: item.product.condition
          , price: item.product.price
          , stock: item.product.stock
          , status: item.product.status
          , legacyWpId: Just item.product.legacyWpId
          , updatedAt: now
          }
        ]

  buildCat cat prods =
    if Array.any (\p -> p.id == item.productId) prods then
      [ { id: cat.id, slug: cat.slug, name: cat.name } ]
    else
      []

  buildLink catSlug prods cats =
    if not (Array.any (\p -> p.id == item.productId) prods) then
      []
    else
      case Array.find (\c -> c.slug == catSlug) cats of
        Nothing -> []
        Just cat -> [ { productId: item.productId, categoryId: cat.id } ]

  buildRedirs runs prods =
    if not (leaseActive runId leaseToken runs) then
      []
    else
      case Array.find (\p -> p.legacyWpId == Just item.product.legacyWpId) prods of
        Nothing -> []
        Just prod ->
          map (\e -> { oldPath: e.oldPath, newPath: e.newPath, statusCode: e.statusCode, createdAt: now })
            ( buildProductRedirects
                { oldWpSlug: item.product.oldWpSlug
                , permalinkPath: item.product.permalinkPath
                , finalSlug: prod.slug
                , categories: item.product.categories
                }
            )

insertOneWpCustomer
  :: WpImportWorld
  -> String
  -> String
  -> Timestamp
  -> MappedWpCustomer
  -> Batch Int
insertOneWpCustomer world runId leaseToken now cust =
  insertIfNewFrom world.customers (buildCust <$> from world.importRuns <*> from world.customers)
  where
  buildCust runs custs =
    let
      exists = Array.any (\c -> c.email == cust.email || c.legacyWpId == Just cust.legacyWpId) custs
    in
      if not (leaseActive runId leaseToken runs) || exists then []
      else
        [ { email: cust.email
          , name: cust.name
          , phone: cust.phone
          , legacyWpId: Just cust.legacyWpId
          , createdAt: now
          }
        ]

insertOneWpOrder
  :: WpImportWorld
  -> String
  -> String
  -> Timestamp
  -> WpOrderInsertInput
  -> Batch Int
insertOneWpOrder world runId leaseToken now item =
  insertIfNewFrom world.legacyOrders (buildOrd <$> from world.importRuns <*> from world.legacyOrders)
  where
  buildOrd runs ords =
    let
      exists = Array.any (\o -> o.legacyWpId == Just item.order.legacyWpId) ords
    in
      if not (leaseActive runId leaseToken runs) || exists then []
      else
        [ { id: item.orderId
          , legacyWpId: Just item.order.legacyWpId
          , orderNumber: item.order.orderNumber
          , customerEmail: item.order.customerEmail
          , status: item.order.status
          , totalTetri: item.order.totalTetri
          , currency: item.order.currency
          , createdAt: now
          }
        ]

insertOneRedirect
  :: WpImportWorld
  -> String
  -> String
  -> Timestamp
  -> RedirectEntry
  -> Batch Int
insertOneRedirect world runId leaseToken now redir =
  insertIfNewFrom world.urlRedirects (buildR <$> from world.importRuns)
  where
  buildR runs =
    if not (leaseActive runId leaseToken runs) then []
    else [ { oldPath: redir.oldPath, newPath: redir.newPath, statusCode: redir.statusCode, createdAt: now } ]

mustBatch :: forall a. Database -> String -> Batch a -> Aff a
mustBatch db label action =
  batch db label action >>= case _ of
    Right a -> pure a
    Left violation -> throwError (error ("unexpected batch violation (" <> label <> "): " <> show violation))
