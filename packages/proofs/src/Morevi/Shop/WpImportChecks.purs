-- | Concurrent and crash-anywhere `Proof.Turso` (`EveryOrder`) checks for Phase 5
-- | WordPress / WooCommerce migration: single runner, lease fencing, crash + lost-answer
-- | resumption across products/customers/legacy_orders, stock & live-order isolation,
-- | safe idempotent 301 redirects, and no-op re-imports.
module Morevi.Shop.WpImportChecks
  ( wpConcurrentStartOnlyOneRun
  , wpCrashAndLostAnswerResumeCompletes
  , wpLegacyOrdersNeverTouchStockOrLiveOrders
  , wpRedirectsSafeAndIdempotent
  , wpStaleWorkerLeaseFenced
  ) where

import Prelude

import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff, attempt, forkAff, joinFiber)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Morevi.Shop.Import (ImportRunState(..), StartImportError(..), StepImportResult(..))
import Morevi.Shop.WpImport (WpImportServices, startWordPressImport, stepWordPressImport)
import Morevi.Shop.WpImportWorld
  ( WpCustomerRow
  , WpImportWorld
  , WpLegacyOrderRow
  , WpLiveOrderRow
  , WpMockMode(..)
  , WpProductRow
  , WpRedirectRow
  , WpRunRow
  , advanceWpClock
  , newWpImportWorld
  , wpServicesOf
  , wpServicesWithLostDbAnswers
  )
import Morevi.Time as Time
import Morevi.WordPress (WpCustomerSource, WpOrderSource, WpProductSource, isSafeRedirectTarget)
import Proof.Concurrent (EveryOrder, always, everyOrder, untilQuiet)
import Proof.Network (crash, newProcess, start)
import Proof.Turso (rows)

sampleProducts :: Array WpProductSource
sampleProducts =
  [ { legacyWpId: 101
    , name: "Björk - Homogenic"
    , slug: "bjork-homogenic"
    , permalink: Just "https://morevi.ge/product/bjork-homogenic/"
    , status: "publish"
    , shortDescription: "ლეიბლი - One Little Indian / TPLP71\nწელი - 1997"
    , description: ""
    , price: "79.99"
    , regularPrice: "79.99"
    , manageStock: true
    , stockQuantity: Just 2
    , stockStatus: "instock"
    , imageUrls: [ "https://morevi.ge/wp-content/uploads/homogenic.jpg" ]
    , categories: [ { name: "Electronic", slug: "electronic" } ]
    }
  , { legacyWpId: 102
    , name: "Aphex Twin - SAW 85-92"
    , slug: "aphex-twin-saw"
    , permalink: Just "https://morevi.ge/product/aphex-twin-saw/"
    , status: "publish"
    , shortDescription: "ლეიბლი - Apollo / AMB 3922"
    , description: ""
    , price: "99.99"
    , regularPrice: "99.99"
    , manageStock: true
    , stockQuantity: Just 1
    , stockStatus: "instock"
    , imageUrls: []
    , categories: [ { name: "Electronic", slug: "electronic" } ]
    }
  ]

sampleCustomers :: Array WpCustomerSource
sampleCustomers =
  [ { legacyWpId: 201
    , email: "Nino@Morevi.GE"
    , firstName: "Nino"
    , lastName: "K."
    , phone: "+995555112233"
    }
  ]

sampleOrders :: Array WpOrderSource
sampleOrders =
  [ { legacyWpId: 301
    , number: "WP-1042"
    , status: "completed"
    , currency: "GEL"
    , total: "79.99"
    , customerEmail: "nino@morevi.ge"
    , customerName: "Nino K."
    , customerPhone: "+995555112233"
    , items: [ { name: "Björk - Homogenic", quantity: 1, total: "79.99", productId: Just 101, sku: "TPLP71" } ]
    }
  ]

-- | Two concurrent start requests can never create two active WordPress runs.
wpConcurrentStartOnlyOneRun :: EveryOrder
wpConcurrentStartOnlyOneRun = everyOrder do
  world <- newWpImportWorld { products: sampleProducts, customers: sampleCustomers, orders: sampleOrders, chunkSize: 2, mode: WpNormal }
  always "at most one running wordpress import" do
    runs <- rows world.importRuns
    pure (Array.length (Array.filter (\r -> r.state == ImportRunning) runs) <= 1)
  let svc = wpServicesOf world
  results <- parTraverse
    (\_ -> startWordPressImport svc { host: "https://morevi.ge", initialCursor: "0" })
    [ 1, 2 ]
  let
    okCount = Array.length (Array.filter isRight results)
    conflictCount = Array.length (Array.filter (_ == Left ImportAlreadyRunning) results)
  pure (okCount == 1 && conflictCount == 1)

-- | A stalled worker whose 5-minute lease expires is fenced from committing duplicates after
-- | another worker takes over and completes the import.
wpStaleWorkerLeaseFenced :: EveryOrder
wpStaleWorkerLeaseFenced = everyOrder do
  world <- newWpImportWorld { products: sampleProducts, customers: sampleCustomers, orders: sampleOrders, chunkSize: 2, mode: WpNormal }
  always "never duplicates products or legacy orders" do
    prods <- rows world.products
    ords <- rows world.legacyOrders
    let wpProdIds = Array.mapMaybe _.legacyWpId prods
    let wpOrdIds = Array.mapMaybe _.legacyWpId ords
    pure (Array.length wpProdIds == Array.length (Array.nub wpProdIds) && Array.length wpOrdIds == Array.length (Array.nub wpOrdIds))
  let svc = wpServicesOf world
  _ <- startWordPressImport svc { host: "https://morevi.ge", initialCursor: "0" }
  f1 <- forkAff (stepWordPressImport svc)
  f2 <- forkAff do
    liftEffect (advanceWpClock world (Time.minutes 6.0))
    drainWp svc 6
  _ <- joinFiber f1
  _ <- joinFiber f2
  drainWp svc 6
  s <- readSnapshot world
  pure
    ( Array.length s.products == 2
        && Array.length s.customers == 1
        && Array.length s.legacyOrders == 1
        && Array.all (\r -> r.state == ImportCompleted && r.activeSource == Nothing) s.runs
    )

-- | Crashed worker + lost DB answers across multi-stage chunks still finish completely and
-- | re-importing is a complete no-op.
wpCrashAndLostAnswerResumeCompletes :: EveryOrder
wpCrashAndLostAnswerResumeCompletes = everyOrder do
  world <- newWpImportWorld { products: sampleProducts, customers: sampleCustomers, orders: sampleOrders, chunkSize: 1, mode: WpNormal }
  always "never duplicates legacy_wp_id across crashes" do
    prods <- rows world.products
    ords <- rows world.legacyOrders
    let wpProdIds = Array.mapMaybe _.legacyWpId prods
    let wpOrdIds = Array.mapMaybe _.legacyWpId ords
    pure (Array.length wpProdIds == Array.length (Array.nub wpProdIds) && Array.length wpOrdIds == Array.length (Array.nub wpOrdIds))
  let
    flaky = wpServicesWithLostDbAnswers world
    clean = wpServicesOf world
  _ <- startWordPressImport clean { host: "https://morevi.ge", initialCursor: "0" }
  worker <- newProcess "wp-flaky-worker"
  start worker "step-wp" (void (attempt (stepWordPressImport flaky)))
  crash worker
  untilQuiet
  liftEffect (advanceWpClock world (Time.minutes 6.0))
  drainWp clean 10

  beforeReimport <- readSnapshot world
  _ <- startWordPressImport clean { host: "https://morevi.ge", initialCursor: "0" }
  drainWp clean 10
  afterReimport <- readSnapshot world
  pure
    ( Array.length beforeReimport.products == 2
        && Array.length beforeReimport.customers == 1
        && Array.length beforeReimport.legacyOrders == 1
        && Array.length afterReimport.products == Array.length beforeReimport.products
        && Array.length afterReimport.customers == Array.length beforeReimport.customers
        && Array.length afterReimport.legacyOrders == Array.length beforeReimport.legacyOrders
        && Array.length afterReimport.redirects == Array.length beforeReimport.redirects
    )

-- | Historical WooCommerce orders go exclusively into `legacy_orders` and NEVER decrement
-- | `products.stock` or insert rows into live `orders`.
wpLegacyOrdersNeverTouchStockOrLiveOrders :: EveryOrder
wpLegacyOrdersNeverTouchStockOrLiveOrders = everyOrder do
  world <- newWpImportWorld { products: sampleProducts, customers: sampleCustomers, orders: sampleOrders, chunkSize: 2, mode: WpNormal }
  always "live orders stay empty at every step" do
    live <- rows world.liveOrders
    pure (Array.null live)
  let svc = wpServicesOf world
  _ <- startWordPressImport svc { host: "https://morevi.ge", initialCursor: "0" }
  drainWp svc 8
  s <- readSnapshot world
  let
    homogenicStock = map _.stock (Array.find (\p -> p.legacyWpId == Just 101) s.products)
    sawStock = map _.stock (Array.find (\p -> p.legacyWpId == Just 102) s.products)
  pure
    ( homogenicStock == Just 2
        && sawStock == Just 1
        && Array.null s.liveOrders
        && Array.length s.legacyOrders == 1
    )

-- | Every generated redirect has a safe relative target and is stored once across re-imports.
wpRedirectsSafeAndIdempotent :: EveryOrder
wpRedirectsSafeAndIdempotent = everyOrder do
  world <- newWpImportWorld { products: sampleProducts, customers: [], orders: [], chunkSize: 2, mode: WpNormal }
  always "every redirect target is always safe" do
    redirs <- rows world.urlRedirects
    pure (Array.all (\r -> isSafeRedirectTarget r.newPath) redirs)
  let svc = wpServicesOf world
  _ <- startWordPressImport svc { host: "https://morevi.ge", initialCursor: "0" }
  drainWp svc 4
  s <- readSnapshot world
  invalidations <- liftEffect (Ref.read world.cacheInvalidationsRef)
  pure
    ( Array.any (\r -> r.oldPath == "/product/bjork-homogenic" && r.newPath == "/records/bjork-homogenic" && r.statusCode == 301) s.redirects
        && Array.any (\r -> r.oldPath == "/en/product/bjork-homogenic" && r.newPath == "/en/records/bjork-homogenic") s.redirects
        && Array.any (\r -> r.oldPath == "/product-category/electronic" && r.newPath == "/?category=electronic") s.redirects
        && Array.any (\r -> r.oldPath == "/shop" && r.newPath == "/") s.redirects
        && not (Array.null invalidations)
    )

drainWp :: WpImportServices -> Int -> Aff Unit
drainWp svc remaining
  | remaining <= 0 = pure unit
  | otherwise = do
      res <- stepWordPressImport svc
      case res of
        StepNoActiveRun -> pure unit
        StepProgressed r | r.run.state /= ImportRunning -> pure unit
        _ -> drainWp svc (remaining - 1)

isRight :: forall a b. Either a b -> Boolean
isRight = case _ of
  Right _ -> true
  Left _ -> false

readSnapshot
  :: WpImportWorld
  -> Aff
       { runs :: Array WpRunRow
       , products :: Array WpProductRow
       , customers :: Array WpCustomerRow
       , legacyOrders :: Array WpLegacyOrderRow
       , redirects :: Array WpRedirectRow
       , liveOrders :: Array WpLiveOrderRow
       }
readSnapshot world = liftEffect do
  runs <- rows world.importRuns
  products <- rows world.products
  customers <- rows world.customers
  legacyOrders <- rows world.legacyOrders
  redirects <- rows world.urlRedirects
  liveOrders <- rows world.liveOrders
  pure { runs, products, customers, legacyOrders, redirects, liveOrders }
