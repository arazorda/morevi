-- | End-to-end `sqld` test suite for `Turso.Migrations`, `Turso.Shop.databaseService`,
-- | `Turso.Shop.shopQueries`, and all `Morevi.Shop` workflows.
module Test.Turso.Shop (spec) where

import Prelude

import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Either (Either(..), isRight)
import Data.Foldable (for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Effect.Aff (Aff, throwError)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Morevi.Cart (ProductId)
import Morevi.Fulfilment (Fulfilment(..))
import Morevi.Language (Language(..))
import Morevi.Money (Money(..))
import Morevi.Order
  ( AlertKind(..)
  , OrderEmailKind(..)
  , OrderState(..)
  , PaymentMismatch(..)
  , RefundReason(..)
  , RefundState(..)
  )
import Morevi.Shop
  ( AdminError(..)
  , AuthError(..)
  , BankCreateFailure(..)
  , BankReceiptStatus(..)
  , BankRefundFailure(..)
  , BankService
  , CheckoutError(..)
  , CheckoutRequest
  , CheckoutResult(..)
  , CustomerEmail
  , LatePaymentPaidResult(..)
  , LoginCodeEmail
  , MailService
  , NewOrder
  , ReconcileResult(..)
  , ReserveBatchError(..)
  , Services
  , ShopAlertNotification
  , SoldInShopResult(..)
  , adminCancel
  , adminMarkPickedUp
  , adminMarkReady
  , adminSoldInShop
  , advanceRefunds
  , checkout
  , checkoutWithRetries
  , continuePaying
  , flushAlerts
  , flushOutbox
  , reconcileByBankOrderId
  , reconcileOrder
  , recoverAwaitingBankOrders
  , requestLoginCode
  , runCronTick
  , verifyLoginCode
  )
import Morevi.Time (Timestamp(..))
import Morevi.Time as Time
import Test.Spec (Spec, before_, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)
import Turso (Database, Violation(..), execute, query, read, toValue, write)
import Turso.Migrations (migrate, migrations)
import Turso.Shop (databaseService, shopQueries)

data MockBankCreateMode
  = CreateOk
  | CreateDefinitiveRefusal Int
  | CreateTransientError

data MockBankRefundMode
  = RefundCompleteSync
  | RefundStayRequested
  | RefundRefuseSync

type MockBankOrder =
  { bankOrderId :: String
  , paymentUrl :: String
  , idempotencyKey :: String
  , status :: BankReceiptStatus
  }

type MockEnv =
  { clock :: Ref Timestamp
  , idSeq :: Ref Int
  , bankCreateMode :: Ref MockBankCreateMode
  , bankRefundMode :: Ref MockBankRefundMode
  , bankCreateCalls :: Ref Int
  , bankStatusPolls :: Ref Int
  , bankOrdersByKey :: Ref (Map String MockBankOrder)
  , bankOrdersById :: Ref (Map String MockBankOrder)
  , failOrderEmails :: Ref Boolean
  , sentOrderEmails :: Ref (Array CustomerEmail)
  , sentLoginCodes :: Ref (Array LoginCodeEmail)
  , sentShopAlerts :: Ref (Array ShopAlertNotification)
  , invalidatedProducts :: Ref (Array ProductId)
  }

newMockEnv :: Timestamp -> Aff MockEnv
newMockEnv start = liftEffect do
  clock <- Ref.new start
  idSeq <- Ref.new 0
  bankCreateMode <- Ref.new CreateOk
  bankRefundMode <- Ref.new RefundCompleteSync
  bankCreateCalls <- Ref.new 0
  bankStatusPolls <- Ref.new 0
  bankOrdersByKey <- Ref.new Map.empty
  bankOrdersById <- Ref.new Map.empty
  failOrderEmails <- Ref.new false
  sentOrderEmails <- Ref.new []
  sentLoginCodes <- Ref.new []
  sentShopAlerts <- Ref.new []
  invalidatedProducts <- Ref.new []
  pure
    { clock
    , idSeq
    , bankCreateMode
    , bankRefundMode
    , bankCreateCalls
    , bankStatusPolls
    , bankOrdersByKey
    , bankOrdersById
    , failOrderEmails
    , sentOrderEmails
    , sentLoginCodes
    , sentShopAlerts
    , invalidatedProducts
    }

makeServices :: Database -> MockEnv -> Services
makeServices db env =
  { db: databaseService db
  , bank: mockBank env
  , mail: mockMail env
  , clock: { now: liftEffect (Ref.read env.clock) }
  , ids:
      { newOrderId: nextId "ord-"
      , newOrderNumber: nextId "MRV-"
      , newAccessToken: nextId "tok-"
      , newIdempotencyKey: nextId "ikey-"
      , newOutboxId: nextId "out-"
      , newLoginCodeId: nextId "otp-"
      , newLoginCode: nextId "CODE-"
      , hashLoginCode: \c -> pure ("sha256:" <> c)
      }
  , cache:
      { invalidateProducts: \pids -> liftEffect (Ref.modify_ (_ <> pids) env.invalidatedProducts)
      }
  }
  where
  nextId prefix = liftEffect do
    n <- Ref.modify (_ + 1) env.idSeq
    pure (prefix <> show n)

mockBank :: MockEnv -> BankService
mockBank env =
  { createOrder: \req -> liftEffect do
      Ref.modify_ (_ + 1) env.bankCreateCalls
      byKey <- Ref.read env.bankOrdersByKey
      case Map.lookup req.idempotencyKey byKey of
        Just existing ->
          pure (Right { bankOrderId: existing.bankOrderId, paymentUrl: existing.paymentUrl })
        Nothing ->
          Ref.read env.bankCreateMode >>= case _ of
            CreateOk -> do
              n <- Ref.modify (_ + 1) env.idSeq
              let
                bankOrderId = "bog-" <> show n
                paymentUrl = "https://bank.test/pay/" <> bankOrderId
                entry = { bankOrderId, paymentUrl, idempotencyKey: req.idempotencyKey, status: ReceiptPending }
              Ref.modify_ (Map.insert req.idempotencyKey entry) env.bankOrdersByKey
              Ref.modify_ (Map.insert bankOrderId entry) env.bankOrdersById
              pure (Right { bankOrderId, paymentUrl })
            CreateDefinitiveRefusal code ->
              pure (Left (BankCreateDefinitiveRefusal code ("refused " <> show code)))
            CreateTransientError ->
              pure (Left (BankCreateTransientError "upstream timeout"))

  , getOrderStatus: \bankOrderId -> liftEffect do
      Ref.modify_ (_ + 1) env.bankStatusPolls
      byId <- Ref.read env.bankOrdersById
      case Map.lookup bankOrderId byId of
        Nothing -> pure (Right ReceiptPending)
        Just entry -> pure (Right entry.status)

  , requestRefund: \{ bankOrderId } -> liftEffect do
      byId <- Ref.read env.bankOrdersById
      case Map.lookup bankOrderId byId of
        Nothing -> pure (Left (BankRefundRefused "unknown bank order"))
        Just entry ->
          Ref.read env.bankRefundMode >>= case _ of
            RefundCompleteSync -> do
              let updated = entry { status = ReceiptRefunded }
              Ref.modify_ (Map.insert bankOrderId updated) env.bankOrdersById
              Ref.modify_ (Map.insert entry.idempotencyKey updated) env.bankOrdersByKey
              pure (Right unit)
            RefundStayRequested -> do
              let updated = entry { status = ReceiptRefundRequested }
              Ref.modify_ (Map.insert bankOrderId updated) env.bankOrdersById
              Ref.modify_ (Map.insert entry.idempotencyKey updated) env.bankOrdersByKey
              pure (Right unit)
            RefundRefuseSync ->
              pure (Left (BankRefundRefused "refund refused by issuer"))
  }

mockMail :: MockEnv -> MailService
mockMail env =
  { sendOrderEmail: \email -> liftEffect do
      fails <- Ref.read env.failOrderEmails
      if fails then
        pure (Left "smtp down")
      else do
        Ref.modify_ (\xs -> Array.snoc xs email) env.sentOrderEmails
        pure (Right unit)
  , sendDirectLoginCode: \email -> liftEffect do
      Ref.modify_ (\xs -> Array.snoc xs email) env.sentLoginCodes
      pure (Right unit)
  , sendShopAlert: \alert -> liftEffect do
      Ref.modify_ (\xs -> Array.snoc xs alert) env.sentShopAlerts
      pure (Right unit)
  }

setBankStatus :: MockEnv -> String -> BankReceiptStatus -> Aff Unit
setBankStatus env bankOrderId status = liftEffect do
  byId <- Ref.read env.bankOrdersById
  case Map.lookup bankOrderId byId of
    Nothing -> pure unit
    Just entry -> do
      let updated = entry { status = status }
      Ref.modify_ (Map.insert bankOrderId updated) env.bankOrdersById
      Ref.modify_ (Map.insert entry.idempotencyKey updated) env.bankOrdersByKey

advanceClock :: MockEnv -> Time.Duration -> Aff Unit
advanceClock env dur = liftEffect (Ref.modify_ (\t -> Time.addDuration t dur) env.clock)

startTs :: Timestamp
startTs = Timestamp 1766427220000.0

seedProduct :: Database -> { id :: String, priceTetri :: Int, stock :: Int } -> Aff Unit
seedProduct db { id, priceTetri, stock } =
  (shopQueries db).upsertProduct
    { id
    , slug: "slug-" <> id
    , artist: "Björk"
    , title: "Homogenic " <> id
    , label: "One Little Indian"
    , priceTetri
    , stock
    , descriptionKa: "ფირფიტა " <> id
    , descriptionEn: "Vinyl LP " <> id
    , status: "active"
    }

getProductStock :: Database -> String -> Aff Int
getProductStock db pid = do
  rows <- read db (query "SELECT stock FROM products WHERE id = ?1" [ toValue pid ] :: _ (Array { stock :: Int }))
  case Array.head rows of
    Just r -> pure r.stock
    Nothing -> throwError (error ("product not found: " <> pid))

countRows :: Database -> String -> Aff Int
countRows db tableName = do
  rows <- read db (query ("SELECT COUNT(*) AS n FROM " <> tableName) [] :: _ (Array { n :: Int }))
  case Array.head rows of
    Just r -> pure r.n
    Nothing -> pure 0

resetShopTables :: Database -> Aff Unit
resetShopTables db = do
  migrate db
  write db
    ( execute "DELETE FROM shop_alerts" []
        *> execute "DELETE FROM outbox" []
        *> execute "DELETE FROM order_lines" []
        *> execute "DELETE FROM orders" []
        *> execute "DELETE FROM login_codes" []
        *> execute "DELETE FROM sessions" []
        *> execute "DELETE FROM admins" []
        *> execute "DELETE FROM customers" []
        *> execute "DELETE FROM legacy_orders" []
        *> execute "DELETE FROM url_redirects" []
        *> execute "DELETE FROM import_runs" []
        *> execute "DELETE FROM products" []
    )
    >>= case _ of
      Right _ -> pure unit
      Left v -> throwError (error ("resetShopTables failed: " <> show v))

defaultCheckoutReq :: String -> String -> Int -> CheckoutRequest
defaultCheckoutReq browserId pid priceTetri =
  { browserId
  , customerEmail: "buyer@morevi.ge"
  , language: Ka
  , fulfilment: Pickup
  , lines: [ { productId: pid, unitPrice: Money priceTetri, quantity: 1 } ]
  }

spec :: Database -> Spec Unit
spec db = before_ (resetShopTables db) $ describe "Turso.Shop" do

  describe "migrations & SQLite invariants" do
    it "is idempotent, enforces PRAGMA foreign_keys = 1, stores >2^31 ms timestamps as INTEGER, and indexes FTS5" do
      migrate db
      migrate db
      migRows <- read db (query "SELECT version, name, typeof(applied_at) AS kind FROM schema_migrations ORDER BY version" [] :: _ (Array { version :: Int, name :: String, kind :: String }))
      migRows `shouldEqual` map (\m -> { version: m.version, name: m.name, kind: "integer" }) migrations

      fkRows <- read db (query "PRAGMA foreign_keys" [] :: _ (Array { foreign_keys :: Int }))
      fkRows `shouldEqual` [ { foreign_keys: 1 } ]

      seedProduct db { id: "p-bjork", priceTetri: 8500, stock: 2 }
      ftsEn <- read db (query "SELECT p.id FROM products_fts f JOIN products p ON p.rowid = f.rowid WHERE products_fts MATCH 'bjor*'" [] :: _ (Array { id :: String }))
      ftsEn `shouldEqual` [ { id: "p-bjork" } ]
      ftsKa <- read db (query "SELECT p.id FROM products_fts f JOIN products p ON p.rowid = f.rowid WHERE products_fts MATCH 'ფირფიტა'" [] :: _ (Array { id :: String }))
      ftsKa `shouldEqual` [ { id: "p-bjork" } ]

      let dbs = databaseService db
      let
        newOrder :: NewOrder
        newOrder =
          { id: "ord-ts"
          , orderNumber: "MRV-TS"
          , accessToken: "tok-ts"
          , browserId: "br-ts"
          , customerEmail: "ts@morevi.ge"
          , language: En
          , fulfilment: Pickup
          , lines: [ { productId: "p-bjork", unitPrice: Money 8500, quantity: 1 } ]
          , total: Money 8500
          , bankIdempotencyKey: "ikey-ts"
          , createdAt: startTs
          }
      dbs.reserveOrder newOrder >>= shouldEqual (Right unit)
      tsCheck <- read db (query "SELECT typeof(created_at) AS kind, created_at FROM orders WHERE id = 'ord-ts'" [] :: _ (Array { kind :: String, created_at :: Number }))
      tsCheck `shouldEqual` [ { kind: "integer", created_at: Time.toEpochMs startTs } ]

  describe "checkout concurrency & constraint names" do
    it "sells the last copy once across 20 concurrent buyers" do
      seedProduct db { id: "p-rare", priceTetri: 12000, stock: 1 }
      env <- newMockEnv startTs
      let services = makeServices db env
      results <- parTraverse
        (\n -> checkoutWithRetries services 2 (defaultCheckoutReq ("browser-" <> show n) "p-rare" 12000))
        (Array.range 1 20)
      Array.length (Array.filter isRight results) `shouldEqual` 1
      Array.length (Array.filter (_ == Left CheckoutOutOfStock) results) `shouldEqual` 19
      getProductStock db "p-rare" >>= shouldEqual 0
      countRows db "orders" >>= shouldEqual 1
      countRows db "order_lines" >>= shouldEqual 1

    it "reports Unique orders.unpaid_browser_id while unpaid and Unique orders.id after leaving Unpaid" do
      seedProduct db { id: "p-retry", priceTetri: 5000, stock: 5 }
      let dbs = databaseService db
      let
        newOrder :: NewOrder
        newOrder =
          { id: "ord-retry-1"
          , orderNumber: "MRV-RETRY-1"
          , accessToken: "tok-retry-1"
          , browserId: "br-retry"
          , customerEmail: "retry@morevi.ge"
          , language: Ka
          , fulfilment: Pickup
          , lines: [ { productId: "p-retry", unitPrice: Money 5000, quantity: 1 } ]
          , total: Money 5000
          , bankIdempotencyKey: "ikey-retry-1"
          , createdAt: startTs
          }
      dbs.reserveOrder newOrder >>= shouldEqual (Right unit)

      -- Colliding on BOTH id and unpaid_browser_id (plus order_number/access_token/bank_idempotency_key)
      -- while still unpaid MUST report orders.unpaid_browser_id.
      rawUnpaidCollision <- write db
        ( execute
            """INSERT INTO orders (
              id, order_number, access_token, browser_id, customer_email,
              language, fulfilment, total_tetri, bank_idempotency_key,
              bank_order_id, payment_url, state, refund_reason, refund_state,
              alert_refund_refused, alert_email_failed, alert_amount_mismatch, alert_bank_wait_too_long,
              created_at, unpaid_browser_id
            ) VALUES ('ord-retry-1', 'MRV-RETRY-1', 'tok-retry-1', 'br-retry', 'retry@morevi.ge',
              'ka', 'pickup', 5000, 'ikey-retry-1', NULL, NULL, 'awaiting_bank_order', '', '', 0, 0, 0, 0, ?1, 'br-retry')"""
            [ toValue (Time.toEpochMs startTs) ]
        )
      rawUnpaidCollision `shouldEqual` Left (Unique "orders.unpaid_browser_id")
      dbs.reserveOrder newOrder >>= shouldEqual (Left UniqueUnpaidBrowser)

      -- Transition order out of Unpaid (clears unpaid_browser_id to NULL).
      _ <- dbs.rejectAwaitingBankOrder newOrder.id

      -- Retrying the exact same order after leaving Unpaid MUST report orders.id.
      rawSettledCollision <- write db
        ( execute
            """INSERT INTO orders (
              id, order_number, access_token, browser_id, customer_email,
              language, fulfilment, total_tetri, bank_idempotency_key,
              bank_order_id, payment_url, state, refund_reason, refund_state,
              alert_refund_refused, alert_email_failed, alert_amount_mismatch, alert_bank_wait_too_long,
              created_at, unpaid_browser_id
            ) VALUES ('ord-retry-1', 'MRV-RETRY-1', 'tok-retry-1', 'br-retry', 'retry@morevi.ge',
              'ka', 'pickup', 5000, 'ikey-retry-1', NULL, NULL, 'awaiting_bank_order', '', '', 0, 0, 0, 0, ?1, 'br-retry')"""
            [ toValue (Time.toEpochMs startTs) ]
        )
      rawSettledCollision `shouldEqual` Left (Unique "orders.id")
      dbs.reserveOrder newOrder >>= shouldEqual (Left UniqueOrderId)

    it "recovers cleanly in checkoutWithRetries when the first reserveOrder answer is lost" do
      seedProduct db { id: "p-lost", priceTetri: 6000, stock: 1 }
      env <- newMockEnv startTs
      let baseServices = makeServices db env
      droppedOnce <- liftEffect (Ref.new false)
      let
        flakyDb = baseServices.db
          { reserveOrder = \ord -> do
              res <- baseServices.db.reserveOrder ord
              alreadyDropped <- liftEffect (Ref.read droppedOnce)
              if not alreadyDropped then do
                liftEffect (Ref.write true droppedOnce)
                throwError (error "simulated network drop after commit")
              else
                pure res
          }
        services = baseServices { db = flakyDb }
      checkoutWithRetries services 2 (defaultCheckoutReq "br-lost" "p-lost" 6000) >>= case _ of
        Right (RedirectToBank { resumed }) -> resumed `shouldEqual` false
        other -> fail ("expected RedirectToBank after lost-answer retry, got: " <> show other)
      getProductStock db "p-lost" >>= shouldEqual 0
      countRows db "orders" >>= shouldEqual 1

    it "rejects stale price, missing product, and duplicate product line" do
      seedProduct db { id: "p-price", priceTetri: 7500, stock: 3 }
      env <- newMockEnv startTs
      let services = makeServices db env

      checkout services (defaultCheckoutReq "br-1" "p-price" 7000) >>= shouldEqual (Left CheckoutPriceChanged)
      checkout services (defaultCheckoutReq "br-2" "p-nonexistent" 7500) >>= shouldEqual (Left CheckoutProductUnavailable)

      -- Draft (non-active) products must also be rejected as unavailable without touching stock.
      (shopQueries db).upsertProduct
        { id: "p-draft"
        , slug: "slug-p-draft"
        , artist: "Draft Artist"
        , title: "Draft LP"
        , label: "Draft Label"
        , priceTetri: 7500
        , stock: 2
        , descriptionKa: "დრაფტი"
        , descriptionEn: "Draft"
        , status: "draft"
        }
      checkout services (defaultCheckoutReq "br-draft" "p-draft" 7500) >>= shouldEqual (Left CheckoutProductUnavailable)
      getProductStock db "p-draft" >>= shouldEqual 2

      checkout services
        { browserId: "br-3"
        , customerEmail: "buyer@morevi.ge"
        , language: En
        , fulfilment: Pickup
        , lines:
            [ { productId: "p-price", unitPrice: Money 7500, quantity: 1 }
            , { productId: "p-price", unitPrice: Money 7500, quantity: 1 }
            ]
        }
        >>= shouldEqual (Left (CheckoutDuplicateProduct "p-price"))

      getProductStock db "p-price" >>= shouldEqual 3
      countRows db "orders" >>= shouldEqual 0

  describe "continue paying & step-2 failures" do
    it "resumes saved payment URL and runs step 2 on demand when link was not saved yet" do
      seedProduct db { id: "p-resume", priceTetri: 4500, stock: 2 }
      env <- newMockEnv startTs
      let services = makeServices db env

      -- First checkout fails step 2 transiently -> keeps reservation in AwaitingBankOrder with no paymentUrl.
      liftEffect (Ref.write CreateTransientError env.bankCreateMode)
      checkout services (defaultCheckoutReq "br-res" "p-resume" 4500) >>= case _ of
        Left (CheckoutBankUnavailable _) -> pure unit
        other -> fail ("expected CheckoutBankUnavailable, got: " <> show other)
      getProductStock db "p-resume" >>= shouldEqual 1

      -- Customer returns with same browser: bank is back up -> runs step 2 on demand and redirects with resumed = true.
      liftEffect (Ref.write CreateOk env.bankCreateMode)
      url1 <- checkout services (defaultCheckoutReq "br-res" "p-resume" 4500) >>= case _ of
        Right (RedirectToBank { paymentUrl, resumed }) -> do
          resumed `shouldEqual` true
          pure paymentUrl
        other -> do
          fail ("expected resumed RedirectToBank, got: " <> show other)
          pure ""

      callsBefore <- liftEffect (Ref.read env.bankCreateCalls)
      -- Calling continuePaying again returns the saved link without calling bank.createOrder again.
      mOrder <- services.db.findUnpaidOrderByBrowser "br-res"
      case mOrder of
        Nothing -> fail "expected unpaid order for browser"
        Just ord ->
          continuePaying services ord >>= case _ of
            Right (RedirectToBank { paymentUrl, resumed }) -> do
              resumed `shouldEqual` true
              paymentUrl `shouldEqual` url1
            other -> fail ("expected saved RedirectToBank, got: " <> show other)
      callsAfter <- liftEffect (Ref.read env.bankCreateCalls)
      callsAfter `shouldEqual` callsBefore

    it "releases stock once on definitive bank refusal and recovers stuck AwaitingBankOrder in cron" do
      seedProduct db { id: "p-refuse", priceTetri: 5000, stock: 2 }
      env <- newMockEnv startTs
      let services = makeServices db env

      -- Definitive refusal (400) releases stock immediately.
      liftEffect (Ref.write (CreateDefinitiveRefusal 400) env.bankCreateMode)
      checkout services (defaultCheckoutReq "br-400" "p-refuse" 5000) >>= case _ of
        Left (CheckoutBankRefused _) -> pure unit
        other -> fail ("expected CheckoutBankRefused, got: " <> show other)
      getProductStock db "p-refuse" >>= shouldEqual 2

      -- 429 is NOT a definitive refusal: keeps reservation.
      liftEffect (Ref.write (CreateDefinitiveRefusal 429) env.bankCreateMode)
      checkout services (defaultCheckoutReq "br-429" "p-refuse" 5000) >>= case _ of
        Left (CheckoutBankUnavailable _) -> pure unit
        other -> fail ("expected CheckoutBankUnavailable on 429, got: " <> show other)
      getProductStock db "p-refuse" >>= shouldEqual 1

      -- Before 1-minute grace, cron does not touch it.
      recoverAwaitingBankOrders services >>= shouldEqual 0

      -- Advance past 1-minute grace with bank still failing transiently, then past 1 hour -> latches BankWaitTooLongAlert once.
      advanceClock env (Time.minutes 61.0)
      recoverAwaitingBankOrders services >>= shouldEqual 0
      mOrd <- services.db.findUnpaidOrderByBrowser "br-429"
      case mOrd of
        Just ord -> ord.alerts.bankWaitTooLong `shouldEqual` true
        Nothing -> fail "expected unpaid order still waiting"
      countRows db "shop_alerts" >>= shouldEqual 1

      -- Bank recovers -> cron completes step 2.
      liftEffect (Ref.write CreateOk env.bankCreateMode)
      recoverAwaitingBankOrders services >>= shouldEqual 1

  describe "reconciliation, duplicate callbacks, late payments & amount mismatch" do
    it "handles duplicate payment callbacks with 1 outbox row and duplicate rejection callbacks returning stock once" do
      seedProduct db { id: "p-dup", priceTetri: 8000, stock: 2 }
      env <- newMockEnv startTs
      let services = makeServices db env

      -- Order 1: paid with duplicate callbacks.
      ord1 <- checkout services (defaultCheckoutReq "br-pay" "p-dup" 8000) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout 1 failed: " <> show other))
      let
        bankId1 = case ord1.bankOrderId of
          Just b -> b
          Nothing -> ""
      setBankStatus env bankId1 (ReceiptPaid { amount: Money 8000, currency: "GEL" })

      reconcileByBankOrderId services bankId1 >>= case _ of
        ReconcilePaid o -> o.state `shouldEqual` Paid
        other -> fail ("expected ReconcilePaid, got: " <> show other)
      reconcileByBankOrderId services bankId1 >>= case _ of
        ReconcileUnchanged o -> o.state `shouldEqual` Paid
        other -> fail ("expected ReconcileUnchanged on dup callback, got: " <> show other)
      countRows db "outbox" >>= shouldEqual 1
      sent <- liftEffect (Ref.read env.sentOrderEmails)
      Array.length sent `shouldEqual` 1
      getProductStock db "p-dup" >>= shouldEqual 1

      -- Order 2: rejected with duplicate callbacks -> stock returned once.
      ord2 <- checkout services (defaultCheckoutReq "br-rej" "p-dup" 8000) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout 2 failed: " <> show other))
      getProductStock db "p-dup" >>= shouldEqual 0
      let
        bankId2 = case ord2.bankOrderId of
          Just b -> b
          Nothing -> ""
      setBankStatus env bankId2 ReceiptRejected
      reconcileByBankOrderId services bankId2 >>= case _ of
        ReconcileRejected o -> o.state `shouldEqual` Rejected
        other -> fail ("expected ReconcileRejected, got: " <> show other)
      reconcileByBankOrderId services bankId2 >>= case _ of
        ReconcileUnchanged o -> o.state `shouldEqual` Rejected
        other -> fail ("expected ReconcileUnchanged on dup reject, got: " <> show other)
      getProductStock db "p-dup" >>= shouldEqual 1

    it "handles late payment after rejection: retakes stock when available, or auto-refunds without adding stock when gone" do
      seedProduct db { id: "p-late-ok", priceTetri: 5000, stock: 1 }
      seedProduct db { id: "p-late-oos", priceTetri: 5000, stock: 1 }
      env <- newMockEnv startTs
      let services = makeServices db env

      -- Case 1: stock still available -> retaken and marked Paid.
      ord1 <- checkout services (defaultCheckoutReq "br-l1" "p-late-ok" 5000) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout failed: " <> show other))
      let
        bankId1 = case ord1.bankOrderId of
          Just b -> b
          Nothing -> ""
      setBankStatus env bankId1 ReceiptRejected
      _ <- reconcileOrder services ord1.id
      getProductStock db "p-late-ok" >>= shouldEqual 1

      setBankStatus env bankId1 (ReceiptPaid { amount: Money 5000, currency: "GEL" })
      reconcileOrder services ord1.id >>= case _ of
        ReconcilePaid o -> o.state `shouldEqual` Paid
        other -> fail ("expected ReconcilePaid on late payment with stock, got: " <> show other)
      getProductStock db "p-late-ok" >>= shouldEqual 0

      -- Case 2: stock bought by someone else -> LatePaymentOutOfStock refund without adding stock.
      ord2 <- checkout services (defaultCheckoutReq "br-l2" "p-late-oos" 5000) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout failed: " <> show other))
      let
        bankId2 = case ord2.bankOrderId of
          Just b -> b
          Nothing -> ""
      setBankStatus env bankId2 ReceiptRejected
      _ <- reconcileOrder services ord2.id
      getProductStock db "p-late-oos" >>= shouldEqual 1

      -- Another buyer takes the last copy.
      _ <- checkout services (defaultCheckoutReq "br-l3" "p-late-oos" 5000)
      getProductStock db "p-late-oos" >>= shouldEqual 0

      -- Direct check that applyLatePaymentPaid returns LatePaymentNoStock, and reconcile enters LatePaymentOutOfStock refund.
      services.db.applyLatePaymentPaid { orderId: ord2.id, outboxId: "out-try", now: startTs }
        >>= shouldEqual LatePaymentNoStock

      setBankStatus env bankId2 (ReceiptPaid { amount: Money 5000, currency: "GEL" })
      reconcileOrder services ord2.id >>= case _ of
        ReconcileLatePaymentRefundWanted o ->
          o.state `shouldEqual` OrderRefund { reason: LatePaymentOutOfStock, state: RefundWanted }
        other -> fail ("expected ReconcileLatePaymentRefundWanted, got: " <> show other)

      -- Advance refunds -> completes refund, enqueues refund email, stock stays 0.
      advanceRefunds services >>= shouldEqual 1
      advanceRefunds services >>= shouldEqual 1
      mRefunded <- services.db.findOrderById ord2.id
      map _.state mRefunded `shouldEqual` Just (OrderRefund { reason: LatePaymentOutOfStock, state: RefundDone })
      getProductStock db "p-late-oos" >>= shouldEqual 0

    it "latches AmountMismatchAlert once and stops polling the bank afterwards" do
      seedProduct db { id: "p-mis", priceTetri: 9000, stock: 1 }
      env <- newMockEnv startTs
      let services = makeServices db env

      ord <- checkout services (defaultCheckoutReq "br-mis" "p-mis" 9000) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout failed: " <> show other))
      let
        bankId = case ord.bankOrderId of
          Just b -> b
          Nothing -> ""
      setBankStatus env bankId (ReceiptPaid { amount: Money 8900, currency: "GEL" })

      reconcileOrder services ord.id >>= case _ of
        ReconcileAmountMismatch { mismatch, order } -> do
          mismatch `shouldEqual` AmountMismatch { expected: Money 9000, actual: Money 8900 }
          order.alerts.amountMismatch `shouldEqual` true
        other -> fail ("expected ReconcileAmountMismatch, got: " <> show other)

      pollsAfterFirst <- liftEffect (Ref.read env.bankStatusPolls)
      -- Subsequent reconcile and cron tick must NOT poll the bank again!
      reconcileOrder services ord.id >>= case _ of
        ReconcileUnchanged _ -> pure unit
        other -> fail ("expected ReconcileUnchanged after mismatch latch, got: " <> show other)
      _ <- runCronTick services
      pollsAfterSecond <- liftEffect (Ref.read env.bankStatusPolls)
      pollsAfterSecond `shouldEqual` pollsAfterFirst
      countRows db "shop_alerts" >>= shouldEqual 1

  describe "outbox leases, failure alerting & shop alerts" do
    it "claims with 5-minute lease via RETURNING, fails permanently at 5 attempts, and delivers alerts once" do
      seedProduct db { id: "p-out", priceTetri: 4000, stock: 1 }
      env <- newMockEnv startTs
      liftEffect (Ref.write true env.failOrderEmails)
      let services = makeServices db env

      ord <- checkout services (defaultCheckoutReq "br-out" "p-out" 4000) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout failed: " <> show other))
      let
        bankId = case ord.bankOrderId of
          Just b -> b
          Nothing -> ""
      setBankStatus env bankId (ReceiptPaid { amount: Money 4000, currency: "GEL" })

      -- Reconcile triggers 1 failed flush attempt (attempt 1/5).
      _ <- reconcileOrder services ord.id

      -- Direct claimDueOutbox lease check: claim -> second immediate claim gets [], after 5 min lease re-claims.
      claimed1 <- services.db.claimDueOutbox startTs
      Array.length claimed1 `shouldEqual` 1
      claimedImmediately <- services.db.claimDueOutbox (Time.addDuration startTs (Time.minutes 2.0))
      Array.length claimedImmediately `shouldEqual` 0
      claimedAfterLease <- services.db.claimDueOutbox (Time.addDuration startTs (Time.minutes 5.0))
      Array.length claimedAfterLease `shouldEqual` 1

      -- Record failures up to 5 attempts: attempts 2, 3, 4 do not latch; attempt 5 latches EmailFailedAlert once.
      let
        outboxId = case Array.head claimed1 of
          Just item -> item.id
          Nothing -> ""
      services.db.recordOutboxFailure { outboxId, now: startTs } >>= shouldEqual { alertLatched: false }
      services.db.recordOutboxFailure { outboxId, now: startTs } >>= shouldEqual { alertLatched: false }
      services.db.recordOutboxFailure { outboxId, now: startTs } >>= shouldEqual { alertLatched: false }
      services.db.recordOutboxFailure { outboxId, now: startTs } >>= shouldEqual { alertLatched: true }
      -- Extra call after already failed does not latch again.
      services.db.recordOutboxFailure { outboxId, now: startTs } >>= shouldEqual { alertLatched: false }

      -- Failed outbox row is no longer claimable.
      services.db.claimDueOutbox (Time.addDuration startTs (Time.minutes 20.0)) >>= \xs -> Array.length xs `shouldEqual` 0

      -- Shop alert is claimed and delivered once.
      flushAlerts services >>= shouldEqual 1
      flushAlerts services >>= shouldEqual 0
      alertsSent <- liftEffect (Ref.read env.sentShopAlerts)
      map _.kind alertsSent `shouldEqual` [ EmailFailedAlert ]

  describe "admin pickup, cancel & sold-in-shop workflows" do
    it "advances Paid -> Ready (with email) -> PickedUp and rejects invalid transitions" do
      seedProduct db { id: "p-adm", priceTetri: 6500, stock: 2 }
      env <- newMockEnv startTs
      let services = makeServices db env

      ord <- checkout services (defaultCheckoutReq "br-adm" "p-adm" 6500) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout failed: " <> show other))
      let
        bankId = case ord.bankOrderId of
          Just b -> b
          Nothing -> ""
      setBankStatus env bankId (ReceiptPaid { amount: Money 6500, currency: "GEL" })
      _ <- reconcileOrder services ord.id

      -- Cannot pick up before ready.
      adminMarkPickedUp services ord.id >>= shouldEqual (Left (AdminInvalidOrderState Paid))

      -- Mark ready -> enqueues & flushes OrderReadyEmail.
      adminMarkReady services ord.id >>= case _ of
        Right readyOrd -> readyOrd.state `shouldEqual` Ready
        other -> fail ("expected Ready, got: " <> show other)
      sentEmails <- liftEffect (Ref.read env.sentOrderEmails)
      map _.kind sentEmails `shouldEqual` [ OrderConfirmedEmail, OrderReadyEmail ]

      -- Mark picked up.
      adminMarkPickedUp services ord.id >>= case _ of
        Right pickedOrd -> pickedOrd.state `shouldEqual` PickedUp
        other -> fail ("expected PickedUp, got: " <> show other)
      adminMarkReady services ord.id >>= shouldEqual (Left (AdminInvalidOrderState PickedUp))

    it "handles adminCancel with restock=true vs restock=false and refused refund alert" do
      seedProduct db { id: "p-can", priceTetri: 5500, stock: 2 }
      env <- newMockEnv startTs
      let services = makeServices db env

      -- Two paid orders, stock drops 2 -> 0.
      ord1 <- checkout services (defaultCheckoutReq "br-c1" "p-can" 5500) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout failed: " <> show other))
      ord2 <- checkout services (defaultCheckoutReq "br-c2" "p-can" 5500) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout failed: " <> show other))
      for_ [ ord1, ord2 ] \o -> case o.bankOrderId of
        Just b -> do
          setBankStatus env b (ReceiptPaid { amount: Money 5500, currency: "GEL" })
          void (reconcileOrder services o.id)
        Nothing -> pure unit
      getProductStock db "p-can" >>= shouldEqual 0

      -- Cancel ord1 with restock=true -> stock returns to 1.
      adminCancel services { orderId: ord1.id, restock: true } >>= case _ of
        Right o -> o.state `shouldEqual` OrderRefund { reason: AdminCancelled { restock: true }, state: RefundWanted }
        other -> fail ("expected AdminCancelled restock=true, got: " <> show other)
      getProductStock db "p-can" >>= shouldEqual 1

      -- Cancel ord2 with restock=false -> stock stays 1; simulate refused refund -> latches RefundRefusedAlert.
      adminCancel services { orderId: ord2.id, restock: false } >>= case _ of
        Right o -> o.state `shouldEqual` OrderRefund { reason: AdminCancelled { restock: false }, state: RefundWanted }
        other -> fail ("expected AdminCancelled restock=false, got: " <> show other)
      getProductStock db "p-can" >>= shouldEqual 1

      liftEffect (Ref.write RefundRefuseSync env.bankRefundMode)
      _ <- advanceRefunds services
      mOrd2 <- services.db.findOrderById ord2.id
      case mOrd2 of
        Just o -> do
          o.state `shouldEqual` OrderRefund { reason: AdminCancelled { restock: false }, state: RefundRefused }
          o.alerts.refundRefused `shouldEqual` true
        Nothing -> fail "expected ord2"

    it "warns in adminSoldInShop when unpaid online reservation holds the last copy" do
      seedProduct db { id: "p-shop", priceTetri: 5000, stock: 2 }
      env <- newMockEnv startTs
      let services = makeServices db env

      -- Reserve 1 copy online (stock: 1, reserved: 1).
      _ <- checkout services (defaultCheckoutReq "br-online" "p-shop" 5000)

      -- First in-shop sale succeeds (stock: 0, activeOnlineReservations: 1).
      adminSoldInShop services { productId: "p-shop", quantity: 1 } >>= shouldEqual
        (Right (SoldInShopRecorded { productId: "p-shop", remainingStock: 0, activeOnlineReservations: 1 }))

      -- Second in-shop sale is blocked by unpaid online reservation -> warns instead of erroring.
      adminSoldInShop services { productId: "p-shop", quantity: 1 } >>= shouldEqual
        (Right (SoldInShopWarnOnlineReservation { productId: "p-shop", availableStock: 0, reservedOnline: 1 }))

      -- Product with 0 stock and 0 online reservations returns AdminInsufficientStock.
      seedProduct db { id: "p-empty", priceTetri: 5000, stock: 0 }
      adminSoldInShop services { productId: "p-empty", quantity: 1 } >>= shouldEqual
        (Left (AdminInsufficientStock { productId: "p-empty", requested: 1, available: 0 }))

  describe "login codes" do
    it "enforces atomic DB rate limit (3 per 10 min) under 4 concurrent requests" do
      env <- newMockEnv startTs
      let services = makeServices db env
      results <- parTraverse
        (\_ -> requestLoginCode services { email: "User@Morevi.ge", language: Ka })
        (Array.range 1 4)
      Array.length (Array.filter isRight results) `shouldEqual` 3
      Array.length (Array.filter (_ == Left AuthRateLimited) results) `shouldEqual` 1

    it "allows a login code to be verified only once under concurrent verification" do
      env <- newMockEnv startTs
      let services = makeServices db env
      requestLoginCode services { email: "solo@morevi.ge", language: En } >>= shouldEqual (Right unit)
      sent <- liftEffect (Ref.read env.sentLoginCodes)
      let
        code = case Array.head sent of
          Just c -> c.code
          Nothing -> ""
      results <- parTraverse
        (\_ -> verifyLoginCode services { email: "solo@morevi.ge", code })
        [ 1, 2 ]
      Array.length (Array.filter (_ == Right "solo@morevi.ge") results) `shouldEqual` 1
      Array.length (Array.filter (_ == Left AuthCodeAlreadyUsed) results) `shouldEqual` 1

    it "locks out after 5 wrong attempts and rejects codes after 10-minute expiry" do
      env <- newMockEnv startTs
      let services = makeServices db env
      requestLoginCode services { email: "lock@morevi.ge", language: Ka } >>= shouldEqual (Right unit)
      sent1 <- liftEffect (Ref.read env.sentLoginCodes)
      let
        validCode = case Array.head sent1 of
          Just c -> c.code
          Nothing -> ""

      verifyLoginCode services { email: "lock@morevi.ge", code: "WRONG" } >>= shouldEqual (Left AuthInvalidCode)
      verifyLoginCode services { email: "lock@morevi.ge", code: "WRONG" } >>= shouldEqual (Left AuthInvalidCode)
      verifyLoginCode services { email: "lock@morevi.ge", code: "WRONG" } >>= shouldEqual (Left AuthInvalidCode)
      verifyLoginCode services { email: "lock@morevi.ge", code: "WRONG" } >>= shouldEqual (Left AuthInvalidCode)
      verifyLoginCode services { email: "lock@morevi.ge", code: "WRONG" } >>= shouldEqual (Left AuthTooManyAttempts)
      -- 6th attempt even with valid code is still locked out.
      verifyLoginCode services { email: "lock@morevi.ge", code: validCode } >>= shouldEqual (Left AuthTooManyAttempts)

      -- Expiry after 10 minutes.
      requestLoginCode services { email: "exp@morevi.ge", language: En } >>= shouldEqual (Right unit)
      sent2 <- liftEffect (Ref.read env.sentLoginCodes)
      let
        expCode = case Array.last sent2 of
          Just c -> c.code
          Nothing -> ""
      advanceClock env (Time.minutes 10.0)
      verifyLoginCode services { email: "exp@morevi.ge", code: expCode } >>= shouldEqual (Left AuthCodeExpired)

  describe "ShopQueries" do
    it "reads order by access token, lists customer orders, builds email context, manages sessions/admins, and returns alerts overview" do
      seedProduct db { id: "p-q1", priceTetri: 4200, stock: 5 }
      env <- newMockEnv startTs
      let services = makeServices db env
      let sq = shopQueries db

      ord1 <-
        checkout services
          { browserId: "br-q1"
          , customerEmail: "Alice@Morevi.ge"
          , language: En
          , fulfilment: Pickup
          , lines: [ { productId: "p-q1", unitPrice: Money 4200, quantity: 2 } ]
          }
          >>= case _ of
            Right (RedirectToBank { order }) -> pure order
            other -> throwError (error ("checkout failed: " <> show other))

      -- findOrderByAccessToken
      byToken <- sq.findOrderByAccessToken ord1.accessToken
      map _.id byToken `shouldEqual` Just ord1.id
      sq.findOrderByAccessToken "missing-token" >>= shouldEqual Nothing

      -- listOrdersByCustomerEmail (case-insensitive)
      byEmail <- sq.listOrdersByCustomerEmail "alice@morevi.ge"
      map _.id byEmail `shouldEqual` [ ord1.id ]

      -- findOrderEmailContext
      emailCtx <- sq.findOrderEmailContext ord1.id
      emailCtx `shouldEqual` Just
        { items:
            [ { title: "Björk — Homogenic p-q1"
              , quantity: 2
              , unitPrice: Money 4200
              , lineTotal: Money 8400
              }
            ]
        , total: Money 8400
        }
      sq.findOrderEmailContext "missing-order" >>= shouldEqual Nothing

      -- Sessions + admin join + expiry + logout deletion
      let sessExp = Time.addDuration startTs (Time.hours 24.0)
      sq.createSession
        { id: "sess-1"
        , tokenHash: "hash-tok-1"
        , email: "boss@morevi.ge"
        , createdAt: startTs
        , expiresAt: sessExp
        }
      sq.isAdminEmail "boss@morevi.ge" >>= shouldEqual false
      s1 <- sq.findSessionByTokenHash { tokenHash: "hash-tok-1", now: startTs }
      s1 `shouldEqual` Just { id: "sess-1", email: "boss@morevi.ge", isAdmin: false, expiresAt: sessExp }

      sq.addAdminEmail "Boss@Morevi.ge"
      sq.isAdminEmail "boss@morevi.ge" >>= shouldEqual true
      s2 <- sq.findSessionByTokenHash { tokenHash: "hash-tok-1", now: startTs }
      s2 `shouldEqual` Just { id: "sess-1", email: "boss@morevi.ge", isAdmin: true, expiresAt: sessExp }

      -- Expired session rejected
      sq.findSessionByTokenHash { tokenHash: "hash-tok-1", now: sessExp } >>= shouldEqual Nothing

      -- Logout deletes session
      sq.deleteSessionByTokenHash "hash-tok-1"
      sq.findSessionByTokenHash { tokenHash: "hash-tok-1", now: startTs } >>= shouldEqual Nothing

      -- listAdminAlertsOverview: ord1 is freshly unpaid (<20m old, NOT stuck yet); add an alert + failed outbox on ord2.
      liftEffect (Ref.write true env.failOrderEmails)
      advanceClock env (Time.minutes 1.0)
      ord2 <- checkout services (defaultCheckoutReq "br-q2" "p-q1" 4200) >>= case _ of
        Right (RedirectToBank { order }) -> pure order
        other -> throwError (error ("checkout 2 failed: " <> show other))
      let
        bankId2 = case ord2.bankOrderId of
          Just b -> b
          Nothing -> ""
      setBankStatus env bankId2 (ReceiptPaid { amount: Money 4200, currency: "GEL" })
      _ <- reconcileOrder services ord2.id
      -- Fail outbox 4 more times so it reaches 5 attempts & latches EmailFailedAlert.
      for_ (Array.range 1 4) \_ -> void (flushOutbox services)

      -- At +1 min, ord1 is NOT stuck yet (under 20 min threshold), only alerted ord2 appears.
      nowEarly <- liftEffect (Ref.read env.clock)
      overviewEarly <- sq.listAdminAlertsOverview nowEarly
      overviewEarly.alerts `shouldSatisfy` \xs -> Array.any (\a -> a.orderId == ord2.id && a.kind == EmailFailedAlert) xs
      overviewEarly.failedOutbox `shouldSatisfy` \xs -> Array.any (\e -> e.orderId == ord2.id) xs
      map _.id overviewEarly.stuckOrders `shouldEqual` [ ord2.id ]

      -- At +21 min, unpaid ord1 crosses the 20-minute stuck cutoff and now appears too.
      let nowLate = Time.addDuration startTs (Time.minutes 21.0)
      overviewLate <- sq.listAdminAlertsOverview nowLate
      map _.id overviewLate.stuckOrders `shouldEqual` [ ord2.id, ord1.id ]
      isJust (Array.head overviewLate.alerts) `shouldEqual` true

      -- pruneExpiredAuth removes expired sessions and out-of-window expired login codes while
      -- preserving active sessions and recent login codes inside the rate-limit window.
      let keepSessExp = Time.addDuration nowLate (Time.hours 1.0)
      sq.createSession
        { id: "sess-expired"
        , tokenHash: "hash-expired"
        , email: "old@morevi.ge"
        , createdAt: startTs
        , expiresAt: Time.addDuration startTs (Time.minutes 5.0)
        }
      sq.createSession
        { id: "sess-active"
        , tokenHash: "hash-active"
        , email: "active@morevi.ge"
        , createdAt: nowLate
        , expiresAt: keepSessExp
        }
      _ <- services.db.createLoginCode
        { id: "otp-old"
        , email: "prune@morevi.ge"
        , codeHash: "hash-old"
        , createdAt: startTs
        , expiresAt: Time.addDuration startTs (Time.minutes 10.0)
        , rateLimitWindowStart: Time.addDuration startTs (Time.minutes (-10.0))
        }
      _ <- services.db.createLoginCode
        { id: "otp-recent"
        , email: "prune@morevi.ge"
        , codeHash: "hash-recent"
        , createdAt: nowLate
        , expiresAt: Time.addDuration nowLate (Time.minutes 10.0)
        , rateLimitWindowStart: Time.addDuration nowLate (Time.minutes (-10.0))
        }
      pruned <- sq.pruneExpiredAuth nowLate
      pruned `shouldEqual` { deletedSessions: 1, deletedLoginCodes: 1 }
      sq.findSessionByTokenHash { tokenHash: "hash-active", now: nowLate }
        >>= map _.id >>> shouldEqual (Just "sess-active")
