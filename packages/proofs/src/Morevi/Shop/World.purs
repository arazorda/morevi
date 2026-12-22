-- | Faithful `Proof.Turso` database model and mock external services (Bank, Mail, Clock,
-- | IDs, Cache) for concurrent, crash-anywhere `EveryOrder` checks of `morevi-shop`.
module Morevi.Shop.World
  ( BankBehaviour(..)
  , BankOrderEntry
  , BankState
  , LoginCodeRow
  , MailState
  , OrderLineRow
  , World
  , WorldConfig
  , advanceClock
  , defaultWorldConfig
  , inventoryCount
  , newWorld
  , setBankBehaviour
  , setBankOrderStatus
  , setMailFails
  , servicesOf
  , servicesWithLostDbAnswers
  , servicesWithLossyBank
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Traversable (for_)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, throwError)
import Effect.Class (liftEffect)
import Effect.Exception (error, message)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Morevi.Cart (ProductId, ProductSnapshot)
import Morevi.Money (Money)
import Morevi.Order
  ( AlertKind(..)
  , OrderEmailKind(..)
  , OrderState(..)
  , RefundReason(..)
  , RefundState(..)
  , UnpaidStage(..)
  , canClaimOutbox
  , claimOutbox
  , isAlertLatched
  , isUnpaid
  , markAlertLatched
  , markOutboxSent
  , newOutboxEntry
  , noAlerts
  , recordOutboxFailure
  )
import Morevi.Shop.Types
  ( AdminError(..)
  , AlertRecord
  , AlertSendState(..)
  , BankCreateFailure(..)
  , BankReceiptStatus(..)
  , BankRefundFailure(..)
  , BankService
  , CacheService
  , ClockService
  , CustomerEmail
  , DatabaseService
  , IdService
  , LatePaymentPaidResult(..)
  , LoginCodeCreateError(..)
  , LoginCodeEmail
  , LoginCodeVerifyResult(..)
  , MailService
  , OrderRecord
  , OutboxItem
  , ReserveBatchError(..)
  , Services
  , ShopAlertNotification
  , SoldInShopBatchResult(..)
  , loginCodeRateLimitMax
  , unpaidBrowserIdOf
  )
import Morevi.Time (Duration, Timestamp(..))
import Morevi.Time as Time
import Proof.Concurrent (anyTime)
import Proof.Network (Process, request)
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
  , rows
  , select
  , table
  , unique
  , uniqueMaybe
  , update
  , updateFrom
  , updateReturning
  )

-- | Order line row storing both customer-seen `unitPrice` and DB-read `currentPrice` so a
-- | single batch fails `CHECK (unit_price = current_price)` when a product's price changed.
type OrderLineRow =
  { orderId :: String
  , productId :: ProductId
  , unitPrice :: Money
  , currentPrice :: Money
  , quantity :: Int
  }

-- | Login code row carrying `recentCount` computed from `login_codes` at insert time so
-- | `CHECK (recent_count < loginCodeRateLimitMax)` enforces per-email rate limits atomically.
type LoginCodeRow =
  { id :: String
  , email :: String
  , codeHash :: String
  , attempts :: Int
  , used :: Boolean
  , createdAt :: Timestamp
  , expiresAt :: Timestamp
  , recentCount :: Int
  }

data BankBehaviour
  = BankCreateOk BankReceiptStatus
  | BankCreateRefuse Int
  | BankCreateTransient
  | BankRefundCompleteSync
  | BankRefundStayRequested
  | BankRefundRefuseSync

derive instance Eq BankBehaviour

type BankOrderEntry =
  { bankOrderId :: String
  , paymentUrl :: String
  , idempotencyKey :: String
  , status :: BankReceiptStatus
  }

type BankState =
  { nextSeq :: Int
  , createBehaviour :: BankBehaviour
  , refundBehaviour :: BankBehaviour
  , ordersByKey :: Map String BankOrderEntry
  , ordersById :: Map String BankOrderEntry
  , charges :: Array String
  , refundKeys :: Map String String
  , refundsPaid :: Array String
  , statusPolls :: Int
  }

type MailState =
  { failOrderEmails :: Boolean
  , failAlerts :: Boolean
  , sentOrderEmails :: Array CustomerEmail
  , sentLoginCodes :: Array LoginCodeEmail
  , sentShopAlerts :: Array ShopAlertNotification
  }

type WorldConfig =
  { products :: Array ProductSnapshot
  , startTime :: Timestamp
  , bankCreateBehaviour :: BankBehaviour
  , bankRefundBehaviour :: BankBehaviour
  , failOrderEmails :: Boolean
  }

defaultWorldConfig :: Array ProductSnapshot -> WorldConfig
defaultWorldConfig products =
  { products
  , startTime: Timestamp 1700000000000.0
  , bankCreateBehaviour: BankCreateOk ReceiptPending
  , bankRefundBehaviour: BankRefundCompleteSync
  , failOrderEmails: false
  }

type World =
  { db :: Database
  , products :: Table ProductSnapshot
  , orders :: Table OrderRecord
  , orderLines :: Table OrderLineRow
  , outbox :: Table OutboxItem
  , alerts :: Table AlertRecord
  , loginCodes :: Table LoginCodeRow
  , bank :: Ref BankState
  , mail :: Ref MailState
  , clock :: Ref Timestamp
  , idSeq :: Ref Int
  , cacheInvalidations :: Ref (Array ProductId)
  }

newWorld :: WorldConfig -> Aff World
newWorld cfg = do
  db <- newDatabase
  products <- table db
    [ check "product_id_not_null" (\p -> p.productId /= "")
    , check "stock_non_negative" (\p -> p.stock >= 0)
    , unique "products.id" _.productId
    ]
    cfg.products
  -- | Constraint order matches `CREATE TABLE` (unique constraints checked in reverse by
  -- | SQLite / `Proof.Turso`): `orders.unpaid_browser_id` is reported before `orders.id`
  -- | while the order is unpaid, and `orders.id` once it leaves `Unpaid`.
  orders <- table db
    [ check "order_id_not_null" (\o -> o.id /= "")
    , check "order_browser_not_null" (\o -> o.browserId /= "")
    , check "order_email_not_null" (\o -> o.customerEmail /= "")
    , check "unpaid_browser_consistent" (\o -> isUnpaid o.state == isJust o.unpaidBrowserId)
    , unique "orders.id" _.id
    , uniqueMaybe "orders.bank_order_id" _.bankOrderId
    , uniqueMaybe "orders.unpaid_browser_id" _.unpaidBrowserId
    ]
    []
  orderLines <- table db
    [ references _.orderId orders _.id
    , references _.productId products _.productId
    , check "quantity_positive" (\l -> l.quantity > 0)
    , check "price_unchanged" (\l -> l.unitPrice == l.currentPrice)
    , unique "order_lines.order_product" (\l -> Tuple l.orderId l.productId)
    ]
    []
  outbox <- table db
    [ references _.orderId orders _.id
    , check "outbox_id_not_null" (\e -> e.id /= "")
    , check "outbox_attempts_non_negative" (\e -> e.entry.attempts >= 0)
    , unique "outbox.id" _.id
    , unique "outbox.order_kind" (\e -> Tuple e.orderId e.kind)
    ]
    []
  alerts <- table db
    [ references _.orderId orders _.id
    , unique "shop_alerts.order_kind" (\a -> Tuple a.orderId a.kind)
    ]
    []
  loginCodes <- table db
    [ check "login_email_not_null" (\c -> c.email /= "")
    , check "login_code_hash_not_null" (\c -> c.codeHash /= "")
    , check "login_rate_limit" (\c -> c.recentCount < loginCodeRateLimitMax)
    , check "login_attempts_bounded" (\c -> c.attempts >= 0 && c.attempts <= Time.otpMaxAttempts)
    , unique "login_codes.id" _.id
    ]
    []
  bank <- liftEffect $ Ref.new
    { nextSeq: 1
    , createBehaviour: cfg.bankCreateBehaviour
    , refundBehaviour: cfg.bankRefundBehaviour
    , ordersByKey: Map.empty
    , ordersById: Map.empty
    , charges: []
    , refundKeys: Map.empty
    , refundsPaid: []
    , statusPolls: 0
    }
  mail <- liftEffect $ Ref.new
    { failOrderEmails: cfg.failOrderEmails
    , failAlerts: false
    , sentOrderEmails: []
    , sentLoginCodes: []
    , sentShopAlerts: []
    }
  clock <- liftEffect (Ref.new cfg.startTime)
  idSeq <- liftEffect (Ref.new 1)
  cacheInvalidations <- liftEffect (Ref.new [])
  pure
    { db
    , products
    , orders
    , orderLines
    , outbox
    , alerts
    , loginCodes
    , bank
    , mail
    , clock
    , idSeq
    , cacheInvalidations
    }

advanceClock :: World -> Duration -> Aff Unit
advanceClock world dur = liftEffect (Ref.modify_ (\t -> Time.addDuration t dur) world.clock)

setBankBehaviour :: World -> { create :: BankBehaviour, refund :: BankBehaviour } -> Aff Unit
setBankBehaviour world { create, refund } =
  liftEffect (Ref.modify_ (_ { createBehaviour = create, refundBehaviour = refund }) world.bank)

-- | Simulates the bank changing an existing bank order's status (e.g. customer paying or
-- | order expiring, or a refund completing asynchronously). Records a charge once on payment.
setBankOrderStatus :: World -> String -> BankReceiptStatus -> Aff Unit
setBankOrderStatus world bankOrderId newStatus =
  liftEffect $ Ref.modify_ updateBank world.bank
  where
  updateBank st = case Map.lookup bankOrderId st.ordersById of
    Nothing -> st
    Just entry ->
      let
        updated = entry { status = newStatus }
        nextCharges = case newStatus of
          ReceiptPaid _ ->
            if Array.elem bankOrderId st.charges then st.charges else Array.snoc st.charges bankOrderId
          _ -> st.charges
        nextRefundsPaid = case newStatus of
          ReceiptRefunded ->
            if Array.elem bankOrderId st.refundsPaid then st.refundsPaid else Array.snoc st.refundsPaid bankOrderId
          _ -> st.refundsPaid
      in
        st
          { ordersById = Map.insert bankOrderId updated st.ordersById
          , ordersByKey = Map.insert entry.idempotencyKey updated st.ordersByKey
          , charges = nextCharges
          , refundsPaid = nextRefundsPaid
          }

setMailFails :: World -> Boolean -> Aff Unit
setMailFails world fails =
  liftEffect (Ref.modify_ (_ { failOrderEmails = fails }) world.mail)

-- | Counts stock, reserved (unpaid orders), and sold (paid/ready/picked-up or admin-cancelled
-- | without restock) units for a product.
inventoryCount :: World -> ProductId -> Effect { stock :: Int, reserved :: Int, sold :: Int }
inventoryCount world pid = do
  prods <- rows world.products
  ords <- rows world.orders
  lines <- rows world.orderLines
  let
    stock = sum (map _.stock (Array.filter (\p -> p.productId == pid) prods))
    qtyFor pred =
      sum
        ( Array.mapMaybe
            ( \l ->
                if l.productId /= pid then Nothing
                else case Array.find (\o -> o.id == l.orderId) ords of
                  Just o | pred o.state -> Just l.quantity
                  _ -> Nothing
            )
            lines
        )
    reserved = qtyFor isUnpaid
    sold = qtyFor isHoldingSoldUnit
  pure { stock, reserved, sold }
  where
  isHoldingSoldUnit = case _ of
    Paid -> true
    Ready -> true
    PickedUp -> true
    OrderRefund { reason: AdminCancelled { restock: false } } -> true
    _ -> false

servicesOf :: World -> Services
servicesOf world = servicesWithDb world world.db

servicesWithLostDbAnswers :: World -> Services
servicesWithLostDbAnswers world = servicesWithDb world (mayLoseAnswers world.db)

-- | Services where `bank.createOrder` and `bank.requestRefund` traverse `Proof.Network.request`
-- | to a separate `bank` process, so HTTP answers can be lost while BOG still processes the call.
servicesWithLossyBank :: World -> Process -> Services
servicesWithLossyBank world bankProc =
  let
    base = servicesOf world

    lossyBank :: BankService
    lossyBank =
      base.bank
        { createOrder = \req ->
            attempt (request bankProc ("bank.createOrder " <> req.idempotencyKey) (base.bank.createOrder req)) <#> case _ of
              Right res -> res
              Left err -> Left (BankCreateTransientError (message err))
        , requestRefund = \req ->
            attempt (request bankProc ("bank.requestRefund " <> req.idempotencyKey) (base.bank.requestRefund req)) <#> case _ of
              Right res -> res
              Left err -> Left (BankRefundTransientError (message err))
        }
  in
    base { bank = lossyBank }

servicesWithDb :: World -> Database -> Services
servicesWithDb world db =
  { db: databaseService world db
  , bank: bankService world
  , mail: mailService world
  , clock: clockService world
  , ids: idService world
  , cache: cacheService world
  }

clockService :: World -> ClockService
clockService world =
  { now: liftEffect (Ref.read world.clock)
  }

idService :: World -> IdService
idService world =
  { newOrderId: nextId "ord-"
  , newOrderNumber: nextId "MRV-"
  , newAccessToken: nextId "tok-"
  , newIdempotencyKey: nextId "ikey-"
  , newOutboxId: nextId "out-"
  , newLoginCodeId: nextId "otp-"
  , newLoginCode: nextId "CODE-"
  , hashLoginCode: \c -> pure ("hash:" <> c)
  }
  where
  nextId prefix = liftEffect do
    n <- Ref.modify (_ + 1) world.idSeq
    pure (prefix <> show n)

cacheService :: World -> CacheService
cacheService world =
  { invalidateProducts: \pids -> liftEffect (Ref.modify_ (_ <> pids) world.cacheInvalidations)
  }

bankService :: World -> BankService
bankService world =
  { createOrder: \req -> do
      anyTime ("bank.createOrder " <> req.idempotencyKey)
      liftEffect do
        st <- Ref.read world.bank
        case Map.lookup req.idempotencyKey st.ordersByKey of
          Just existing ->
            pure (Right { bankOrderId: existing.bankOrderId, paymentUrl: existing.paymentUrl })
          Nothing -> case st.createBehaviour of
            BankCreateOk initialStatus -> do
              let
                bankOrderId = "bog-" <> show st.nextSeq
                paymentUrl = "https://bank.test/pay/" <> bankOrderId
                entry =
                  { bankOrderId
                  , paymentUrl
                  , idempotencyKey: req.idempotencyKey
                  , status: initialStatus
                  }
                nextCharges = case initialStatus of
                  ReceiptPaid _ -> Array.snoc st.charges bankOrderId
                  _ -> st.charges
              Ref.write
                ( st
                    { nextSeq = st.nextSeq + 1
                    , ordersByKey = Map.insert req.idempotencyKey entry st.ordersByKey
                    , ordersById = Map.insert bankOrderId entry st.ordersById
                    , charges = nextCharges
                    }
                )
                world.bank
              pure (Right { bankOrderId, paymentUrl })
            BankCreateRefuse code ->
              pure (Left (BankCreateDefinitiveRefusal code ("refused " <> show code)))
            BankCreateTransient ->
              pure (Left (BankCreateTransientError "bank temporary error"))
            _ ->
              pure (Left (BankCreateTransientError "unexpected bank behaviour"))

  , getOrderStatus: \bankOrderId -> do
      anyTime ("bank.getOrderStatus " <> bankOrderId)
      liftEffect do
        st <- Ref.modify (\s -> s { statusPolls = s.statusPolls + 1 }) world.bank
        case Map.lookup bankOrderId st.ordersById of
          Nothing -> pure (Right ReceiptPending)
          Just entry -> pure (Right entry.status)

  , requestRefund: \{ bankOrderId, idempotencyKey } -> do
      anyTime ("bank.requestRefund " <> idempotencyKey)
      liftEffect do
        st <- Ref.read world.bank
        case Map.lookup idempotencyKey st.refundKeys of
          Just _ -> pure (Right unit)
          Nothing -> case Map.lookup bankOrderId st.ordersById of
            Nothing -> pure (Left (BankRefundRefused "unknown bank order"))
            Just entry -> case st.refundBehaviour of
              BankRefundRefuseSync ->
                pure (Left (BankRefundRefused "refund refused by bank"))
              BankRefundStayRequested -> do
                let updated = entry { status = ReceiptRefundRequested }
                Ref.write
                  ( st
                      { ordersById = Map.insert bankOrderId updated st.ordersById
                      , ordersByKey = Map.insert entry.idempotencyKey updated st.ordersByKey
                      , refundKeys = Map.insert idempotencyKey bankOrderId st.refundKeys
                      }
                  )
                  world.bank
                pure (Right unit)
              BankRefundCompleteSync -> do
                let
                  updated = entry { status = ReceiptRefunded }
                  nextRefundsPaid =
                    if Array.elem bankOrderId st.refundsPaid then st.refundsPaid
                    else Array.snoc st.refundsPaid bankOrderId
                Ref.write
                  ( st
                      { ordersById = Map.insert bankOrderId updated st.ordersById
                      , ordersByKey = Map.insert entry.idempotencyKey updated st.ordersByKey
                      , refundKeys = Map.insert idempotencyKey bankOrderId st.refundKeys
                      , refundsPaid = nextRefundsPaid
                      }
                  )
                  world.bank
                pure (Right unit)
              _ ->
                pure (Left (BankRefundTransientError "bank refund temporary error"))
  }

mailService :: World -> MailService
mailService world =
  { sendOrderEmail: \email -> do
      anyTime ("mail.sendOrderEmail " <> email.outboxId)
      liftEffect do
        st <- Ref.read world.mail
        if st.failOrderEmails then
          pure (Left "smtp unavailable")
        else do
          Ref.write (st { sentOrderEmails = Array.snoc st.sentOrderEmails email }) world.mail
          pure (Right unit)

  , sendDirectLoginCode: \email -> do
      anyTime ("mail.sendDirectLoginCode " <> email.recipient)
      liftEffect do
        Ref.modify_ (\st -> st { sentLoginCodes = Array.snoc st.sentLoginCodes email }) world.mail
        pure (Right unit)

  , sendShopAlert: \alert -> do
      anyTime ("mail.sendShopAlert " <> alert.orderId)
      liftEffect do
        st <- Ref.read world.mail
        if st.failAlerts then
          pure (Left "alert webhook unavailable")
        else do
          Ref.write (st { sentShopAlerts = Array.snoc st.sentShopAlerts alert }) world.mail
          pure (Right unit)
  }

databaseService :: World -> Database -> DatabaseService
databaseService world db =
  { reserveOrder: \newOrder -> do
      let
        orderRow :: OrderRecord
        orderRow =
          { id: newOrder.id
          , orderNumber: newOrder.orderNumber
          , accessToken: newOrder.accessToken
          , browserId: newOrder.browserId
          , unpaidBrowserId: unpaidBrowserIdOf (Unpaid AwaitingBankOrder) newOrder.browserId
          , customerEmail: newOrder.customerEmail
          , language: newOrder.language
          , fulfilment: newOrder.fulfilment
          , lines: newOrder.lines
          , total: newOrder.total
          , bankIdempotencyKey: newOrder.bankIdempotencyKey
          , bankOrderId: Nothing
          , paymentUrl: Nothing
          , state: Unpaid AwaitingBankOrder
          , alerts: noAlerts
          , createdAt: newOrder.createdAt
          }
      -- | Statement 1: insert order FIRST (so retries hit `orders.unpaid_browser_id` or `orders.id`).
      -- | Statement 2: insert order_lines checking product existence (FK) and current price (CHECK).
      -- | Statement 3+: decrement product stock (CHECK stock >= 0).
      res <- batch db ("reserveOrder " <> newOrder.id) ado
        _ <- insert world.orders orderRow
        _ <- insertFrom world.orderLines (buildLineRows newOrder.id newOrder.lines <$> from world.products)
        _ <- for_ newOrder.lines \line ->
          update world.products (\p -> p.productId == line.productId) \p ->
            p { stock = p.stock - line.quantity }
        in unit
      case res of
        Right _ -> pure (Right unit)
        Left (Unique "orders.unpaid_browser_id") -> pure (Left UniqueUnpaidBrowser)
        Left (Unique "orders.id") -> pure (Left UniqueOrderId)
        Left ForeignKey -> pure (Left ProductMissing)
        Left (Check "price_unchanged") -> pure (Left PriceMismatch)
        Left (Check "stock_non_negative") -> pure (Left InsufficientStock)
        Left other -> throwError (error ("reserveOrder unexpected violation: " <> show other))

  , findOrderById: \orderId ->
      mustBatch db ("findOrderById " <> orderId)
        (select (Array.find (\o -> o.id == orderId) <$> from world.orders))

  , findOrderByBankOrderId: \bankOrderId ->
      mustBatch db ("findOrderByBankOrderId " <> bankOrderId)
        (select (Array.find (\o -> o.bankOrderId == Just bankOrderId) <$> from world.orders))

  , findUnpaidOrderByBrowser: \browserId ->
      mustBatch db ("findUnpaidOrderByBrowser " <> browserId)
        (select (Array.find (\o -> o.unpaidBrowserId == Just browserId) <$> from world.orders))

  , saveBankOrder: \orderId details ->
      mustBatch db ("saveBankOrder " <> orderId) ado
        _ <- update world.orders (\o -> o.id == orderId && o.state == Unpaid AwaitingBankOrder) \o ->
          o
            { state = Unpaid (AwaitingPayment details)
            , bankOrderId = Just details.bankOrderId
            , paymentUrl = Just details.paymentUrl
            }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in order

  , rejectAwaitingBankOrder: \orderId ->
      mustBatch db ("rejectAwaitingBankOrder " <> orderId) ado
        -- | Return stock BEFORE changing order state so the subquery sees `AwaitingBankOrder`.
        _ <- updateFrom (matchingLinesFor (\o -> o.id == orderId && o.state == Unpaid AwaitingBankOrder)) world.products
          (\lines p -> lineQtyFor p.productId lines > 0)
          (\lines p -> p { stock = p.stock + lineQtyFor p.productId lines })
        _ <- update world.orders (\o -> o.id == orderId && o.state == Unpaid AwaitingBankOrder) \o ->
          o { state = Rejected, unpaidBrowserId = Nothing }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in order

  , markOrderPaid: \{ orderId, outboxId, now } ->
      mustBatch db ("markOrderPaid " <> orderId) ado
        -- | Enqueue email BEFORE changing order state so the subquery sees `AwaitingPayment`.
        _ <- insertIfNewFrom world.outbox
          ( buildOutboxFor (\o -> o.id == orderId && isAwaitingPayment o.state) outboxId OrderConfirmedEmail now
              <$> from world.orders
          )
        updated <- update world.orders (\o -> o.id == orderId && isAwaitingPayment o.state) \o ->
          o { state = Paid, unpaidBrowserId = Nothing }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in { order, transitioned: updated > 0 }

  , markOrderRejected: \orderId ->
      mustBatch db ("markOrderRejected " <> orderId) ado
        -- | Return stock BEFORE changing order state so the subquery sees `AwaitingPayment`.
        _ <- updateFrom (matchingLinesFor (\o -> o.id == orderId && isAwaitingPayment o.state)) world.products
          (\lines p -> lineQtyFor p.productId lines > 0)
          (\lines p -> p { stock = p.stock + lineQtyFor p.productId lines })
        updated <- update world.orders (\o -> o.id == orderId && isAwaitingPayment o.state) \o ->
          o { state = Rejected, unpaidBrowserId = Nothing }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in { order, transitioned: updated > 0 }

  , applyLatePaymentPaid: \{ orderId, outboxId, now } -> do
      res <- batch db ("applyLatePaymentPaid " <> orderId) ado
        -- | Retake stock ONLY if the order is still `Rejected`; fails `CHECK (stock >= 0)` if gone.
        _ <- updateFrom (matchingLinesFor (\o -> o.id == orderId && o.state == Rejected)) world.products
          (\lines p -> lineQtyFor p.productId lines > 0)
          (\lines p -> p { stock = p.stock - lineQtyFor p.productId lines })
        _ <- insertIfNewFrom world.outbox
          ( buildOutboxFor (\o -> o.id == orderId && o.state == Rejected) outboxId OrderConfirmedEmail now
              <$> from world.orders
          )
        updated <- update world.orders (\o -> o.id == orderId && o.state == Rejected) \o ->
          o { state = Paid }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in { updated, order }
      case res of
        Left (Check "stock_non_negative") -> pure LatePaymentNoStock
        Left other -> throwError (error ("applyLatePaymentPaid unexpected violation: " <> show other))
        Right { updated, order }
          | updated > 0 -> case order of
              Just o -> pure (LatePaymentStockRetaken o)
              Nothing -> pure (LatePaymentNotRejected Nothing)
          | otherwise -> pure (LatePaymentNotRejected order)

  , markLatePaymentRefundWanted: \orderId ->
      -- | Never touches `products`: a late-payment out-of-stock refund holds no stock.
      mustBatch db ("markLatePaymentRefundWanted " <> orderId) ado
        updated <- update world.orders (\o -> o.id == orderId && o.state == Rejected) \o ->
          o { state = OrderRefund { reason: LatePaymentOutOfStock, state: RefundWanted } }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in { order, transitioned: updated > 0 }

  , latchOrderAlert: \{ orderId, kind, now } ->
      mustBatch db ("latchOrderAlert " <> orderId) ado
        _ <- insertIfNewFrom world.alerts
          ( buildAlertFor (\o -> o.id == orderId && not (isAlertLatched kind o.alerts)) kind now
              <$> from world.orders
          )
        updated <- update world.orders (\o -> o.id == orderId && not (isAlertLatched kind o.alerts)) \o ->
          o { alerts = markAlertLatched kind o.alerts }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in { order, newlyLatched: updated > 0 }

  , listAwaitingBankOrder:
      mustBatch db "listAwaitingBankOrder"
        (select (Array.filter (\o -> o.state == Unpaid AwaitingBankOrder) <$> from world.orders))

  , listAwaitingPayment:
      mustBatch db "listAwaitingPayment"
        (select (Array.filter (\o -> isAwaitingPayment o.state) <$> from world.orders))

  , listPendingRefunds:
      mustBatch db "listPendingRefunds"
        (select (Array.filter (\o -> isPendingRefund o.state) <$> from world.orders))

  , markRefundRequested: \orderId ->
      mustBatch db ("markRefundRequested " <> orderId) ado
        _ <- update world.orders (\o -> o.id == orderId && isRefundWanted o.state) \o ->
          o { state = setRefundState RefundRequested o.state }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in order

  , markRefundConfirmed: \{ orderId, outboxId, now } ->
      mustBatch db ("markRefundConfirmed " <> orderId) ado
        _ <- insertIfNewFrom world.outbox
          ( buildOutboxFor (\o -> o.id == orderId && isPendingRefund o.state) outboxId OrderRefundedEmail now
              <$> from world.orders
          )
        updated <- update world.orders (\o -> o.id == orderId && isPendingRefund o.state) \o ->
          o { state = setRefundState RefundDone o.state }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in { order, transitioned: updated > 0 }

  , markRefundRefused: \{ orderId, now } ->
      mustBatch db ("markRefundRefused " <> orderId) ado
        _ <- insertIfNewFrom world.alerts
          ( buildAlertFor (\o -> o.id == orderId && isPendingRefund o.state && not (isAlertLatched RefundRefusedAlert o.alerts)) RefundRefusedAlert now
              <$> from world.orders
          )
        updated <- update world.orders (\o -> o.id == orderId && isPendingRefund o.state) \o ->
          o
            { state = setRefundState RefundRefused o.state
            , alerts = markAlertLatched RefundRefusedAlert o.alerts
            }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in { order, transitioned: updated > 0 }

  , claimDueOutbox: \now ->
      mustBatch db "claimDueOutbox"
        ( updateReturning world.outbox (\e -> canClaimOutbox now e.entry) \e ->
            e { entry = fromMaybe e.entry (claimOutbox now e.entry) }
        )

  , markOutboxSent: \outboxId ->
      mustBatch db ("markOutboxSent " <> outboxId) ado
        _ <- update world.outbox (\e -> e.id == outboxId) \e ->
          e { entry = markOutboxSent e.entry }
        in unit

  , recordOutboxFailure: \{ outboxId, now } ->
      mustBatch db ("recordOutboxFailure " <> outboxId) ado
        -- | Read outbox BEFORE updating it so `recordOutboxFailure` sees pre-failure attempts.
        _ <- insertIfNewFrom world.alerts (buildEmailFailedAlerts outboxId now)
        latchedCount <- updateFrom (emailFailedOrderIds outboxId) world.orders
          (\oids o -> Array.elem o.id oids && not (isAlertLatched EmailFailedAlert o.alerts))
          (\_ o -> o { alerts = markAlertLatched EmailFailedAlert o.alerts })
        _ <- update world.outbox (\e -> e.id == outboxId) \e ->
          e { entry = (recordOutboxFailure e.entry).entry }
        in { alertLatched: latchedCount > 0 }

  , claimDueAlerts: \now ->
      mustBatch db "claimDueAlerts"
        ( updateReturning world.alerts (canClaimAlert now) \a ->
            a { sendState = AlertClaimed { claimedUntil: Time.outboxLeaseUntil now } }
        )

  , markAlertSent: \{ orderId, kind } ->
      mustBatch db ("markAlertSent " <> orderId) ado
        _ <- update world.alerts (\a -> a.orderId == orderId && a.kind == kind) \a ->
          a { sendState = AlertSent }
        in unit

  , adminMarkReady: \{ orderId, outboxId, now } ->
      mustBatch db ("adminMarkReady " <> orderId) ado
        _ <- insertIfNewFrom world.outbox
          ( buildOutboxFor (\o -> o.id == orderId && o.state == Paid) outboxId OrderReadyEmail now
              <$> from world.orders
          )
        updated <- update world.orders (\o -> o.id == orderId && o.state == Paid) \o ->
          o { state = Ready }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in
          case order of
            Nothing -> Left AdminOrderNotFound
            Just o
              | updated > 0 -> Right o
              | otherwise -> Left (AdminInvalidOrderState o.state)

  , adminMarkPickedUp: \orderId ->
      mustBatch db ("adminMarkPickedUp " <> orderId) ado
        updated <- update world.orders (\o -> o.id == orderId && o.state == Ready) \o ->
          o { state = PickedUp }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in
          case order of
            Nothing -> Left AdminOrderNotFound
            Just o
              | updated > 0 -> Right o
              | otherwise -> Left (AdminInvalidOrderState o.state)

  , adminCancel: \{ orderId, restock } ->
      mustBatch db ("adminCancel " <> orderId) ado
        _ <-
          if restock then
            updateFrom (matchingLinesFor (\o -> o.id == orderId && (o.state == Paid || o.state == Ready))) world.products
              (\lines p -> lineQtyFor p.productId lines > 0)
              (\lines p -> p { stock = p.stock + lineQtyFor p.productId lines })
          else
            pure 0
        updated <- update world.orders (\o -> o.id == orderId && (o.state == Paid || o.state == Ready)) \o ->
          o { state = OrderRefund { reason: AdminCancelled { restock }, state: RefundWanted } }
        order <- select (Array.find (\o -> o.id == orderId) <$> from world.orders)
        in
          case order of
            Nothing -> Left AdminOrderNotFound
            Just o
              | updated > 0 -> Right o
              | otherwise -> Left (AdminInvalidOrderState o.state)

  , adminSoldInShop: \{ productId, quantity } -> do
      res <- batch db ("adminSoldInShop " <> productId) ado
        updated <- update world.products (\p -> p.productId == productId) \p ->
          p { stock = p.stock - quantity }
        prod <- select (Array.find (\p -> p.productId == productId) <$> from world.products)
        reserved <- select (unpaidReservedFor productId)
        in { updated, prod, reserved }
      case res of
        Right { updated, prod, reserved }
          | updated == 0 -> pure SoldInShopProductMissing
          | otherwise -> pure
              ( SoldInShopUpdated
                  { remainingStock: fromMaybe 0 (map _.stock prod)
                  , activeOnlineReservations: reserved
                  }
              )
        Left (Check "stock_non_negative") ->
          mustBatch db ("adminSoldInShopCheck " <> productId) ado
            prod <- select (Array.find (\p -> p.productId == productId) <$> from world.products)
            reserved <- select (unpaidReservedFor productId)
            in
              SoldInShopBlocked
                { availableStock: fromMaybe 0 (map _.stock prod)
                , reservedOnline: reserved
                }
        Left other ->
          throwError (error ("adminSoldInShop unexpected violation: " <> show other))

  , createLoginCode: \newCode -> do
      res <- batch db ("createLoginCode " <> newCode.email) ado
        _ <- insertFrom world.loginCodes
          ( ( \existing ->
                let
                  recentCount =
                    Array.length
                      ( Array.filter
                          (\c -> c.email == newCode.email && c.createdAt >= newCode.rateLimitWindowStart)
                          existing
                      )
                in
                  [ { id: newCode.id
                    , email: newCode.email
                    , codeHash: newCode.codeHash
                    , attempts: 0
                    , used: false
                    , createdAt: newCode.createdAt
                    , expiresAt: newCode.expiresAt
                    , recentCount
                    }
                  ]
            )
              <$> from world.loginCodes
          )
        in unit
      case res of
        Right _ -> pure (Right unit)
        Left (Check "login_rate_limit") -> pure (Left LoginCodeRateLimited)
        Left other -> throwError (error ("createLoginCode unexpected violation: " <> show other))

  , verifyLoginCode: \{ email, codeHash, now } ->
      mustBatch db ("verifyLoginCode " <> email) ado
        latest <- select (Array.last <<< Array.filter (\c -> c.email == email) <$> from world.loginCodes)
        _ <- updateFrom (Array.last <<< Array.filter (\c -> c.email == email) <$> from world.loginCodes) world.loginCodes
          ( \mLatest row -> case mLatest of
              Just target ->
                row.id == target.id
                  && not row.used
                  && not (Time.isExpired { expiresAt: row.expiresAt, now })
                  && row.attempts < Time.otpMaxAttempts
              Nothing -> false
          )
          ( \_ row ->
              if row.codeHash == codeHash then
                row { used = true, attempts = row.attempts + 1 }
              else
                row { attempts = row.attempts + 1 }
          )
        in
          case latest of
            Nothing -> LoginCodeNotFound
            Just target
              | target.used -> LoginCodeAlreadyUsed
              | Time.isExpired { expiresAt: target.expiresAt, now } -> LoginCodeExpired
              | target.attempts >= Time.otpMaxAttempts -> LoginCodeTooManyAttempts
              | target.codeHash == codeHash -> LoginCodeVerified email
              | target.attempts + 1 >= Time.otpMaxAttempts -> LoginCodeTooManyAttempts
              | otherwise -> LoginCodeMismatch
  }
  where
  mustBatch :: forall a. Database -> String -> Batch a -> Aff a
  mustBatch d name b = batch d name b >>= case _ of
    Right a -> pure a
    Left violation -> throwError (error (name <> " failed constraint: " <> show violation))

  buildLineRows orderId lines prods =
    map
      ( \line ->
          let
            currentPrice = fromMaybe line.unitPrice (map _.price (Array.find (\p -> p.productId == line.productId) prods))
          in
            { orderId
            , productId: line.productId
            , unitPrice: line.unitPrice
            , currentPrice
            , quantity: line.quantity
            }
      )
      lines

  matchingLinesFor pred = ado
    ords <- from world.orders
    lines <- from world.orderLines
    in
      let
        matchingIds = map _.id (Array.filter pred ords)
      in
        Array.filter (\l -> Array.elem l.orderId matchingIds) lines

  unpaidReservedFor pid = ado
    ords <- from world.orders
    lines <- from world.orderLines
    in
      let
        unpaidIds = map _.id (Array.filter (\o -> isUnpaid o.state) ords)
      in
        sum
          ( map _.quantity
              (Array.filter (\l -> l.productId == pid && Array.elem l.orderId unpaidIds) lines)
          )

  lineQtyFor pid lines =
    foldl (\acc l -> if l.productId == pid then acc + l.quantity else acc) 0 lines

  buildOutboxFor pred outboxId kind now ords =
    map
      ( \o ->
          { id: outboxId
          , orderId: o.id
          , orderNumber: o.orderNumber
          , accessToken: o.accessToken
          , recipient: o.customerEmail
          , language: o.language
          , kind
          , entry: newOutboxEntry
          , createdAt: now
          }
      )
      (Array.filter pred ords)

  buildAlertFor pred kind now ords =
    map
      ( \o ->
          { orderId: o.id
          , orderNumber: o.orderNumber
          , kind
          , sendState: AlertPending
          , createdAt: now
          }
      )
      (Array.filter pred ords)

  emailFailedOrderIds outboxId =
    Array.mapMaybe
      ( \e ->
          if e.id == outboxId && isJust (recordOutboxFailure e.entry).alert then Just e.orderId
          else Nothing
      )
      <$> from world.outbox

  buildEmailFailedAlerts outboxId now = ado
    oids <- emailFailedOrderIds outboxId
    ords <- from world.orders
    in
      map
        ( \o ->
            { orderId: o.id
            , orderNumber: o.orderNumber
            , kind: EmailFailedAlert
            , sendState: AlertPending
            , createdAt: now
            }
        )
        (Array.filter (\o -> Array.elem o.id oids && not (isAlertLatched EmailFailedAlert o.alerts)) ords)

isAwaitingPayment :: OrderState -> Boolean
isAwaitingPayment = case _ of
  Unpaid (AwaitingPayment _) -> true
  _ -> false

isRefundWanted :: OrderState -> Boolean
isRefundWanted = case _ of
  OrderRefund { state: RefundWanted } -> true
  _ -> false

isPendingRefund :: OrderState -> Boolean
isPendingRefund = case _ of
  OrderRefund { state: RefundWanted } -> true
  OrderRefund { state: RefundRequested } -> true
  _ -> false

setRefundState :: RefundState -> OrderState -> OrderState
setRefundState next = case _ of
  OrderRefund r -> OrderRefund (r { state = next })
  other -> other

canClaimAlert :: Timestamp -> AlertRecord -> Boolean
canClaimAlert now alert = case alert.sendState of
  AlertPending -> true
  AlertClaimed { claimedUntil } -> Time.isOutboxClaimExpired { claimedUntil, now }
  AlertSent -> false
