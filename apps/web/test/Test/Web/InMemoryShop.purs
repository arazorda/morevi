-- | In-memory `DatabaseService` + `ShopQueries` test implementation matching all atomic
-- | batch invariants from `Morevi.Shop` and the shared `Server.ShopQueries` contract.
module Test.Web.InMemoryShop
  ( InMemoryShop
  , StoreState
  , StoredSession
  , newInMemoryShop
  , getProductStock
  , findOrderByIdRaw
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Morevi.Cart (CartLine, ProductId)
import Morevi.Cart as Cart
import Morevi.Money as Money
import Morevi.Order
  ( AlertKind(..)
  , OrderEmailKind(..)
  , OrderState(..)
  , OutboxState(..)
  , RefundReason(..)
  , RefundState(..)
  , UnpaidStage(..)
  , canClaimOutbox
  , claimOutbox
  , isUnpaid
  , latchAlert
  , markOutboxSent
  , newOutboxEntry
  , noAlerts
  , recordOutboxFailure
  )
import Morevi.Shop
  ( AdminError(..)
  , AlertRecord
  , AlertSendState(..)
  , DatabaseService
  , LatePaymentPaidResult(..)
  , LoginCodeCreateError(..)
  , LoginCodeRecord
  , LoginCodeVerifyResult(..)
  , OrderRecord
  , OutboxItem
  , ReserveBatchError(..)
  , SoldInShopBatchResult(..)
  , loginCodeRateLimitMax
  , normalizeEmail
  , unpaidBrowserIdOf
  )
import Morevi.Time (Timestamp)
import Morevi.Time as Time
import Server.ShopQueries (ShopQueries, UpsertProductInput)

type StoredSession =
  { id :: String
  , tokenHash :: String
  , email :: String
  , createdAt :: Timestamp
  , expiresAt :: Timestamp
  }

type StoreState =
  { products :: Array UpsertProductInput
  , orders :: Array OrderRecord
  , outbox :: Array OutboxItem
  , alerts :: Array AlertRecord
  , loginCodes :: Array LoginCodeRecord
  , sessions :: Array StoredSession
  , adminEmails :: Array String
  }

type InMemoryShop =
  { db :: DatabaseService
  , queries :: ShopQueries
  , stateRef :: Ref StoreState
  }

newInMemoryShop :: Effect InMemoryShop
newInMemoryShop = do
  stateRef <- Ref.new
    { products: []
    , orders: []
    , outbox: []
    , alerts: []
    , loginCodes: []
    , sessions: []
    , adminEmails: []
    }
  pure
    { db: mkDatabaseService stateRef
    , queries: mkShopQueries stateRef
    , stateRef
    }

getProductStock :: InMemoryShop -> ProductId -> Aff (Maybe Int)
getProductStock shop productId = liftEffect do
  st <- Ref.read shop.stateRef
  pure (map _.stock (Array.find (\p -> p.id == productId) st.products))

findOrderByIdRaw :: InMemoryShop -> String -> Aff (Maybe OrderRecord)
findOrderByIdRaw shop orderId = liftEffect do
  st <- Ref.read shop.stateRef
  pure (Array.find (\o -> o.id == orderId) st.orders)

mkDatabaseService :: Ref StoreState -> DatabaseService
mkDatabaseService stateRef =
  { reserveOrder: \newOrder -> liftEffect do
      st <- Ref.read stateRef
      if Array.any (\o -> o.id == newOrder.id) st.orders then
        pure (Left UniqueOrderId)
      else if Array.any (\o -> o.unpaidBrowserId == Just newOrder.browserId) st.orders then
        pure (Left UniqueUnpaidBrowser)
      else case validateStockAndPrices st.products newOrder.lines of
        Left err -> pure (Left err)
        Right nextProducts -> do
          let
            order :: OrderRecord
            order =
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
          Ref.write (st { products = nextProducts, orders = Array.snoc st.orders order }) stateRef
          pure (Right unit)

  , findOrderById: \orderId -> liftEffect do
      st <- Ref.read stateRef
      pure (Array.find (\o -> o.id == orderId) st.orders)

  , findOrderByBankOrderId: \bankOrderId -> liftEffect do
      st <- Ref.read stateRef
      pure (Array.find (\o -> o.bankOrderId == Just bankOrderId) st.orders)

  , findUnpaidOrderByBrowser: \browserId -> liftEffect do
      st <- Ref.read stateRef
      pure (Array.find (\o -> o.unpaidBrowserId == Just browserId) st.orders)

  , saveBankOrder: \orderId details -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure Nothing
        Just existing -> case existing.state of
          Unpaid AwaitingBankOrder -> do
            let
              updated = existing
                { bankOrderId = Just details.bankOrderId
                , paymentUrl = Just details.paymentUrl
                , state = Unpaid (AwaitingPayment details)
                }
            Ref.write (st { orders = replaceOrder updated st.orders }) stateRef
            pure (Just updated)
          _ -> pure (Just existing)

  , rejectAwaitingBankOrder: \orderId -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure Nothing
        Just existing -> case existing.state of
          Unpaid AwaitingBankOrder -> do
            let
              updated = existing { state = Rejected, unpaidBrowserId = Nothing }
              nextProducts = adjustStock 1 existing.lines st.products
            Ref.write (st { orders = replaceOrder updated st.orders, products = nextProducts }) stateRef
            pure (Just updated)
          _ -> pure (Just existing)

  , markOrderPaid: \{ orderId, outboxId, now } -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure { order: Nothing, transitioned: false }
        Just existing -> case existing.state of
          Unpaid (AwaitingPayment _) -> do
            let
              updated = existing { state = Paid, unpaidBrowserId = Nothing }
              outboxItem = mkOutboxItem outboxId updated OrderConfirmedEmail now
            Ref.write
              ( st
                  { orders = replaceOrder updated st.orders
                  , outbox = Array.snoc st.outbox outboxItem
                  }
              )
              stateRef
            pure { order: Just updated, transitioned: true }
          _ -> pure { order: Just existing, transitioned: false }

  , markOrderRejected: \orderId -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure { order: Nothing, transitioned: false }
        Just existing -> case existing.state of
          Unpaid (AwaitingPayment _) -> do
            let
              updated = existing { state = Rejected, unpaidBrowserId = Nothing }
              nextProducts = adjustStock 1 existing.lines st.products
            Ref.write (st { orders = replaceOrder updated st.orders, products = nextProducts }) stateRef
            pure { order: Just updated, transitioned: true }
          _ -> pure { order: Just existing, transitioned: false }

  , applyLatePaymentPaid: \{ orderId, outboxId, now } -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure (LatePaymentNotRejected Nothing)
        Just existing -> case existing.state of
          Rejected ->
            if hasStockForLines st.products existing.lines then do
              let
                updated = existing { state = Paid, unpaidBrowserId = Nothing }
                nextProducts = adjustStock (-1) existing.lines st.products
                outboxItem = mkOutboxItem outboxId updated OrderConfirmedEmail now
              Ref.write
                ( st
                    { orders = replaceOrder updated st.orders
                    , products = nextProducts
                    , outbox = Array.snoc st.outbox outboxItem
                    }
                )
                stateRef
              pure (LatePaymentStockRetaken updated)
            else
              pure LatePaymentNoStock
          _ -> pure (LatePaymentNotRejected (Just existing))

  , markLatePaymentRefundWanted: \orderId -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure { order: Nothing, transitioned: false }
        Just existing -> case existing.state of
          Rejected -> do
            let updated = existing { state = OrderRefund { reason: LatePaymentOutOfStock, state: RefundWanted } }
            Ref.write (st { orders = replaceOrder updated st.orders }) stateRef
            pure { order: Just updated, transitioned: true }
          _ -> pure { order: Just existing, transitioned: false }

  , latchOrderAlert: \{ orderId, kind, now } -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure { order: Nothing, newlyLatched: false }
        Just existing -> do
          let { latch, shouldSend } = latchAlert kind existing.alerts
          if shouldSend then do
            let
              updated = existing { alerts = latch }
              alertRec =
                { orderId: existing.id
                , orderNumber: existing.orderNumber
                , kind
                , sendState: AlertPending
                , createdAt: now
                }
            Ref.write
              ( st
                  { orders = replaceOrder updated st.orders
                  , alerts = Array.snoc st.alerts alertRec
                  }
              )
              stateRef
            pure { order: Just updated, newlyLatched: true }
          else
            pure { order: Just existing, newlyLatched: false }

  , listAwaitingBankOrder: liftEffect do
      st <- Ref.read stateRef
      pure (Array.filter (\o -> o.state == Unpaid AwaitingBankOrder) st.orders)

  , listAwaitingPayment: liftEffect do
      st <- Ref.read stateRef
      pure
        ( Array.filter
            ( \o -> case o.state of
                Unpaid (AwaitingPayment _) -> true
                _ -> false
            )
            st.orders
        )

  , listPendingRefunds: liftEffect do
      st <- Ref.read stateRef
      pure
        ( Array.filter
            ( \o -> case o.state of
                OrderRefund { state: RefundWanted } -> true
                OrderRefund { state: RefundRequested } -> true
                _ -> false
            )
            st.orders
        )

  , markRefundRequested: \orderId -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure Nothing
        Just existing -> case existing.state of
          OrderRefund r | r.state == RefundWanted -> do
            let updated = existing { state = OrderRefund (r { state = RefundRequested }) }
            Ref.write (st { orders = replaceOrder updated st.orders }) stateRef
            pure (Just updated)
          _ -> pure (Just existing)

  , markRefundConfirmed: \{ orderId, outboxId, now } -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure { order: Nothing, transitioned: false }
        Just existing -> case existing.state of
          OrderRefund r | r.state == RefundWanted || r.state == RefundRequested -> do
            let
              updated = existing { state = OrderRefund (r { state = RefundDone }) }
              outboxItem = mkOutboxItem outboxId updated OrderRefundedEmail now
            Ref.write
              ( st
                  { orders = replaceOrder updated st.orders
                  , outbox = Array.snoc st.outbox outboxItem
                  }
              )
              stateRef
            pure { order: Just updated, transitioned: true }
          _ -> pure { order: Just existing, transitioned: false }

  , markRefundRefused: \{ orderId, now } -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure { order: Nothing, transitioned: false }
        Just existing -> case existing.state of
          OrderRefund r | r.state == RefundWanted || r.state == RefundRequested -> do
            let
              { latch, shouldSend } = latchAlert RefundRefusedAlert existing.alerts
              updated = existing { state = OrderRefund (r { state = RefundRefused }), alerts = latch }
              nextAlerts =
                if shouldSend then
                  Array.snoc st.alerts
                    { orderId: existing.id
                    , orderNumber: existing.orderNumber
                    , kind: RefundRefusedAlert
                    , sendState: AlertPending
                    , createdAt: now
                    }
                else
                  st.alerts
            Ref.write (st { orders = replaceOrder updated st.orders, alerts = nextAlerts }) stateRef
            pure { order: Just updated, transitioned: true }
          _ -> pure { order: Just existing, transitioned: false }

  , claimDueOutbox: \now -> liftEffect do
      st <- Ref.read stateRef
      let
        step acc item =
          if canClaimOutbox now item.entry then
            let
              claimedEntry = fromMaybe item.entry (claimOutbox now item.entry)
              claimedItem = item { entry = claimedEntry }
            in
              { claimed: Array.snoc acc.claimed claimedItem
              , all: Array.snoc acc.all claimedItem
              }
          else
            acc { all = Array.snoc acc.all item }
        res = foldl step { claimed: [], all: [] } st.outbox
      Ref.write (st { outbox = res.all }) stateRef
      pure res.claimed

  , markOutboxSent: \outboxId -> liftEffect do
      Ref.modify_
        ( \st ->
            st
              { outbox = map
                  (\item -> if item.id == outboxId then item { entry = markOutboxSent item.entry } else item)
                  st.outbox
              }
        )
        stateRef

  , recordOutboxFailure: \{ outboxId, now } -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\item -> item.id == outboxId) st.outbox of
        Nothing -> pure { alertLatched: false }
        Just item -> do
          let
            { entry: nextEntry, alert } = recordOutboxFailure item.entry
            nextOutbox = map
              (\i -> if i.id == outboxId then i { entry = nextEntry } else i)
              st.outbox
          case alert of
            Just EmailFailedAlert ->
              case Array.find (\o -> o.id == item.orderId) st.orders of
                Just order -> do
                  let { latch, shouldSend } = latchAlert EmailFailedAlert order.alerts
                  let
                    nextOrders =
                      if shouldSend then replaceOrder (order { alerts = latch }) st.orders
                      else st.orders
                    nextAlerts =
                      if shouldSend then
                        Array.snoc st.alerts
                          { orderId: order.id
                          , orderNumber: order.orderNumber
                          , kind: EmailFailedAlert
                          , sendState: AlertPending
                          , createdAt: now
                          }
                      else
                        st.alerts
                  Ref.write (st { outbox = nextOutbox, orders = nextOrders, alerts = nextAlerts }) stateRef
                  pure { alertLatched: shouldSend }
                Nothing -> do
                  Ref.write (st { outbox = nextOutbox }) stateRef
                  pure { alertLatched: false }
            _ -> do
              Ref.write (st { outbox = nextOutbox }) stateRef
              pure { alertLatched: false }

  , claimDueAlerts: \now -> liftEffect do
      st <- Ref.read stateRef
      let
        isDue alert = case alert.sendState of
          AlertPending -> true
          AlertClaimed { claimedUntil } -> Time.isExpired { expiresAt: claimedUntil, now }
          AlertSent -> false
        step acc alert =
          if isDue alert then
            let
              claimed = alert { sendState = AlertClaimed { claimedUntil: Time.outboxLeaseUntil now } }
            in
              { claimed: Array.snoc acc.claimed claimed
              , all: Array.snoc acc.all claimed
              }
          else
            acc { all = Array.snoc acc.all alert }
        res = foldl step { claimed: [], all: [] } st.alerts
      Ref.write (st { alerts = res.all }) stateRef
      pure res.claimed

  , markAlertSent: \{ orderId, kind } -> liftEffect do
      Ref.modify_
        ( \st ->
            st
              { alerts = map
                  ( \a ->
                      if a.orderId == orderId && a.kind == kind then a { sendState = AlertSent }
                      else a
                  )
                  st.alerts
              }
        )
        stateRef

  , adminMarkReady: \{ orderId, outboxId, now } -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure (Left AdminOrderNotFound)
        Just existing -> case existing.state of
          Paid -> do
            let
              updated = existing { state = Ready }
              outboxItem = mkOutboxItem outboxId updated OrderReadyEmail now
            Ref.write
              ( st
                  { orders = replaceOrder updated st.orders
                  , outbox = Array.snoc st.outbox outboxItem
                  }
              )
              stateRef
            pure (Right updated)
          other -> pure (Left (AdminInvalidOrderState other))

  , adminMarkPickedUp: \orderId -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure (Left AdminOrderNotFound)
        Just existing -> case existing.state of
          Ready -> do
            let updated = existing { state = PickedUp }
            Ref.write (st { orders = replaceOrder updated st.orders }) stateRef
            pure (Right updated)
          other -> pure (Left (AdminInvalidOrderState other))

  , adminCancel: \{ orderId, restock } -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\o -> o.id == orderId) st.orders of
        Nothing -> pure (Left AdminOrderNotFound)
        Just existing -> case existing.state of
          Paid -> doCancel st existing restock
          Ready -> doCancel st existing restock
          other -> pure (Left (AdminInvalidOrderState other))

  , adminSoldInShop: \{ productId, quantity } -> liftEffect do
      st <- Ref.read stateRef
      case Array.find (\p -> p.id == productId) st.products of
        Nothing -> pure SoldInShopProductMissing
        Just prod -> do
          let
            reservedOnline = foldl
              ( \acc o ->
                  if isUnpaid o.state then
                    acc + Cart.totalRequestedFor productId o.lines
                  else
                    acc
              )
              0
              st.orders
          if prod.stock >= quantity then do
            let
              remainingStock = prod.stock - quantity
              nextProducts = map
                (\p -> if p.id == productId then p { stock = remainingStock } else p)
                st.products
            Ref.write (st { products = nextProducts }) stateRef
            pure (SoldInShopUpdated { remainingStock, activeOnlineReservations: reservedOnline })
          else
            pure (SoldInShopBlocked { availableStock: prod.stock, reservedOnline })

  , createLoginCode: \newCode -> liftEffect do
      st <- Ref.read stateRef
      let
        recentCount = Array.length
          ( Array.filter
              (\c -> c.email == newCode.email && c.createdAt >= newCode.rateLimitWindowStart)
              st.loginCodes
          )
      if recentCount >= loginCodeRateLimitMax then
        pure (Left LoginCodeRateLimited)
      else do
        let
          rec :: LoginCodeRecord
          rec =
            { id: newCode.id
            , email: newCode.email
            , codeHash: newCode.codeHash
            , attempts: 0
            , used: false
            , createdAt: newCode.createdAt
            , expiresAt: newCode.expiresAt
            }
        Ref.write (st { loginCodes = Array.snoc st.loginCodes rec }) stateRef
        pure (Right unit)

  , verifyLoginCode: \{ email, codeHash, now } -> liftEffect do
      st <- Ref.read stateRef
      let matching = Array.filter (\c -> c.email == email) st.loginCodes
      case Array.last matching of
        Nothing -> pure LoginCodeNotFound
        Just latest
          | latest.used -> pure LoginCodeAlreadyUsed
          | Time.isExpired { expiresAt: latest.expiresAt, now } -> pure LoginCodeExpired
          | latest.attempts >= Time.otpMaxAttempts -> pure LoginCodeTooManyAttempts
          | latest.codeHash == codeHash -> do
              let
                nextCodes = map
                  (\c -> if c.id == latest.id then c { used = true } else c)
                  st.loginCodes
              Ref.write (st { loginCodes = nextCodes }) stateRef
              pure (LoginCodeVerified latest.email)
          | otherwise -> do
              let
                nextCodes = map
                  (\c -> if c.id == latest.id then c { attempts = c.attempts + 1 } else c)
                  st.loginCodes
              Ref.write (st { loginCodes = nextCodes }) stateRef
              pure LoginCodeMismatch
  }
  where
  doCancel st existing restock = do
    let
      updated = existing
        { state = OrderRefund { reason: AdminCancelled { restock }, state: RefundWanted }
        }
      nextProducts =
        if restock then adjustStock 1 existing.lines st.products
        else st.products
    Ref.write (st { orders = replaceOrder updated st.orders, products = nextProducts }) stateRef
    pure (Right updated)

mkShopQueries :: Ref StoreState -> ShopQueries
mkShopQueries stateRef =
  { findOrderByAccessToken: \token -> liftEffect do
      st <- Ref.read stateRef
      pure (Array.find (\o -> o.accessToken == token) st.orders)

  , listOrdersByCustomerEmail: \rawEmail -> liftEffect do
      st <- Ref.read stateRef
      let email = normalizeEmail rawEmail
      pure (Array.filter (\o -> normalizeEmail o.customerEmail == email) st.orders)

  , listLegacyOrdersByCustomerEmail: \_ -> pure []

  , listAdminOrders: \{ limit } -> liftEffect do
      st <- Ref.read stateRef
      pure (Array.take (clamp 1 200 limit) st.orders)

  , listAdminActiveProducts: \{ limit } -> liftEffect do
      st <- Ref.read stateRef
      let
        active = Array.take (clamp 1 200 limit) (Array.filter (\p -> p.status == "active") st.products)
        reservedFor pid =
          sum
            ( Array.mapMaybe
                ( \o ->
                    if isUnpaid o.state then
                      Just (sum (map _.quantity (Array.filter (\l -> l.productId == pid) o.lines)))
                    else
                      Nothing
                )
                st.orders
            )
      pure $ map
        ( \p ->
            { id: p.id
            , slug: p.slug
            , artist: p.artist
            , title: p.title
            , label: p.label
            , catno: ""
            , priceTetri: p.priceTetri
            , stock: p.stock
            , reservedOnline: reservedFor p.id
            , coverImageUrl: ""
            , status: p.status
            }
        )
        active

  , findOrderEmailContext: \orderId -> liftEffect do
      st <- Ref.read stateRef
      pure do
        order <- Array.find (\o -> o.id == orderId) st.orders
        let
          items = map
            ( \line ->
                let
                  title = case Array.find (\p -> p.id == line.productId) st.products of
                    Just p -> p.artist <> " — " <> p.title
                    Nothing -> line.productId
                  lt = fromMaybe Money.free (Cart.lineTotal line)
                in
                  { title
                  , quantity: line.quantity
                  , unitPrice: line.unitPrice
                  , lineTotal: lt
                  }
            )
            order.lines
        pure { items, total: order.total }

  , createSession: \session -> liftEffect do
      Ref.modify_ (\st -> st { sessions = Array.snoc st.sessions session }) stateRef

  , findSessionByTokenHash: \{ tokenHash, now } -> liftEffect do
      st <- Ref.read stateRef
      pure do
        s <- Array.find (\x -> x.tokenHash == tokenHash) st.sessions
        if Time.isExpired { expiresAt: s.expiresAt, now } then
          Nothing
        else
          let
            isAdmin = Array.elem (normalizeEmail s.email) st.adminEmails
          in
            Just { id: s.id, email: s.email, isAdmin, expiresAt: s.expiresAt }

  , deleteSessionByTokenHash: \tokenHash -> liftEffect do
      Ref.modify_
        (\st -> st { sessions = Array.filter (\x -> x.tokenHash /= tokenHash) st.sessions })
        stateRef

  , isAdminEmail: \rawEmail -> liftEffect do
      st <- Ref.read stateRef
      pure (Array.elem (normalizeEmail rawEmail) st.adminEmails)

  , listAdminAlertsOverview: \now -> liftEffect do
      st <- Ref.read stateRef
      let
        stuckCutoffMs = Time.toEpochMs now - Time.toMilliseconds (Time.minutes 20.0)
        failedOutbox = Array.filter (\item -> item.entry.state == OutboxFailed) st.outbox
        stuckOrders = Array.filter
          ( \o ->
              (isUnpaid o.state && Time.toEpochMs o.createdAt <= stuckCutoffMs)
                || o.alerts.refundRefused
                || o.alerts.emailFailed
                || o.alerts.amountMismatch
                || o.alerts.bankWaitTooLong
                || case o.state of
                  OrderRefund { state: RefundRefused } -> true
                  _ -> false
          )
          st.orders
      pure { alerts: st.alerts, failedOutbox, stuckOrders }

  , pruneExpiredAuth: \now -> liftEffect do
      st <- Ref.read stateRef
      let
        nowMs = Time.toEpochMs now
        rateWindowStartMs = nowMs - Time.toMilliseconds (Time.minutes 10.0)
        { yes: keptSessions, no: droppedSessions } =
          Array.partition (\s -> Time.toEpochMs s.expiresAt > nowMs) st.sessions
        { yes: keptCodes, no: droppedCodes } =
          Array.partition
            (\c -> Time.toEpochMs c.expiresAt > nowMs || Time.toEpochMs c.createdAt >= rateWindowStartMs)
            st.loginCodes
      Ref.write (st { sessions = keptSessions, loginCodes = keptCodes }) stateRef
      pure { deletedSessions: Array.length droppedSessions, deletedLoginCodes: Array.length droppedCodes }

  , upsertProduct: \product -> liftEffect do
      Ref.modify_
        ( \st ->
            if Array.any (\p -> p.id == product.id) st.products then
              st { products = map (\p -> if p.id == product.id then product else p) st.products }
            else
              st { products = Array.snoc st.products product }
        )
        stateRef

  , addAdminEmail: \rawEmail -> liftEffect do
      let normalized = normalizeEmail rawEmail
      Ref.modify_
        ( \st ->
            if Array.elem normalized st.adminEmails then st
            else st { adminEmails = Array.snoc st.adminEmails normalized }
        )
        stateRef
  }

validateStockAndPrices
  :: Array UpsertProductInput
  -> Array CartLine
  -> Either ReserveBatchError (Array UpsertProductInput)
validateStockAndPrices products lines = go products lines
  where
  go acc remaining = case Array.uncons remaining of
    Nothing -> Right acc
    Just { head, tail } ->
      case Array.find (\p -> p.id == head.productId) acc of
        Nothing -> Left ProductMissing
        Just prod
          | prod.status /= "active" -> Left ProductMissing
          | prod.priceTetri /= Money.toTetri head.unitPrice -> Left PriceMismatch
          | prod.stock < head.quantity -> Left InsufficientStock
          | otherwise ->
              let
                updated = map
                  (\p -> if p.id == head.productId then p { stock = p.stock - head.quantity } else p)
                  acc
              in
                go updated tail

hasStockForLines :: Array UpsertProductInput -> Array CartLine -> Boolean
hasStockForLines products lines =
  Array.all
    ( \line -> case Array.find (\p -> p.id == line.productId) products of
        Just p -> p.stock >= line.quantity
        Nothing -> false
    )
    lines

adjustStock :: Int -> Array CartLine -> Array UpsertProductInput -> Array UpsertProductInput
adjustStock sign lines products =
  foldl
    ( \acc line ->
        map
          (\p -> if p.id == line.productId then p { stock = p.stock + sign * line.quantity } else p)
          acc
    )
    products
    lines

replaceOrder :: OrderRecord -> Array OrderRecord -> Array OrderRecord
replaceOrder updated = map (\o -> if o.id == updated.id then updated else o)

mkOutboxItem :: String -> OrderRecord -> OrderEmailKind -> Timestamp -> OutboxItem
mkOutboxItem id order kind createdAt =
  { id
  , orderId: order.id
  , orderNumber: order.orderNumber
  , accessToken: order.accessToken
  , recipient: order.customerEmail
  , language: order.language
  , kind
  , entry: newOutboxEntry
  , createdAt
  }
