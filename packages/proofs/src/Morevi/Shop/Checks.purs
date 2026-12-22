-- | Concurrent, crash-anywhere `EveryOrder` checks for `morevi-shop` over the `Proof.Turso`
-- | database model.
module Morevi.Shop.Checks
  ( adminCancelNoRestockAndRefusal
  , adminPickupLifecycle
  , adminSoldInShopWarnsOnUnpaidReservation
  , amountMismatchLatchesAlertOnce
  , bankWaitAlertLatchesOnceAfterOneHour
  , callbacksTwiceAndBeforeBankId
  , checkoutRejectsPriceChangeAndMissingProduct
  , continuePayingResumesSavedOrRunsStep2
  , definitiveRefusalReleasesStockTransientNeverDoes
  , duplicateRejectionCallbacks
  , failingEmailAlertsShopOnce
  , lastCopyLostAnswersAndRetries
  , lastCopySoldOnce
  , latePaymentGetsRecordOrRefund
  , latePaymentRefundPostCrashNeverAddsStock
  , loginCodeRateLimitAndSingleUse
  , lostAnswerRetryAfterStateChange
  , lostBankCreateAnswerRecoversViaCron
  , lostBankRefundAnswerPaysRefundOnce
  , paidOrderGetsEmailDespiteCrash
  , refundPaidOnceAndRestockRule
  , unreliableWebhookAndCronFallback
  , whoPaysGetsRecordOrRefund
  ) where

import Prelude

import Control.Parallel (parTraverse, parTraverse_)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Effect.Aff (attempt, forkAff, joinFiber)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Morevi.Cart (CartLine, ProductSnapshot)
import Morevi.Fulfilment (Fulfilment(..))
import Morevi.Language (Language(..))
import Morevi.Money (Money(..))
import Morevi.Order
  ( OrderEmailKind(..)
  , OrderState(..)
  , OutboxState(..)
  , RefundReason(..)
  , RefundState(..)
  , UnpaidStage(..)
  , gelCurrency
  , outboxMaxAttempts
  )
import Morevi.Shop
  ( AdminError(..)
  , AuthError(..)
  , BankReceiptStatus(..)
  , CheckoutError(..)
  , CheckoutRequest
  , CheckoutResult(..)
  , ReconcileResult(..)
  , SoldInShopResult(..)
  , adminCancel
  , adminMarkPickedUp
  , adminMarkReady
  , adminSoldInShop
  , advanceRefunds
  , checkoutWithRetries
  , flushAlerts
  , flushOutbox
  , reconcileByBankOrderId
  , reconcileOrder
  , reconcilePendingOrders
  , recoverAwaitingBankOrders
  , requestLoginCode
  , runCronTick
  , verifyLoginCode
  )
import Morevi.Shop.World
  ( BankBehaviour(..)
  , advanceClock
  , defaultWorldConfig
  , inventoryCount
  , newWorld
  , setBankBehaviour
  , setBankOrderStatus
  , servicesOf
  , servicesWithLostDbAnswers
  , servicesWithLossyBank
  )
import Morevi.Time as Time
import Proof.Concurrent (EveryOrder, always, everyOrder, untilQuiet)
import Proof.Network (crash, newProcess, requestUnreliably, start)
import Proof.Turso (rows)

recordPrice :: Money
recordPrice = Money 4500

recordProduct :: Int -> ProductSnapshot
recordProduct stock =
  { productId: "lp-1"
  , price: recordPrice
  , stock
  }

oneCopyLine :: Array CartLine
oneCopyLine =
  [ { productId: "lp-1"
    , unitPrice: recordPrice
    , quantity: 1
    }
  ]

buyReq :: String -> String -> CheckoutRequest
buyReq browserId email =
  { browserId
  , customerEmail: email
  , language: Ka
  , fulfilment: Pickup
  , lines: oneCopyLine
  }

paidReport :: { amount :: Money, currency :: String }
paidReport = { amount: recordPrice, currency: gelCurrency }

-- | 1. The last copy is sold once, whoever asks at the same time.
lastCopySoldOnce :: EveryOrder
lastCopySoldOnce = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  always "stock conserved" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let services = servicesOf world
  answers <- parTraverse
    (\b -> checkoutWithRetries services 1 (buyReq b (b <> "@example.com")))
    [ "browser-a", "browser-b", "browser-c" ]
  ords <- liftEffect (rows world.orders)
  c <- liftEffect (inventoryCount world "lp-1")
  let
    redirects = Array.filter
      ( case _ of
          Right (RedirectToBank _) -> true
          _ -> false
      )
      answers
    outOfStock = Array.filter (_ == Left CheckoutOutOfStock) answers
  pure
    ( Array.length redirects == 1
        && Array.length outOfStock == 2
        && Array.length ords == 1
        && c == { stock: 0, reserved: 1, sold: 0 }
    )

-- | 2. Last copy under lost database answers, retries, and server crash anywhere.
-- |    No copy is lost or sold twice, and anyone given a payment link has a saved order.
lastCopyLostAnswersAndRetries :: EveryOrder
lastCopyLostAnswersAndRetries = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  always "stock conserved under crashes and lost answers" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  told <- liftEffect (Ref.new [])
  shop <- newProcess "shop"
  let
    runBuyer services tries browserId =
      attempt (checkoutWithRetries services tries (buyReq browserId (browserId <> "@example.com"))) >>= case _ of
        Right (Right (RedirectToBank { order })) ->
          liftEffect (Ref.modify_ (_ <> [ order.id ]) told)
        _ -> pure unit
  other <- forkAff (runBuyer (servicesOf world) 1 "browser-b")
  start shop "checkout-a" (runBuyer (servicesWithLostDbAnswers world) 2 "browser-a")
  crash shop
  joinFiber other
  untilQuiet
  liftEffect do
    c <- inventoryCount world "lp-1"
    ords <- rows world.orders
    toldIds <- Ref.read told
    let
      allToldExist = Array.all
        ( \oid -> Array.any
            (\o -> o.id == oid && o.bankOrderId /= Nothing && o.paymentUrl /= Nothing)
            ords
        )
        toldIds
    pure
      ( c.stock >= 0
          && c.stock + c.reserved + c.sold == 1
          && Array.length ords <= 1
          && allToldExist
      )

-- | 3. Lost DB answer retry when the order leaves `Unpaid` before the retry arrives:
-- |    hits `Unique "orders.id"` (not `orders.unpaid_browser_id`) and recovers cleanly.
lostAnswerRetryAfterStateChange :: EveryOrder
lostAnswerRetryAfterStateChange = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  always "stock conserved across state-change retry" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let
    lossyServices = servicesWithLostDbAnswers world
    cleanServices = servicesOf world
  buyer <- forkAff (attempt (checkoutWithRetries lossyServices 2 (buyReq "browser-a" "a@example.com")))
  -- | Concurrently reject any awaiting order if it has already been inserted, so a retry
  -- | after a lost answer can encounter `Unique "orders.id"` after `unpaid_browser_id` cleared.
  rejecter <- forkAff do
    ords <- cleanServices.db.listAwaitingBankOrder
    case Array.head ords of
      Just o -> void (cleanServices.db.rejectAwaitingBankOrder o.id)
      Nothing -> pure unit
  _ <- joinFiber buyer
  _ <- joinFiber rejecter
  untilQuiet
  liftEffect do
    c <- inventoryCount world "lp-1"
    ords <- rows world.orders
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1 && Array.length ords <= 1)

-- | 4. Crash between step 1 and step 2: "continue paying" runs step 2 on demand (or
-- |    returns the saved link) while racing with the 1-minute recovery job.
continuePayingResumesSavedOrRunsStep2 :: EveryOrder
continuePayingResumesSavedOrRunsStep2 = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  always "stock conserved during step-2 recovery" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let services = servicesOf world
  -- | Step 1 commits, then crash before step 2: leave order in `AwaitingBankOrder`.
  let
    req = buyReq "browser-a" "a@example.com"
  _ <- services.db.reserveOrder
    { id: "ord-stuck"
    , orderNumber: "MRV-1"
    , accessToken: "tok-1"
    , browserId: req.browserId
    , customerEmail: req.customerEmail
    , language: req.language
    , fulfilment: req.fulfilment
    , lines: req.lines
    , total: recordPrice
    , bankIdempotencyKey: "ikey-stuck"
    , createdAt: Time.Timestamp 1700000000000.0
    }
  advanceClock world Time.bankCreationGrace
  -- | Customer returns with same browserId while 1-minute job concurrently recovers step 2.
  resumer <- forkAff (checkoutWithRetries services 1 req)
  cron <- forkAff (recoverAwaitingBankOrders services)
  resumeResult <- joinFiber resumer
  _ <- joinFiber cron
  -- | Returning a second time after `paymentUrl` is saved returns the saved link directly
  -- | without creating another bank order.
  secondResume <- checkoutWithRetries services 1 req
  liftEffect do
    ords <- rows world.orders
    bankSt <- Ref.read world.bank
    c <- inventoryCount world "lp-1"
    let
      linkValid = case resumeResult, secondResume of
        Right (RedirectToBank r1), Right (RedirectToBank r2) ->
          r1.resumed
            && r2.resumed
            && r1.order.id == "ord-stuck"
            && r2.order.id == "ord-stuck"
            && r1.paymentUrl == r2.paymentUrl
            && r1.order.paymentUrl == Just r1.paymentUrl
            && r1.order.bankOrderId /= Nothing
        _, _ -> false
    pure
      ( linkValid
          && Array.length ords == 1
          && Map.size bankSt.ordersById == 1
          && c == { stock: 0, reserved: 1, sold: 0 }
      )

-- | 5. Definitive creation refusal releases stock immediately; transient/in-flight errors
-- |    (e.g. 500, 409) never release stock.
definitiveRefusalReleasesStockTransientNeverDoes :: EveryOrder
definitiveRefusalReleasesStockTransientNeverDoes = everyOrder do
  world <- newWorld ((defaultWorldConfig [ recordProduct 1 ]) { bankCreateBehaviour = BankCreateRefuse 400 })
  let services = servicesOf world
  r1 <- checkoutWithRetries services 1 (buyReq "browser-1" "a@example.com")
  c1 <- liftEffect (inventoryCount world "lp-1")
  setBankBehaviour world { create: BankCreateRefuse 409, refund: BankRefundCompleteSync }
  r2 <- checkoutWithRetries services 1 (buyReq "browser-2" "b@example.com")
  c2 <- liftEffect (inventoryCount world "lp-1")
  ords <- liftEffect (rows world.orders)
  let
    okRefused = case r1 of
      Left (CheckoutBankRefused _) -> true
      _ -> false
    okTransient = case r2 of
      Left (CheckoutBankUnavailable _) -> true
      _ -> false
    hasAwaiting = Array.any (\o -> o.state == Unpaid AwaitingBankOrder) ords
  pure
    ( okRefused
        && c1 == { stock: 1, reserved: 0, sold: 0 }
        && okTransient
        && c2 == { stock: 0, reserved: 1, sold: 0 }
        && hasAwaiting
    )

-- | 6. Who pays gets the record (or a refund) and pays once, even if the server crashes
-- |    mid-checkout or mid-reconciliation and the 1-minute job recovers it.
whoPaysGetsRecordOrRefund :: EveryOrder
whoPaysGetsRecordOrRefund = everyOrder do
  world <- newWorld
    ( (defaultWorldConfig [ recordProduct 1 ])
        { bankCreateBehaviour = BankCreateOk (ReceiptPaid paidReport) }
    )
  always "stock conserved when paying with crashes" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let services = servicesOf world
  server <- newProcess "server"
  start server "checkout" (void (attempt (checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com"))))
  crash server
  -- | Advance past step-2 grace and let the 1-minute job recover everything.
  advanceClock world Time.bankCreationGrace
  _ <- runCronTick services
  advanceClock world Time.outboxClaimLease
  _ <- runCronTick services
  untilQuiet
  liftEffect do
    ords <- rows world.orders
    bankSt <- Ref.read world.bank
    mailSt <- Ref.read world.mail
    c <- inventoryCount world "lp-1"
    let
      chargedCount = Array.length bankSt.charges
      -- | Either the crash happened before step 1 (0 charges, 0 orders, stock = 1),
      -- | OR the customer paid once and now holds a `Paid` order with confirmation email sent.
      consistent =
        if chargedCount == 0 then
          Array.null ords && c == { stock: 1, reserved: 0, sold: 0 }
        else
          chargedCount == 1
            && Array.any (\o -> o.state == Paid) ords
            && c == { stock: 0, reserved: 0, sold: 1 }
            && Array.any (\e -> e.kind == OrderConfirmedEmail) mailSt.sentOrderEmails
    pure consistent

-- | 7. Late payment arriving after rejection while another buyer races for the last copy:
-- |    late payer pays once and either retakes the record or gets a refund without adding stock.
latePaymentGetsRecordOrRefund :: EveryOrder
latePaymentGetsRecordOrRefund = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  always "stock conserved on late payment race" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let services = servicesOf world
  -- | Buyer A checks out, gets a bank order, then bank rejects it (returning stock to 1).
  resA <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case resA of
    Right (RedirectToBank { order: orderA }) -> case orderA.bankOrderId of
      Just bankIdA -> do
        setBankOrderStatus world bankIdA ReceiptRejected
        _ <- reconcileOrder services orderA.id
        -- | Now late payment arrives for A while Buyer B concurrently checks out the same copy!
        setBankOrderStatus world bankIdA (ReceiptPaid paidReport)
        fLate <- forkAff (reconcileOrder services orderA.id)
        fBuyerB <- forkAff (checkoutWithRetries services 1 (buyReq "browser-b" "b@example.com"))
        _ <- joinFiber fLate
        _ <- joinFiber fBuyerB
        -- | Finish any auto-refund triggered for A (tick 1 submits request, tick 2 polls completion).
        _ <- advanceRefunds services
        _ <- advanceRefunds services
        _ <- flushOutbox services
        liftEffect do
          ords <- rows world.orders
          c <- inventoryCount world "lp-1"
          bankSt <- Ref.read world.bank
          let
            finalA = Array.find (\o -> o.id == orderA.id) ords
            paidCount = Array.length (Array.filter (\o -> o.state == Paid) ords)
            validOutcome = case finalA of
              Just a -> case a.state of
                Paid ->
                  -- | A retook the record: B could not reserve it.
                  paidCount == 1 && c == { stock: 0, reserved: 0, sold: 1 } && Array.null bankSt.refundsPaid
                OrderRefund { reason: LatePaymentOutOfStock, state: RefundDone } ->
                  -- | B took the record: A was refunded once and added NO stock.
                  c == { stock: 0, reserved: 1, sold: 0 } && bankSt.refundsPaid == [ bankIdA ]
                _ -> false
              Nothing -> false
          pure (validOutcome && bankSt.charges == [ bankIdA ])
      Nothing -> pure false
    _ -> pure false

-- | 8. Callbacks before bankOrderId is saved are no-ops; duplicate payment callbacks change nothing.
callbacksTwiceAndBeforeBankId :: EveryOrder
callbacksTwiceAndBeforeBankId = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  always "stock conserved across callbacks" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let services = servicesOf world
  -- | Insert step-1 order (no `bankOrderId` saved yet).
  _ <- services.db.reserveOrder
    { id: "ord-cb"
    , orderNumber: "MRV-1"
    , accessToken: "tok-1"
    , browserId: "browser-a"
    , customerEmail: "a@example.com"
    , language: En
    , fulfilment: Pickup
    , lines: oneCopyLine
    , total: recordPrice
    , bankIdempotencyKey: "ikey-cb"
    , createdAt: Time.Timestamp 1700000000000.0
    }
  -- | Early callback before step 2 saves `bankOrderId`: must be ignored!
  earlyById <- reconcileOrder services "ord-cb"
  earlyByBank <- reconcileByBankOrderId services "bog-1"
  afterEarly <- services.db.findOrderById "ord-cb"
  -- | Now run step 2 via checkout resumption, mark paid at bank, and fire 2 callbacks concurrently.
  _ <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  setBankOrderStatus world "bog-1" (ReceiptPaid paidReport)
  parTraverse_ (\_ -> void (reconcileByBankOrderId services "bog-1")) [ 1, 2 ]
  liftEffect do
    ords <- rows world.orders
    outs <- rows world.outbox
    c <- inventoryCount world "lp-1"
    pure
      ( earlyById == ReconcileIgnored
          && earlyByBank == ReconcileIgnored
          && map _.state afterEarly == Just (Unpaid AwaitingBankOrder)
          && Array.any (\o -> o.id == "ord-cb" && o.state == Paid) ords
          && Array.length outs == 1
          && c == { stock: 0, reserved: 0, sold: 1 }
      )

-- | 9. Duplicate rejection callbacks return stock exactly once.
duplicateRejectionCallbacks :: EveryOrder
duplicateRejectionCallbacks = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  always "stock never exceeds initial on duplicate rejections" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let services = servicesOf world
  res <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> case order.bankOrderId of
      Just bankId -> do
        setBankOrderStatus world bankId ReceiptRejected
        parTraverse_ (\_ -> void (reconcileByBankOrderId services bankId)) [ 1, 2 ]
        liftEffect do
          c <- inventoryCount world "lp-1"
          ords <- rows world.orders
          pure
            ( c == { stock: 1, reserved: 0, sold: 0 }
                && Array.any (\o -> o.id == order.id && o.state == Rejected) ords
            )
      Nothing -> pure false
    _ -> pure false

-- | 10. Amount or currency mismatch never marks an order paid and latches alert once.
amountMismatchLatchesAlertOnce :: EveryOrder
amountMismatchLatchesAlertOnce = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 2 ])
  let services = servicesOf world
  resAmount <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  resCurrency <- checkoutWithRetries services 1 (buyReq "browser-b" "b@example.com")
  case resAmount, resCurrency of
    Right (RedirectToBank { order: o1 }), Right (RedirectToBank { order: o2 }) ->
      case o1.bankOrderId, o2.bankOrderId of
        Just b1, Just b2 -> do
          setBankOrderStatus world b1 (ReceiptPaid { amount: Money 4400, currency: gelCurrency })
          setBankOrderStatus world b2 (ReceiptPaid { amount: recordPrice, currency: "USD" })
          parTraverse_ (\_ -> void (reconcileByBankOrderId services b1)) [ 1, 2 ]
          parTraverse_ (\_ -> void (reconcileByBankOrderId services b2)) [ 1, 2 ]
          _ <- flushAlerts services
          _ <- flushAlerts services
          pollsBeforeCron <- liftEffect (_.statusPolls <$> Ref.read world.bank)
          -- | Subsequent callbacks and 1-hour cron ticks must NOT re-poll BOG or latch BankWaitTooLongAlert.
          lateCb <- reconcileByBankOrderId services b1
          advanceClock world Time.bankWaitAlertThreshold
          reconciledByCron <- reconcilePendingOrders services
          _ <- flushAlerts services
          liftEffect do
            ords <- rows world.orders
            als <- rows world.alerts
            mailSt <- Ref.read world.mail
            bankSt <- Ref.read world.bank
            let
              o1Ok = Array.any
                (\o -> o.id == o1.id && o.state == o1.state && o.alerts.amountMismatch && not o.alerts.bankWaitTooLong)
                ords
              o2Ok = Array.any
                (\o -> o.id == o2.id && o.state == o2.state && o.alerts.amountMismatch && not o.alerts.bankWaitTooLong)
                ords
            pure
              ( o1Ok
                  && o2Ok
                  &&
                    ( case lateCb of
                        ReconcileUnchanged _ -> true
                        _ -> false
                    )
                  && reconciledByCron == 0
                  && bankSt.statusPolls == pollsBeforeCron
                  && Array.length als == 2
                  && Array.length mailSt.sentShopAlerts == 2
              )
        _, _ -> pure false
    _, _ -> pure false

-- | 11. Refund is paid once under concurrent cron ticks + crash, and restocks iff admin said so.
refundPaidOnceAndRestockRule :: EveryOrder
refundPaidOnceAndRestockRule = everyOrder do
  world <- newWorld
    ( (defaultWorldConfig [ recordProduct 1 ])
        { bankCreateBehaviour = BankCreateOk (ReceiptPaid paidReport)
        , bankRefundBehaviour = BankRefundCompleteSync
        }
    )
  always "stock conserved during admin restock cancel & refund" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let services = servicesOf world
  res <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> do
      _ <- reconcileOrder services order.id
      -- | Two admins concurrently cancel with restock: stock must return ONCE.
      cancelResults <- parTraverse (\_ -> adminCancel services { orderId: order.id, restock: true }) [ 1, 2 ]
      -- | Concurrent refund workers with a crash on worker 1, followed by ticks to complete.
      worker <- newProcess "refund-worker"
      start worker "advance-1" (void (attempt (advanceRefunds services)))
      crash worker
      _ <- advanceRefunds services
      _ <- advanceRefunds services
      _ <- flushOutbox services
      untilQuiet
      liftEffect do
        ords <- rows world.orders
        bankSt <- Ref.read world.bank
        c <- inventoryCount world "lp-1"
        mailSt <- Ref.read world.mail
        let
          okCancels = Array.length
            ( Array.filter
                ( \r -> case r of
                    Right _ -> true
                    Left _ -> false
                )
                cancelResults
            )
          finalRefundDone = Array.any
            (\o -> o.id == order.id && o.state == OrderRefund { reason: AdminCancelled { restock: true }, state: RefundDone })
            ords
        pure
          ( okCancels == 1
              && finalRefundDone
              && Array.length bankSt.refundsPaid == 1
              && c == { stock: 1, reserved: 0, sold: 0 }
              && Array.any (\e -> e.kind == OrderRefundedEmail) mailSt.sentOrderEmails
          )
    _ -> pure false

-- | 12. Admin cancel with `restock: false` never adds stock; synchronous refund refusal
-- |     from `RefundWanted` moves directly to `RefundRefused` and latches alert once.
adminCancelNoRestockAndRefusal :: EveryOrder
adminCancelNoRestockAndRefusal = everyOrder do
  world <- newWorld
    ( (defaultWorldConfig [ recordProduct 1 ])
        { bankCreateBehaviour = BankCreateOk (ReceiptPaid paidReport)
        , bankRefundBehaviour = BankRefundRefuseSync
        }
    )
  let services = servicesOf world
  res <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> do
      _ <- reconcileOrder services order.id
      _ <- adminCancel services { orderId: order.id, restock: false }
      parTraverse_ (\_ -> void (advanceRefunds services)) [ 1, 2 ]
      _ <- flushAlerts services
      liftEffect do
        ords <- rows world.orders
        als <- rows world.alerts
        c <- inventoryCount world "lp-1"
        bankSt <- Ref.read world.bank
        let
          isRefused = Array.any
            ( \o ->
                o.id == order.id
                  && o.state == OrderRefund { reason: AdminCancelled { restock: false }, state: RefundRefused }
                  && o.alerts.refundRefused
            )
            ords
        pure
          ( isRefused
              && c == { stock: 0, reserved: 0, sold: 1 }
              && Array.null bankSt.refundsPaid
              && Array.length als == 1
          )
    _ -> pure false

-- | 13. Late-payment auto-refund after a crash between `bank.requestRefund` and DB update:
-- |     recovers `Refunded` directly from `RefundWanted`, pays once, and NEVER adds stock.
latePaymentRefundPostCrashNeverAddsStock :: EveryOrder
latePaymentRefundPostCrashNeverAddsStock = everyOrder do
  world <- newWorld
    ( (defaultWorldConfig [ recordProduct 1 ])
        { bankRefundBehaviour = BankRefundCompleteSync }
    )
  always "stock conserved during late-payment refund crash" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let services = servicesOf world
  resA <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case resA of
    Right (RedirectToBank { order: orderA }) -> case orderA.bankOrderId of
      Just bankIdA -> do
        setBankOrderStatus world bankIdA ReceiptRejected
        _ <- reconcileOrder services orderA.id
        -- | Buyer B takes the last copy.
        _ <- checkoutWithRetries services 1 (buyReq "browser-b" "b@example.com")
        -- | Late payment arrives for A while stock == 0 -> enters `LatePaymentOutOfStock` `RefundWanted`.
        setBankOrderStatus world bankIdA (ReceiptPaid paidReport)
        _ <- reconcileOrder services orderA.id
        -- | Worker 1 may crash right after `bank.requestRefund` before saving `RefundRequested`!
        worker <- newProcess "late-refund-worker"
        start worker "refund" (void (attempt (advanceRefunds services)))
        crash worker
        -- | Worker 2 recovers (either seeing `ReceiptRefunded` directly while DB is still
        -- | `RefundWanted`, or submitting on tick 1 and confirming on tick 2).
        _ <- advanceRefunds services
        _ <- advanceRefunds services
        untilQuiet
        liftEffect do
          ords <- rows world.orders
          bankSt <- Ref.read world.bank
          c <- inventoryCount world "lp-1"
          let
            aDone = Array.any
              (\o -> o.id == orderA.id && o.state == OrderRefund { reason: LatePaymentOutOfStock, state: RefundDone })
              ords
          pure
            ( aDone
                && bankSt.refundsPaid == [ bankIdA ]
                && c == { stock: 0, reserved: 1, sold: 0 }
            )
      Nothing -> pure false
    _ -> pure false

-- | 14. Every paid order gets its confirmation email even if the server crashes during outbox flush.
paidOrderGetsEmailDespiteCrash :: EveryOrder
paidOrderGetsEmailDespiteCrash = everyOrder do
  world <- newWorld
    ( (defaultWorldConfig [ recordProduct 1 ])
        { bankCreateBehaviour = BankCreateOk (ReceiptPaid paidReport) }
    )
  let services = servicesOf world
  res <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> do
      server <- newProcess "callback-server"
      start server "reconcile" (void (attempt (reconcileOrder services order.id)))
      crash server
      -- | Ensure reconciliation happened even if server crashed before DB write, then let
      -- | outbox claim lease expire and flush via cron.
      _ <- reconcileOrder services order.id
      advanceClock world Time.outboxClaimLease
      _ <- flushOutbox services
      untilQuiet
      liftEffect do
        outs <- rows world.outbox
        mailSt <- Ref.read world.mail
        pure
          ( Array.any (\e -> e.orderId == order.id && e.entry.state == OutboxSent) outs
              && Array.any (\e -> e.orderId == order.id && e.kind == OrderConfirmedEmail) mailSt.sentOrderEmails
          )
    _ -> pure false

-- | 15. When email delivery keeps failing, outbox stops at `outboxMaxAttempts` and latches
-- |     `EmailFailedAlert` exactly once.
failingEmailAlertsShopOnce :: EveryOrder
failingEmailAlertsShopOnce = everyOrder do
  world <- newWorld
    ( (defaultWorldConfig [ recordProduct 1 ])
        { bankCreateBehaviour = BankCreateOk (ReceiptPaid paidReport)
        , failOrderEmails = true
        }
    )
  let services = servicesOf world
  res <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> do
      -- | `reconcileOrder` enqueues email and attempts delivery #1 (fails -> attempts = 1).
      _ <- reconcileOrder services order.id
      -- | Run 4 more ticks (reaching `outboxMaxAttempts == 5`), plus 1 extra tick that must no-op.
      _ <- flushOutbox services
      _ <- flushOutbox services
      _ <- flushOutbox services
      parTraverse_ (\_ -> void (flushOutbox services)) [ 1, 2 ]
      _ <- flushOutbox services
      _ <- flushAlerts services
      _ <- flushAlerts services
      liftEffect do
        outs <- rows world.outbox
        ords <- rows world.orders
        als <- rows world.alerts
        mailSt <- Ref.read world.mail
        pure
          ( Array.any (\e -> e.orderId == order.id && e.entry.state == OutboxFailed && e.entry.attempts == outboxMaxAttempts) outs
              && Array.any (\o -> o.id == order.id && o.alerts.emailFailed) ords
              && Array.length als == 1
              && Array.length mailSt.sentShopAlerts == 1
              && Array.null mailSt.sentOrderEmails
          )
    _ -> pure false

-- | 16. Order waiting unpaid for 1 hour latches `BankWaitTooLongAlert` once across concurrent ticks.
bankWaitAlertLatchesOnceAfterOneHour :: EveryOrder
bankWaitAlertLatchesOnceAfterOneHour = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  let services = servicesOf world
  res <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> do
      advanceClock world Time.bankWaitAlertThreshold
      parTraverse_ (\_ -> void (reconcilePendingOrders services)) [ 1, 2 ]
      _ <- flushAlerts services
      _ <- flushAlerts services
      liftEffect do
        ords <- rows world.orders
        als <- rows world.alerts
        mailSt <- Ref.read world.mail
        pure
          ( Array.any (\o -> o.id == order.id && o.alerts.bankWaitTooLong) ords
              && Array.length als == 1
              && Array.length mailSt.sentShopAlerts == 1
          )
    _ -> pure false

-- | 17. "Sold in the shop" warns when `stock == 0` is caused by an active unpaid online
-- |     reservation, and succeeds once stock is free.
adminSoldInShopWarnsOnUnpaidReservation :: EveryOrder
adminSoldInShopWarnsOnUnpaidReservation = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  let services = servicesOf world
  res <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> case order.bankOrderId of
      Just bankId -> do
        warnRes <- adminSoldInShop services { productId: "lp-1", quantity: 1 }
        setBankOrderStatus world bankId ReceiptRejected
        _ <- reconcileOrder services order.id
        soldRes <- adminSoldInShop services { productId: "lp-1", quantity: 1 }
        emptyRes <- adminSoldInShop services { productId: "lp-1", quantity: 1 }
        pure
          ( warnRes == Right (SoldInShopWarnOnlineReservation { productId: "lp-1", availableStock: 0, reservedOnline: 1 })
              && soldRes == Right (SoldInShopRecorded { productId: "lp-1", remainingStock: 0, activeOnlineReservations: 0 })
              && emptyRes == Left (AdminInsufficientStock { productId: "lp-1", requested: 1, available: 0 })
          )
      Nothing -> pure false
    _ -> pure false

-- | 18. Login codes: DB rate-limited by email, sent directly (NEVER via outbox), hashed,
-- |     single-use under concurrent verification, 10-min expiry, max 5 attempts.
loginCodeRateLimitAndSingleUse :: EveryOrder
loginCodeRateLimitAndSingleUse = everyOrder do
  world <- newWorld (defaultWorldConfig [])
  let services = servicesOf world
  -- | 4 concurrent requests for the same email: at most 3 (`loginCodeRateLimitMax`) succeed.
  reqResults <- parTraverse
    (\_ -> requestLoginCode services { email: "User@Example.com", language: Ka })
    [ 1, 2, 3, 4 ]
  outs <- liftEffect (rows world.outbox)
  mailSt <- liftEffect (Ref.read world.mail)
  codes <- liftEffect (rows world.loginCodes)
  -- | Verify that the latest stored code can be consumed AT MOST ONCE concurrently.
  let
    latestSent = do
      latestRow <- Array.last (Array.filter (\c -> c.email == "user@example.com") codes)
      Array.find (\m -> services.ids.hashLoginCode m.code == latestRow.codeHash) mailSt.sentLoginCodes
  case latestSent of
    Nothing -> pure false
    Just lastSent -> do
      verifyResults <- parTraverse
        (\_ -> verifyLoginCode services { email: "user@example.com", code: lastSent.code })
        [ 1, 2 ]
      -- | Test expiry & attempt limit on a fresh email.
      _ <- requestLoginCode services { email: "other@example.com", language: En }
      -- | 5 wrong attempts exhaust the code.
      wrong1 <- verifyLoginCode services { email: "other@example.com", code: "WRONG" }
      wrong2 <- verifyLoginCode services { email: "other@example.com", code: "WRONG" }
      wrong3 <- verifyLoginCode services { email: "other@example.com", code: "WRONG" }
      wrong4 <- verifyLoginCode services { email: "other@example.com", code: "WRONG" }
      wrong5 <- verifyLoginCode services { email: "other@example.com", code: "WRONG" }
      -- | Test 10-minute expiry on a third email.
      _ <- requestLoginCode services { email: "exp@example.com", language: Ka }
      expMail <- liftEffect (Ref.read world.mail)
      let
        expCode = case Array.find (\m -> m.recipient == "exp@example.com") expMail.sentLoginCodes of
          Just m -> m.code
          Nothing -> ""
      advanceClock world Time.otpExpiry
      expiredRes <- verifyLoginCode services { email: "exp@example.com", code: expCode }
      let
        reqOk = Array.length (Array.filter (_ == Right unit) reqResults)
        reqLimited = Array.length (Array.filter (_ == Left AuthRateLimited) reqResults)
        verifyOk = Array.length (Array.filter (_ == Right "user@example.com") verifyResults)
        verifyUsed = Array.length (Array.filter (_ == Left AuthCodeAlreadyUsed) verifyResults)
        allHashed = Array.all (\c -> c.codeHash /= lastSent.code) codes
      pure
        ( reqOk == 3
            && reqLimited == 1
            && Array.null outs
            && allHashed
            && verifyOk == 1
            && verifyUsed == 1
            && wrong1 == Left AuthInvalidCode
            && wrong2 == Left AuthInvalidCode
            && wrong3 == Left AuthInvalidCode
            && wrong4 == Left AuthInvalidCode
            && wrong5 == Left AuthTooManyAttempts
            && expiredRes == Left AuthCodeExpired
        )

-- | 19. Admin pickup lifecycle: concurrent `adminMarkReady` enqueues one ready email;
-- |     `adminMarkPickedUp` requires `Ready` and succeeds once.
adminPickupLifecycle :: EveryOrder
adminPickupLifecycle = everyOrder do
  world <- newWorld
    ( (defaultWorldConfig [ recordProduct 1 ])
        { bankCreateBehaviour = BankCreateOk (ReceiptPaid paidReport) }
    )
  let services = servicesOf world
  res <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> do
      _ <- reconcileOrder services order.id
      earlyPickup <- adminMarkPickedUp services order.id
      readyResults <- parTraverse (\_ -> adminMarkReady services order.id) [ 1, 2 ]
      pickupResults <- parTraverse (\_ -> adminMarkPickedUp services order.id) [ 1, 2 ]
      liftEffect do
        ords <- rows world.orders
        outs <- rows world.outbox
        c <- inventoryCount world "lp-1"
        let
          readyOk = Array.length
            ( Array.filter
                ( \r -> case r of
                    Right _ -> true
                    Left _ -> false
                )
                readyResults
            )
          pickupOk = Array.length
            ( Array.filter
                ( \r -> case r of
                    Right _ -> true
                    Left _ -> false
                )
                pickupResults
            )
          readyEmails = Array.filter (\e -> e.orderId == order.id && e.kind == OrderReadyEmail) outs
        pure
          ( earlyPickup == Left (AdminInvalidOrderState Paid)
              && readyOk == 1
              && pickupOk == 1
              && Array.length readyEmails == 1
              && Array.any (\o -> o.id == order.id && o.state == PickedUp) ords
              && c == { stock: 0, reserved: 0, sold: 1 }
          )
    _ -> pure false

-- | 20. Checkout rejects stale prices and missing products atomically without touching stock.
checkoutRejectsPriceChangeAndMissingProduct :: EveryOrder
checkoutRejectsPriceChangeAndMissingProduct = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  let services = servicesOf world
  stalePriceRes <- checkoutWithRetries services 1
    { browserId: "browser-a"
    , customerEmail: "a@example.com"
    , language: Ka
    , fulfilment: Pickup
    , lines: [ { productId: "lp-1", unitPrice: Money 4000, quantity: 1 } ]
    }
  missingProdRes <- checkoutWithRetries services 1
    { browserId: "browser-b"
    , customerEmail: "b@example.com"
    , language: En
    , fulfilment: Pickup
    , lines: [ { productId: "lp-missing", unitPrice: recordPrice, quantity: 1 } ]
    }
  duplicateProdRes <- checkoutWithRetries services 1
    { browserId: "browser-c"
    , customerEmail: "c@example.com"
    , language: Ka
    , fulfilment: Pickup
    , lines:
        [ { productId: "lp-1", unitPrice: recordPrice, quantity: 1 }
        , { productId: "lp-1", unitPrice: recordPrice, quantity: 1 }
        ]
    }
  liftEffect do
    ords <- rows world.orders
    c <- inventoryCount world "lp-1"
    pure
      ( stalePriceRes == Left CheckoutPriceChanged
          && missingProdRes == Left CheckoutProductUnavailable
          && duplicateProdRes == Left (CheckoutDuplicateProduct "lp-1")
          && Array.null ords
          && c == { stock: 1, reserved: 0, sold: 0 }
      )

-- | 21. Unreliable webhook delivery (dropped, once, or duplicated) to a server that may
-- |     crash: with 1-minute cron fallback, every paid order becomes `Paid` once, enqueues
-- |     one confirmation email, delivers it, and conserves stock.
unreliableWebhookAndCronFallback :: EveryOrder
unreliableWebhookAndCronFallback = everyOrder do
  world <- newWorld (defaultWorldConfig [ recordProduct 1 ])
  always "stock conserved under unreliable webhook delivery" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  let services = servicesOf world
  res <- checkoutWithRetries services 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> case order.bankOrderId of
      Just bankId -> do
        setBankOrderStatus world bankId (ReceiptPaid paidReport)
        webhookServer <- newProcess "webhook-server"
        _ <- forkAff (void (attempt (requestUnreliably webhookServer "bank-callback" (void (reconcileByBankOrderId services bankId)))))
        crash webhookServer
        _ <- reconcilePendingOrders services
        advanceClock world Time.outboxClaimLease
        _ <- flushOutbox services
        untilQuiet
        liftEffect do
          ords <- rows world.orders
          outs <- rows world.outbox
          mailSt <- Ref.read world.mail
          c <- inventoryCount world "lp-1"
          pure
            ( Array.any (\o -> o.id == order.id && o.state == Paid) ords
                && Array.length outs == 1
                && Array.any (\e -> e.orderId == order.id && e.entry.state == OutboxSent) outs
                && Array.any (\e -> e.orderId == order.id && e.kind == OrderConfirmedEmail) mailSt.sentOrderEmails
                && c == { stock: 0, reserved: 0, sold: 1 }
            )
      Nothing -> pure false
    _ -> pure false

-- | 22. Lost HTTP response from BOG during step-2 `createOrder` while the server stays alive:
-- |     server sees `CheckoutBankUnavailable` (never releases stock), BOG may or may not have
-- |     created the order, and the 1-minute cron recovers with the same `Idempotency-Key` so
-- |     at most 1 bank order exists and a paid buyer always gets the record & email.
lostBankCreateAnswerRecoversViaCron :: EveryOrder
lostBankCreateAnswerRecoversViaCron = everyOrder do
  world <- newWorld
    ( (defaultWorldConfig [ recordProduct 1 ])
        { bankCreateBehaviour = BankCreateOk (ReceiptPaid paidReport) }
    )
  always "stock conserved on lost bank create answer" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  bankProc <- newProcess "bog-create"
  let lossyServices = servicesWithLossyBank world bankProc
  let cleanServices = servicesOf world
  _ <- checkoutWithRetries lossyServices 1 (buyReq "browser-a" "a@example.com")
  untilQuiet
  advanceClock world Time.bankCreationGrace
  _ <- runCronTick cleanServices
  advanceClock world Time.outboxClaimLease
  _ <- runCronTick cleanServices
  untilQuiet
  liftEffect do
    ords <- rows world.orders
    bankSt <- Ref.read world.bank
    mailSt <- Ref.read world.mail
    c <- inventoryCount world "lp-1"
    pure
      ( Array.length ords == 1
          && Map.size bankSt.ordersById == 1
          && Array.length bankSt.charges == 1
          && Array.any (\o -> o.state == Paid) ords
          && Array.any (\e -> e.kind == OrderConfirmedEmail) mailSt.sentOrderEmails
          && c == { stock: 0, reserved: 0, sold: 1 }
      )

-- | 23. Lost HTTP response from BOG during `requestRefund` while the server stays alive:
-- |     order stays in `RefundWanted`, BOG may have already completed the refund, and the
-- |     next cron tick checks status first and confirms the refund once without double-refunding.
lostBankRefundAnswerPaysRefundOnce :: EveryOrder
lostBankRefundAnswerPaysRefundOnce = everyOrder do
  world <- newWorld
    ( (defaultWorldConfig [ recordProduct 1 ])
        { bankCreateBehaviour = BankCreateOk (ReceiptPaid paidReport)
        , bankRefundBehaviour = BankRefundCompleteSync
        }
    )
  always "stock conserved on lost bank refund answer" do
    c <- inventoryCount world "lp-1"
    pure (c.stock >= 0 && c.stock + c.reserved + c.sold == 1)
  bankProc <- newProcess "bog-refund"
  let cleanServices = servicesOf world
  let lossyServices = servicesWithLossyBank world bankProc
  res <- checkoutWithRetries cleanServices 1 (buyReq "browser-a" "a@example.com")
  case res of
    Right (RedirectToBank { order }) -> do
      _ <- reconcileOrder cleanServices order.id
      _ <- adminCancel cleanServices { orderId: order.id, restock: true }
      _ <- advanceRefunds lossyServices
      untilQuiet
      _ <- advanceRefunds cleanServices
      _ <- advanceRefunds cleanServices
      _ <- flushOutbox cleanServices
      untilQuiet
      liftEffect do
        ords <- rows world.orders
        bankSt <- Ref.read world.bank
        mailSt <- Ref.read world.mail
        c <- inventoryCount world "lp-1"
        pure
          ( Array.any
              (\o -> o.id == order.id && o.state == OrderRefund { reason: AdminCancelled { restock: true }, state: RefundDone })
              ords
              && Array.length bankSt.refundsPaid == 1
              && Array.any (\e -> e.kind == OrderRefundedEmail) mailSt.sentOrderEmails
              && c == { stock: 1, reserved: 0, sold: 0 }
          )
    _ -> pure false
