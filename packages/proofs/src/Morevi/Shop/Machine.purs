-- | Exhaustive `Proof.Machine` state-machine check for the full order lifecycle, starting
-- | before the bank knows of the order (`Unpaid AwaitingBankOrder`).
-- |
-- | Verifies PLAN.md's liveness and safety guarantees:
-- | every order ends up picked up, rejected, refunded, or reported to the shop, as long as
-- | the bank answers at some point and customers come.
module Morevi.Shop.Machine
  ( BankSide(..)
  , Event(..)
  , OrderWorld
  , orderLifecycle
  ) where

import Prelude

import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Morevi.Money (Money(..))
import Morevi.Order
  ( AlertKind(..)
  , AlertLatch
  , BankOrderStatus(..)
  , BankPaymentDetails
  , OrderAction(..)
  , OrderState(..)
  , RefundReason(..)
  , RefundState(..)
  , StockEffect(..)
  , UnpaidStage(..)
  , gelCurrency
  , hasBeenPaid
  , isInRefund
  , isUnpaid
  , latchAlert
  , noAlerts
  , transition
  )
import Proof.Machine
  ( EveryState
  , always
  , canReach
  , eachStep
  , everyState
  , eventually
  , fair
  , settles
  , stopsOnlyWhen
  , values
  )

orderTotal :: Money
orderTotal = Money 4500

bankDetails :: BankPaymentDetails
bankDetails =
  { bankOrderId: "bog-1"
  , paymentUrl: "https://bank.test/pay/bog-1"
  }

data BankSide
  = BankUnknown
  | BankOpen
  | BankPaidOk
  | BankPaidMismatch
  | BankRejectedOrder
  | BankRefundPending
  | BankRefundComplete
  | BankRefundRejected

derive instance Eq BankSide
derive instance Ord BankSide
derive instance Generic BankSide _

instance Show BankSide where
  show = genericShow

type OrderWorld =
  { orderState :: OrderState
  , bank :: BankSide
  , alerts :: AlertLatch
  , stock :: Int
  , otherBuyerHoldsStock :: Boolean
  , latePaymentArrived :: Boolean
  , emailPending :: Boolean
  , emailSent :: Boolean
  }

startWorld :: OrderWorld
startWorld =
  { orderState: Unpaid AwaitingBankOrder
  , bank: BankUnknown
  , alerts: noAlerts
  , stock: 0
  , otherBuyerHoldsStock: false
  , latePaymentArrived: false
  , emailPending: false
  , emailSent: false
  }

data Event
  = Step2BankCreates
  | Step2BankRefuses
  | BankDecidesPaidOk
  | BankDecidesPaidMismatch
  | BankDecidesRejected
  | OtherBuyerTakesFreeStock
  | BankLatePayment
  | Reconcile
  | BankWaitsOneHour
  | AdminMarksReady
  | CustomerPicksUp
  | AdminCancels Boolean
  | RefundSubmitAccepted
  | RefundSubmitRefused
  | BankCompletesRefund
  | BankRefusesRefund
  | PollRefund
  | DeliverEmail
  | ExhaustEmailRetries

derive instance Eq Event
derive instance Ord Event
derive instance Generic Event _

instance Show Event where
  show = genericShow

applyAction :: OrderAction -> OrderWorld -> OrderWorld
applyAction action w =
  let
    res = transition orderTotal w.orderState action
    nextStock = case res.stock of
      NoStockChange -> w.stock
      ReturnStock -> w.stock + 1
      RetakeStock -> w.stock - 1
    nextAlerts = case res.alert of
      Nothing -> w.alerts
      Just kind -> (latchAlert kind w.alerts).latch
    nextEmailPending = case res.email of
      Just _ -> true
      Nothing -> w.emailPending
  in
    w
      { orderState = res.state
      , stock = nextStock
      , alerts = nextAlerts
      , emailPending = nextEmailPending
      }

step :: OrderWorld -> Event -> OrderWorld
step w = case _ of
  -- | Step 2: create bank order (bank didn't know of this order yet).
  Step2BankCreates
    | w.orderState == Unpaid AwaitingBankOrder && w.bank == BankUnknown ->
        (applyAction (SaveBankOrder bankDetails) w) { bank = BankOpen }

  Step2BankRefuses
    | w.orderState == Unpaid AwaitingBankOrder && w.bank == BankUnknown ->
        applyAction (BankCreateRefused 400) w

  -- | Bank settles an open payment order.
  BankDecidesPaidOk
    | w.bank == BankOpen ->
        w { bank = BankPaidOk }

  BankDecidesPaidMismatch
    | w.bank == BankOpen ->
        w { bank = BankPaidMismatch }

  BankDecidesRejected
    | w.bank == BankOpen ->
        w { bank = BankRejectedOrder }

  -- | Another customer buys the free copy after this order was rejected and returned stock.
  OtherBuyerTakesFreeStock
    | w.orderState == Rejected && w.stock == 1 && not w.otherBuyerHoldsStock ->
        w { stock = 0, otherBuyerHoldsStock = true }

  -- | Late payment arrives at the bank after rejection (at most once per order).
  BankLatePayment
    | w.orderState == Rejected && w.bank == BankRejectedOrder && not w.latePaymentArrived ->
        w { bank = BankPaidOk, latePaymentArrived = true }

  -- | Reconciliation (callback, return page, or 1-minute job).
  Reconcile -> case w.orderState, w.bank of
    Unpaid (AwaitingPayment _), BankPaidOk ->
      applyAction (BankStatusReported (BankPaid { amount: orderTotal, currency: gelCurrency })) w
    Unpaid (AwaitingPayment _), BankPaidMismatch ->
      applyAction (BankStatusReported (BankPaid { amount: Money 4400, currency: gelCurrency })) w
    Unpaid (AwaitingPayment _), BankRejectedOrder ->
      applyAction (BankStatusReported BankRejected) w
    Rejected, BankPaidOk ->
      applyAction
        ( LatePaymentArrived
            { report: { amount: orderTotal, currency: gelCurrency }
            , stockAvailable: w.stock > 0
            }
        )
        w
    _, _ -> w

  -- | 1-hour bank wait alert latch while still unpaid (and not already flagged for amount mismatch).
  BankWaitsOneHour
    | isUnpaid w.orderState && not w.alerts.bankWaitTooLong && not w.alerts.amountMismatch ->
        w { alerts = (latchAlert BankWaitTooLongAlert w.alerts).latch }

  -- | Pickup lifecycle.
  AdminMarksReady
    | w.orderState == Paid ->
        applyAction MarkReady w

  CustomerPicksUp
    | w.orderState == Ready ->
        applyAction MarkPickedUp w

  -- | Admin cancellation from Paid or Ready with explicit restock choice.
  AdminCancels restock
    | w.orderState == Paid || w.orderState == Ready ->
        applyAction (AdminCancel { restock }) w

  -- | Refund progression from RefundWanted / RefundRequested.
  RefundSubmitAccepted
    | isRefundWanted w.orderState && w.bank == BankPaidOk ->
        (applyAction RefundRequestSent w) { bank = BankRefundPending }

  RefundSubmitRefused
    | isRefundWanted w.orderState && w.bank == BankPaidOk ->
        (applyAction RefundWasRefused w) { bank = BankRefundRejected }

  BankCompletesRefund
    | w.bank == BankRefundPending ->
        w { bank = BankRefundComplete }

  BankRefusesRefund
    | w.bank == BankRefundPending ->
        w { bank = BankRefundRejected }

  PollRefund -> case w.orderState, w.bank of
    OrderRefund { state: RefundWanted }, BankRefundComplete ->
      applyAction RefundConfirmed w
    OrderRefund { state: RefundRequested }, BankRefundComplete ->
      applyAction RefundConfirmed w
    OrderRefund { state: RefundWanted }, BankRefundRejected ->
      applyAction RefundWasRefused w
    OrderRefund { state: RefundRequested }, BankRefundRejected ->
      applyAction RefundWasRefused w
    _, _ -> w

  -- | Outbox email delivery or exhaustion -> EmailFailedAlert.
  DeliverEmail
    | w.emailPending ->
        w { emailPending = false, emailSent = true }

  ExhaustEmailRetries
    | w.emailPending ->
        w
          { emailPending = false
          , alerts = (latchAlert EmailFailedAlert w.alerts).latch
          }

  _ -> w

isRefundWanted :: OrderState -> Boolean
isRefundWanted = case _ of
  OrderRefund { state: RefundWanted } -> true
  _ -> false

-- | True when the order has reached one of the four acceptable outcomes from PLAN.md:
-- | picked up, rejected (with no unprocessed late payment), refunded, or reported to the shop.
isResolved :: OrderWorld -> Boolean
isResolved w = case w.orderState of
  PickedUp ->
    not w.emailPending
  Rejected ->
    w.bank /= BankPaidOk
  OrderRefund { state: RefundDone } ->
    not w.emailPending
  OrderRefund { state: RefundRefused } ->
    w.alerts.refundRefused
  _ ->
    w.alerts.amountMismatch

isReported :: OrderWorld -> Boolean
isReported w =
  w.alerts.refundRefused
    || w.alerts.amountMismatch
    || w.alerts.bankWaitTooLong
    || w.alerts.emailFailed

-- | Accounting invariant: stock + reserved + sold + otherBuyer == 1 in every reachable state.
stockConserved :: OrderWorld -> Boolean
stockConserved w =
  let
    reserved = if isUnpaid w.orderState then 1 else 0
    sold = case w.orderState of
      Paid -> 1
      Ready -> 1
      PickedUp -> 1
      OrderRefund { reason: AdminCancelled { restock: false } } -> 1
      _ -> 0
    other = if w.otherBuyerHoldsStock then 1 else 0
  in
    w.stock >= 0 && w.stock + reserved + sold + other == 1

-- | Full order lifecycle check starting before the bank knows of the order.
orderLifecycle :: EveryState
orderLifecycle = everyState
  { start: [ startWorld ]
  , actions: values
  , step
  }
  [ always "stock + reserved + sold stays constant" stockConserved
  , always "refund refused is always reported to the shop" \w ->
      case w.orderState of
        OrderRefund { state: RefundRefused } -> w.alerts.refundRefused
        _ -> true
  , always "late-payment out-of-stock refund never adds stock" \w ->
      case w.orderState of
        OrderRefund { reason: LatePaymentOutOfStock } -> w.stock == 0
        _ -> true
  , eachStep "paid never goes back to unpaid" \before _ after ->
      not (hasBeenPaid before.orderState) || not (isUnpaid after.orderState)
  , eachStep "refund never goes back to paid" \before _ after ->
      not (isInRefund before.orderState) || not (hasBeenPaid after.orderState)
  , canReach "picked up" \w -> w.orderState == PickedUp && not w.emailPending
  , canReach "rejected" \w -> w.orderState == Rejected && w.stock == 1
  , canReach "refunded after admin cancel" \w ->
      w.orderState == OrderRefund { reason: AdminCancelled { restock: true }, state: RefundDone }
  , canReach "refunded after late payment out of stock" \w ->
      w.orderState == OrderRefund { reason: LatePaymentOutOfStock, state: RefundDone }
  , canReach "late payment recovered to paid" \w ->
      w.latePaymentArrived && w.orderState == Paid
  , canReach "reported to the shop (refund refused)" \w ->
      w.orderState == OrderRefund { reason: LatePaymentOutOfStock, state: RefundRefused } && isReported w
  , canReach "reported to the shop (amount mismatch)" \w ->
      w.alerts.amountMismatch && isUnpaid w.orderState
  , canReach "reported to the shop (bank wait too long)" \w ->
      w.alerts.bankWaitTooLong
  , canReach "reported to the shop (email failed)" \w ->
      w.alerts.emailFailed
  , stopsOnlyWhen "picked up, rejected, refunded, or reported to the shop" isResolved
  -- | Fairness assumptions from PLAN.md: the bank answers at some point, background jobs run,
  -- | and customers come to pick up ready orders.
  , fair case _ of
      Step2BankCreates -> true
      Step2BankRefuses -> true
      _ -> false
  , fair case _ of
      BankDecidesPaidOk -> true
      BankDecidesPaidMismatch -> true
      BankDecidesRejected -> true
      _ -> false
  , fair case _ of
      Reconcile -> true
      _ -> false
  , fair case _ of
      AdminMarksReady -> true
      _ -> false
  , fair case _ of
      CustomerPicksUp -> true
      _ -> false
  , fair case _ of
      RefundSubmitAccepted -> true
      RefundSubmitRefused -> true
      _ -> false
  , fair case _ of
      BankCompletesRefund -> true
      BankRefusesRefund -> true
      _ -> false
  , fair case _ of
      PollRefund -> true
      _ -> false
  , fair case _ of
      DeliverEmail -> true
      ExhaustEmailRetries -> true
      _ -> false
  , eventually "picked up, rejected, refunded, or reported to the shop" isResolved
  , settles "stays picked up, rejected, refunded, or reported to the shop" isResolved
  ]
