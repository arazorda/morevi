-- | Order lifecycle, refunds, payment verification, email outbox, and one-time shop alert
-- | latching. All transitions are pure so they can be proved in Lean and reused in checks.
module Morevi.Order
  ( AlertKind(..)
  , AlertLatch
  , BankOrderStatus(..)
  , BankPaymentDetails
  , Order
  , OrderAction(..)
  , OrderEmailKind(..)
  , OrderState(..)
  , OutboxEntry
  , OutboxState(..)
  , PaymentMismatch(..)
  , PaymentReport
  , Refund
  , RefundReason(..)
  , RefundState(..)
  , StockEffect(..)
  , TransitionResult
  , UnpaidStage(..)
  , applyActions
  , applyOrderAction
  , canClaimOutbox
  , claimOutbox
  , gelCurrency
  , hasBeenPaid
  , isAlertLatched
  , isDefinitiveCreateRefusal
  , isInRefund
  , isRefundDone
  , isUnpaid
  , latchAlert
  , markAlertLatched
  , markOutboxSent
  , newOutboxEntry
  , noAlerts
  , outboxMaxAttempts
  , recordOutboxFailure
  , refundShouldRestock
  , shouldAlertBankWait
  , transition
  , verifyPayment
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Morevi.Cart (CartLine)
import Morevi.Fulfilment (Fulfilment)
import Morevi.Language (Language)
import Morevi.Money (Money)
import Morevi.Time (Timestamp)
import Morevi.Time as Time

-- | Currency expected from Bank of Georgia.
gelCurrency :: String
gelCurrency = "GEL"

type BankPaymentDetails =
  { bankOrderId :: String
  , paymentUrl :: String
  }

type PaymentReport =
  { amount :: Money
  , currency :: String
  }

data PaymentMismatch
  = CurrencyMismatch { expected :: String, actual :: String }
  | AmountMismatch { expected :: Money, actual :: Money }

derive instance Eq PaymentMismatch
derive instance Ord PaymentMismatch
derive instance Generic PaymentMismatch _

instance Show PaymentMismatch where
  show = case _ of
    CurrencyMismatch r ->
      "CurrencyMismatch { expected: " <> show r.expected <> ", actual: " <> show r.actual <> " }"
    AmountMismatch r ->
      "AmountMismatch { expected: " <> show r.expected <> ", actual: " <> show r.actual <> " }"

-- | Verifies that the bank's reported payment matches the order's total and currency.
verifyPayment :: Money -> PaymentReport -> Either PaymentMismatch Unit
verifyPayment expected report
  | report.currency /= gelCurrency =
      Left (CurrencyMismatch { expected: gelCurrency, actual: report.currency })
  | report.amount /= expected =
      Left (AmountMismatch { expected, actual: report.amount })
  | otherwise = Right unit

-- | Normalized bank status for an order.
data BankOrderStatus
  = BankPending
  | BankPaid PaymentReport
  | BankRejected

derive instance Eq BankOrderStatus
derive instance Ord BankOrderStatus
derive instance Generic BankOrderStatus _

instance Show BankOrderStatus where
  show = case _ of
    BankPending -> "BankPending"
    BankPaid report -> "BankPaid " <> show report
    BankRejected -> "BankRejected"

-- | Only a definitive client error when creating the bank order allows immediate stock
-- | release; 401, 403, 408, 409, 429, and 5xx are ambiguous or retryable.
isDefinitiveCreateRefusal :: Int -> Boolean
isDefinitiveCreateRefusal code =
  code >= 400
    && code < 500
    && code /= 401
    && code /= 403
    && code /= 408
    && code /= 409
    && code /= 429

-- | Unpaid orders distinguish whether step 2 has already saved the bank id and payment link.
data UnpaidStage
  = AwaitingBankOrder
  | AwaitingPayment BankPaymentDetails

derive instance Eq UnpaidStage
derive instance Ord UnpaidStage
derive instance Generic UnpaidStage _

instance Show UnpaidStage where
  show = case _ of
    AwaitingBankOrder -> "AwaitingBankOrder"
    AwaitingPayment details -> "AwaitingPayment " <> show details

-- | Distinguishes a late-payment out-of-stock auto-refund (which holds no stock and must
-- | never restock) from an admin cancellation (where the admin chooses whether to restock).
data RefundReason
  = LatePaymentOutOfStock
  | AdminCancelled { restock :: Boolean }

derive instance Eq RefundReason
derive instance Ord RefundReason
derive instance Generic RefundReason _

instance Show RefundReason where
  show = case _ of
    LatePaymentOutOfStock -> "LatePaymentOutOfStock"
    AdminCancelled r -> "AdminCancelled { restock: " <> show r.restock <> " }"

refundShouldRestock :: RefundReason -> Boolean
refundShouldRestock = case _ of
  LatePaymentOutOfStock -> false
  AdminCancelled { restock } -> restock

data RefundState
  = RefundWanted
  | RefundRequested
  | RefundDone
  | RefundRefused

derive instance Eq RefundState
derive instance Ord RefundState
derive instance Generic RefundState _

instance Show RefundState where
  show = case _ of
    RefundWanted -> "RefundWanted"
    RefundRequested -> "RefundRequested"
    RefundDone -> "RefundDone"
    RefundRefused -> "RefundRefused"

type Refund =
  { reason :: RefundReason
  , state :: RefundState
  }

data OrderState
  = Unpaid UnpaidStage
  | Paid
  | Ready
  | PickedUp
  | Rejected
  | OrderRefund Refund

derive instance Eq OrderState
derive instance Ord OrderState
derive instance Generic OrderState _

instance Show OrderState where
  show = case _ of
    Unpaid stage -> "Unpaid (" <> show stage <> ")"
    Paid -> "Paid"
    Ready -> "Ready"
    PickedUp -> "PickedUp"
    Rejected -> "Rejected"
    OrderRefund r -> "OrderRefund " <> show r

isUnpaid :: OrderState -> Boolean
isUnpaid = case _ of
  Unpaid _ -> true
  _ -> false

-- | True once an order has been paid and is in the fulfillment lifecycle.
hasBeenPaid :: OrderState -> Boolean
hasBeenPaid = case _ of
  Paid -> true
  Ready -> true
  PickedUp -> true
  _ -> false

isInRefund :: OrderState -> Boolean
isInRefund = case _ of
  OrderRefund _ -> true
  _ -> false

isRefundDone :: OrderState -> Boolean
isRefundDone = case _ of
  OrderRefund { state: RefundDone } -> true
  _ -> false

-- | Stock adjustment caused by an order transition.
data StockEffect
  = NoStockChange
  | ReturnStock
  | RetakeStock

derive instance Eq StockEffect
derive instance Ord StockEffect
derive instance Generic StockEffect _

instance Show StockEffect where
  show = case _ of
    NoStockChange -> "NoStockChange"
    ReturnStock -> "ReturnStock"
    RetakeStock -> "RetakeStock"

-- | Customer email to insert into the outbox in the same batch as the transition.
data OrderEmailKind
  = OrderConfirmedEmail
  | OrderReadyEmail
  | OrderRefundedEmail

derive instance Eq OrderEmailKind
derive instance Ord OrderEmailKind
derive instance Generic OrderEmailKind _

instance Show OrderEmailKind where
  show = case _ of
    OrderConfirmedEmail -> "OrderConfirmedEmail"
    OrderReadyEmail -> "OrderReadyEmail"
    OrderRefundedEmail -> "OrderRefundedEmail"

-- | Shop alerts that are recorded once per order so the 1-minute job does not spam.
data AlertKind
  = RefundRefusedAlert
  | EmailFailedAlert
  | AmountMismatchAlert
  | BankWaitTooLongAlert

derive instance Eq AlertKind
derive instance Ord AlertKind
derive instance Generic AlertKind _

instance Show AlertKind where
  show = case _ of
    RefundRefusedAlert -> "RefundRefusedAlert"
    EmailFailedAlert -> "EmailFailedAlert"
    AmountMismatchAlert -> "AmountMismatchAlert"
    BankWaitTooLongAlert -> "BankWaitTooLongAlert"

-- | Every domain event that can move an order forward after checkout step 1.
data OrderAction
  = SaveBankOrder BankPaymentDetails
  | BankCreateRefused Int
  | BankStatusReported BankOrderStatus
  | LatePaymentArrived { report :: PaymentReport, stockAvailable :: Boolean }
  | MarkReady
  | MarkPickedUp
  | AdminCancel { restock :: Boolean }
  | RefundRequestSent
  | RefundConfirmed
  | RefundWasRefused

derive instance Eq OrderAction
derive instance Ord OrderAction
derive instance Generic OrderAction _

instance Show OrderAction where
  show = case _ of
    SaveBankOrder d -> "SaveBankOrder " <> show d
    BankCreateRefused c -> "BankCreateRefused " <> show c
    BankStatusReported s -> "BankStatusReported (" <> show s <> ")"
    LatePaymentArrived r -> "LatePaymentArrived " <> show r
    MarkReady -> "MarkReady"
    MarkPickedUp -> "MarkPickedUp"
    AdminCancel r -> "AdminCancel { restock: " <> show r.restock <> " }"
    RefundRequestSent -> "RefundRequestSent"
    RefundConfirmed -> "RefundConfirmed"
    RefundWasRefused -> "RefundWasRefused"

type TransitionResult =
  { state :: OrderState
  , stock :: StockEffect
  , email :: Maybe OrderEmailKind
  , alert :: Maybe AlertKind
  }

unchanged :: OrderState -> TransitionResult
unchanged state =
  { state
  , stock: NoStockChange
  , email: Nothing
  , alert: Nothing
  }

-- | Pure order state transition function.
-- | Invalid, duplicate, or out-of-order events are safe no-ops.
transition :: Money -> OrderState -> OrderAction -> TransitionResult
transition expectedTotal state action = case state, action of
  Unpaid AwaitingBankOrder, SaveBankOrder details ->
    { state: Unpaid (AwaitingPayment details)
    , stock: NoStockChange
    , email: Nothing
    , alert: Nothing
    }

  Unpaid AwaitingBankOrder, BankCreateRefused statusCode ->
    if isDefinitiveCreateRefusal statusCode then
      { state: Rejected
      , stock: ReturnStock
      , email: Nothing
      , alert: Nothing
      }
    else
      unchanged state

  Unpaid (AwaitingPayment _), BankStatusReported status -> case status of
    BankPending -> unchanged state
    BankRejected ->
      { state: Rejected
      , stock: ReturnStock
      , email: Nothing
      , alert: Nothing
      }
    BankPaid report -> case verifyPayment expectedTotal report of
      Left _ ->
        { state
        , stock: NoStockChange
        , email: Nothing
        , alert: Just AmountMismatchAlert
        }
      Right _ ->
        { state: Paid
        , stock: NoStockChange
        , email: Just OrderConfirmedEmail
        , alert: Nothing
        }

  Rejected, LatePaymentArrived { report, stockAvailable } ->
    case verifyPayment expectedTotal report of
      Left _ ->
        { state
        , stock: NoStockChange
        , email: Nothing
        , alert: Just AmountMismatchAlert
        }
      Right _ ->
        if stockAvailable then
          { state: Paid
          , stock: RetakeStock
          , email: Just OrderConfirmedEmail
          , alert: Nothing
          }
        else
          { state: OrderRefund { reason: LatePaymentOutOfStock, state: RefundWanted }
          , stock: NoStockChange
          , email: Nothing
          , alert: Nothing
          }

  Paid, MarkReady ->
    { state: Ready
    , stock: NoStockChange
    , email: Just OrderReadyEmail
    , alert: Nothing
    }

  Ready, MarkPickedUp ->
    { state: PickedUp
    , stock: NoStockChange
    , email: Nothing
    , alert: Nothing
    }

  Paid, AdminCancel { restock } ->
    let
      reason = AdminCancelled { restock }
    in
      { state: OrderRefund { reason, state: RefundWanted }
      , stock: if refundShouldRestock reason then ReturnStock else NoStockChange
      , email: Nothing
      , alert: Nothing
      }

  Ready, AdminCancel { restock } ->
    let
      reason = AdminCancelled { restock }
    in
      { state: OrderRefund { reason, state: RefundWanted }
      , stock: if refundShouldRestock reason then ReturnStock else NoStockChange
      , email: Nothing
      , alert: Nothing
      }

  OrderRefund refund, RefundRequestSent -> case refund.state of
    RefundWanted ->
      { state: OrderRefund (refund { state = RefundRequested })
      , stock: NoStockChange
      , email: Nothing
      , alert: Nothing
      }
    _ -> unchanged state

  OrderRefund refund, RefundConfirmed -> case refund.state of
    RefundWanted ->
      { state: OrderRefund (refund { state = RefundDone })
      , stock: NoStockChange
      , email: Just OrderRefundedEmail
      , alert: Nothing
      }
    RefundRequested ->
      { state: OrderRefund (refund { state = RefundDone })
      , stock: NoStockChange
      , email: Just OrderRefundedEmail
      , alert: Nothing
      }
    _ -> unchanged state

  OrderRefund refund, RefundWasRefused -> case refund.state of
    RefundWanted ->
      { state: OrderRefund (refund { state = RefundRefused })
      , stock: NoStockChange
      , email: Nothing
      , alert: Just RefundRefusedAlert
      }
    RefundRequested ->
      { state: OrderRefund (refund { state = RefundRefused })
      , stock: NoStockChange
      , email: Nothing
      , alert: Just RefundRefusedAlert
      }
    _ -> unchanged state

  _, _ -> unchanged state

-- | Applies a sequence of actions to an order state.
applyActions :: Money -> OrderState -> Array OrderAction -> OrderState
applyActions expectedTotal state actions = case Array.uncons actions of
  Nothing -> state
  Just { head, tail } ->
    applyActions expectedTotal (transition expectedTotal state head).state tail

-- | One-time shop alert latch per order.
type AlertLatch =
  { refundRefused :: Boolean
  , emailFailed :: Boolean
  , amountMismatch :: Boolean
  , bankWaitTooLong :: Boolean
  }

noAlerts :: AlertLatch
noAlerts =
  { refundRefused: false
  , emailFailed: false
  , amountMismatch: false
  , bankWaitTooLong: false
  }

isAlertLatched :: AlertKind -> AlertLatch -> Boolean
isAlertLatched kind latch = case kind of
  RefundRefusedAlert -> latch.refundRefused
  EmailFailedAlert -> latch.emailFailed
  AmountMismatchAlert -> latch.amountMismatch
  BankWaitTooLongAlert -> latch.bankWaitTooLong

markAlertLatched :: AlertKind -> AlertLatch -> AlertLatch
markAlertLatched kind latch = case kind of
  RefundRefusedAlert -> latch { refundRefused = true }
  EmailFailedAlert -> latch { emailFailed = true }
  AmountMismatchAlert -> latch { amountMismatch = true }
  BankWaitTooLongAlert -> latch { bankWaitTooLong = true }

-- | Latches an alert so it is sent at most once.
-- | `shouldSend` is `true` only on the first trigger for that alert kind.
latchAlert :: AlertKind -> AlertLatch -> { latch :: AlertLatch, shouldSend :: Boolean }
latchAlert kind latch =
  if isAlertLatched kind latch then
    { latch, shouldSend: false }
  else
    { latch: markAlertLatched kind latch, shouldSend: true }

-- | Whether the 1-minute job should raise a one-time alert for an order waiting on the bank.
shouldAlertBankWait
  :: { state :: OrderState
     , createdAt :: Timestamp
     , now :: Timestamp
     , alerts :: AlertLatch
     }
  -> Boolean
shouldAlertBankWait { state, createdAt, now, alerts } =
  isUnpaid state
    && not (isAlertLatched BankWaitTooLongAlert alerts)
    && Time.isPastBankWaitAlert { createdAt, now }

-- | Full order snapshot combining pricing, fulfilment, language, lifecycle, and alerts.
type Order =
  { id :: String
  , orderNumber :: String
  , language :: Language
  , fulfilment :: Fulfilment
  , lines :: Array CartLine
  , total :: Money
  , state :: OrderState
  , alerts :: AlertLatch
  , createdAt :: Timestamp
  }

-- | Applies an action to an `Order`, latching any emitted alert so it fires at most once.
applyOrderAction
  :: Order
  -> OrderAction
  -> { order :: Order
     , stock :: StockEffect
     , email :: Maybe OrderEmailKind
     , alertToSend :: Maybe AlertKind
     }
applyOrderAction order action =
  let
    result = transition order.total order.state action
  in
    case result.alert of
      Nothing ->
        { order: order { state = result.state }
        , stock: result.stock
        , email: result.email
        , alertToSend: Nothing
        }
      Just kind ->
        let
          latched = latchAlert kind order.alerts
        in
          { order: order { state = result.state, alerts = latched.latch }
          , stock: result.stock
          , email: result.email
          , alertToSend: if latched.shouldSend then Just kind else Nothing
          }

-- | Email outbox delivery state and lease transitions.
outboxMaxAttempts :: Int
outboxMaxAttempts = 5

data OutboxState
  = OutboxPending
  | OutboxClaimed { claimedUntil :: Timestamp }
  | OutboxSent
  | OutboxFailed

derive instance Eq OutboxState
derive instance Ord OutboxState
derive instance Generic OutboxState _

instance Show OutboxState where
  show = case _ of
    OutboxPending -> "OutboxPending"
    OutboxClaimed r -> "OutboxClaimed { claimedUntil: " <> show r.claimedUntil <> " }"
    OutboxSent -> "OutboxSent"
    OutboxFailed -> "OutboxFailed"

type OutboxEntry =
  { state :: OutboxState
  , attempts :: Int
  }

newOutboxEntry :: OutboxEntry
newOutboxEntry =
  { state: OutboxPending
  , attempts: 0
  }

canClaimOutbox :: Timestamp -> OutboxEntry -> Boolean
canClaimOutbox now entry = case entry.state of
  OutboxPending -> entry.attempts < outboxMaxAttempts
  OutboxClaimed { claimedUntil } ->
    entry.attempts < outboxMaxAttempts
      && Time.isOutboxClaimExpired { claimedUntil, now }
  OutboxSent -> false
  OutboxFailed -> false

claimOutbox :: Timestamp -> OutboxEntry -> Maybe OutboxEntry
claimOutbox now entry =
  if canClaimOutbox now entry then
    Just (entry { state = OutboxClaimed { claimedUntil: Time.outboxLeaseUntil now } })
  else
    Nothing

markOutboxSent :: OutboxEntry -> OutboxEntry
markOutboxSent entry = case entry.state of
  OutboxPending -> entry { state = OutboxSent }
  OutboxClaimed _ -> entry { state = OutboxSent }
  OutboxSent -> entry
  OutboxFailed -> entry

-- | Records a failed email delivery attempt. Once `outboxMaxAttempts` failures occur, the
-- | entry moves to `OutboxFailed` and emits `EmailFailedAlert`.
recordOutboxFailure :: OutboxEntry -> { entry :: OutboxEntry, alert :: Maybe AlertKind }
recordOutboxFailure entry = case entry.state of
  OutboxSent -> { entry, alert: Nothing }
  OutboxFailed -> { entry, alert: Nothing }
  _ ->
    let
      nextAttempts = entry.attempts + 1
    in
      if nextAttempts >= outboxMaxAttempts then
        { entry: { state: OutboxFailed, attempts: nextAttempts }
        , alert: Just EmailFailedAlert
        }
      else
        { entry: { state: OutboxPending, attempts: nextAttempts }
        , alert: Nothing
        }
