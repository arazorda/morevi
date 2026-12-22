module Morevi.Order.Proofs where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Morevi.Money (Money)
import Morevi.Order (AlertKind(..), AlertLatch, BankOrderStatus(..), BankPaymentDetails, OrderAction(..), OrderEmailKind(..), OrderState(..), OutboxEntry, OutboxState(..), PaymentReport, RefundReason(..), RefundState(..), StockEffect(..), UnpaidStage(..), applyActions, canClaimOutbox, gelCurrency, hasBeenPaid, isAlertLatched, isInRefund, isUnpaid, latchAlert, outboxMaxAttempts, recordOutboxFailure, refundShouldRestock, transition)
import Morevi.Time (Timestamp)
import Proof (Theorem, by, holds, qed, theorem, (===), (==>))

-- | No transition takes a paid (or ready/picked-up) order back to unpaid.
paidNeverBecomesUnpaid :: Money -> OrderState -> OrderAction -> Theorem
paidNeverBecomesUnpaid total state action =
  theorem
    (holds (hasBeenPaid state) ==> holds (not (isUnpaid (transition total state action).state)))
    case state, action of
      Paid, _ -> qed
      Ready, _ -> qed
      PickedUp, _ -> qed
      _, _ -> qed

-- | Stronger form: once an order has left `Unpaid`, no transition ever returns it to `Unpaid`.
nonUnpaidNeverBecomesUnpaid :: Money -> OrderState -> OrderAction -> Theorem
nonUnpaidNeverBecomesUnpaid total state action =
  theorem
    (holds (not (isUnpaid state)) ==> holds (not (isUnpaid (transition total state action).state)))
    case state, action of
      Unpaid _, _ -> qed
      Paid, _ -> qed
      Ready, _ -> qed
      PickedUp, _ -> qed
      Rejected, _ -> qed
      OrderRefund _, _ -> qed

-- | Multi-step: no sequence of actions of any length takes a paid order back to unpaid.
nonUnpaidNeverBecomesUnpaidMany :: Money -> OrderState -> Array OrderAction -> Theorem
nonUnpaidNeverBecomesUnpaidMany total state actions =
  theorem
    (holds (not (isUnpaid state)) ==> holds (not (isUnpaid (applyActions total state actions))))
    case Array.uncons actions of
      Nothing -> qed
      Just { head, tail } -> by
        [ nonUnpaidNeverBecomesUnpaid total state head
        , nonUnpaidNeverBecomesUnpaidMany total (transition total state head).state tail
        ]

paidNeverBecomesUnpaidMany :: Money -> OrderState -> Array OrderAction -> Theorem
paidNeverBecomesUnpaidMany total state actions =
  theorem
    (holds (hasBeenPaid state) ==> holds (not (isUnpaid (applyActions total state actions))))
    case state of
      Unpaid _ -> qed
      Paid -> by [ nonUnpaidNeverBecomesUnpaidMany total state actions ]
      Ready -> by [ nonUnpaidNeverBecomesUnpaidMany total state actions ]
      PickedUp -> by [ nonUnpaidNeverBecomesUnpaidMany total state actions ]
      Rejected -> qed
      OrderRefund _ -> qed

-- | Once an order enters a refund state, no transition ever leaves refund.
refundStaysInRefund :: Money -> OrderState -> OrderAction -> Theorem
refundStaysInRefund total state action =
  theorem
    (holds (isInRefund state) ==> holds (isInRefund (transition total state action).state))
    case state, action of
      OrderRefund r, RefundRequestSent -> case r.state of
        RefundWanted -> qed
        _ -> qed
      OrderRefund r, RefundConfirmed -> case r.state of
        RefundWanted -> qed
        RefundRequested -> qed
        _ -> qed
      OrderRefund r, RefundWasRefused -> case r.state of
        RefundWanted -> qed
        RefundRequested -> qed
        _ -> qed
      OrderRefund _, _ -> qed
      _, _ -> qed

-- | No transition takes a refunded (or refunding) order back to paid.
refundNeverBecomesPaid :: Money -> OrderState -> OrderAction -> Theorem
refundNeverBecomesPaid total state action =
  theorem
    (holds (isInRefund state) ==> holds (not (hasBeenPaid (transition total state action).state)))
    case state of
      OrderRefund _ -> by [ refundStaysInRefund total state action ]
      _ -> qed

-- | Multi-step: no sequence of actions of any length takes a refunded order back to paid.
refundStaysInRefundMany :: Money -> OrderState -> Array OrderAction -> Theorem
refundStaysInRefundMany total state actions =
  theorem
    (holds (isInRefund state) ==> holds (isInRefund (applyActions total state actions)))
    case Array.uncons actions of
      Nothing -> qed
      Just { head, tail } -> by
        [ refundStaysInRefund total state head
        , refundStaysInRefundMany total (transition total state head).state tail
        ]

inRefundNotPaid :: OrderState -> Theorem
inRefundNotPaid state =
  theorem (holds (isInRefund state) ==> holds (not (hasBeenPaid state)))
    case state of
      Unpaid _ -> qed
      Paid -> qed
      Ready -> qed
      PickedUp -> qed
      Rejected -> qed
      OrderRefund _ -> qed

refundNeverBecomesPaidMany :: Money -> OrderState -> Array OrderAction -> Theorem
refundNeverBecomesPaidMany total state actions =
  theorem
    (holds (isInRefund state) ==> holds (not (hasBeenPaid (applyActions total state actions))))
    ( by
        [ refundStaysInRefundMany total state actions
        , inRefundNotPaid (applyActions total state actions)
        ]
    )

-- | `RefundDone` and `RefundRefused` are terminal states.
refundDoneIsTerminal :: Money -> RefundReason -> OrderAction -> Theorem
refundDoneIsTerminal total reason action =
  theorem
    ( (transition total (OrderRefund { reason, state: RefundDone }) action).state
        === OrderRefund { reason, state: RefundDone }
    )
    case action of
      _ -> qed

refundRefusedIsTerminal :: Money -> RefundReason -> OrderAction -> Theorem
refundRefusedIsTerminal total reason action =
  theorem
    ( (transition total (OrderRefund { reason, state: RefundRefused }) action).state
        === OrderRefund { reason, state: RefundRefused }
    )
    case action of
      _ -> qed

-- | A refund can be refused synchronously or confirmed after a crash while still in `RefundWanted`.
refundWantedCanBeConfirmed :: Money -> RefundReason -> Theorem
refundWantedCanBeConfirmed total reason =
  theorem
    ( transition total (OrderRefund { reason, state: RefundWanted }) RefundConfirmed
        === { state: OrderRefund { reason, state: RefundDone }, stock: NoStockChange, email: Just OrderRefundedEmail, alert: Nothing }
    )
    qed

refundWantedCanBeRefused :: Money -> RefundReason -> Theorem
refundWantedCanBeRefused total reason =
  theorem
    ( transition total (OrderRefund { reason, state: RefundWanted }) RefundWasRefused
        === { state: OrderRefund { reason, state: RefundRefused }, stock: NoStockChange, email: Nothing, alert: Just RefundRefusedAlert }
    )
    qed

-- | Late-payment out-of-stock refunds never add stock.
latePaymentRefundNeverRestocks :: Theorem
latePaymentRefundNeverRestocks = theorem (refundShouldRestock LatePaymentOutOfStock === false) qed

latePaymentOutOfStockNeverReturnsStock :: Money -> OrderState -> PaymentReport -> Theorem
latePaymentOutOfStockNeverReturnsStock total state report =
  theorem
    ( (transition total state (LatePaymentArrived { report, stockAvailable: false })).stock
        === NoStockChange
    )
    case state of
      Rejected -> qed
      _ -> qed

enteringLatePaymentRefundNeverAddsStock :: Money -> OrderState -> OrderAction -> RefundState -> Theorem
enteringLatePaymentRefundNeverAddsStock total state action refundState =
  theorem
    ( (transition total state action).state === OrderRefund { reason: LatePaymentOutOfStock, state: refundState }
        ==> ((transition total state action).stock === NoStockChange)
    )
    case state, action of
      Unpaid AwaitingBankOrder, _ -> qed
      Unpaid (AwaitingPayment _), _ -> qed
      Paid, _ -> qed
      Ready, _ -> qed
      PickedUp, _ -> qed
      Rejected, _ -> qed
      OrderRefund _, _ -> qed

inLatePaymentRefundNeverAddsStock :: Money -> RefundState -> OrderAction -> Theorem
inLatePaymentRefundNeverAddsStock total refundState action =
  theorem
    ( (transition total (OrderRefund { reason: LatePaymentOutOfStock, state: refundState }) action).stock
        === NoStockChange
    )
    case action of
      _ -> qed

-- | A callback or status check before step 2 saves the bank id changes nothing.
callbackBeforeBankIdIsNoOp :: Money -> BankOrderStatus -> Theorem
callbackBeforeBankIdIsNoOp total status =
  theorem
    ( transition total (Unpaid AwaitingBankOrder) (BankStatusReported status)
        === { state: Unpaid AwaitingBankOrder, stock: NoStockChange, email: Nothing, alert: Nothing }
    )
    qed

-- | An amount or currency mismatch never marks an order paid, and alerts the shop.
mismatchNeverMarksPaid :: Money -> BankPaymentDetails -> PaymentReport -> Theorem
mismatchNeverMarksPaid total details report =
  theorem
    ( holds (report.currency /= gelCurrency || report.amount /= total)
        ==>
          ( (transition total (Unpaid (AwaitingPayment details)) (BankStatusReported (BankPaid report))).state
              === Unpaid (AwaitingPayment details)
          )
    )
    qed

mismatchRaisesAlert :: Money -> BankPaymentDetails -> PaymentReport -> Theorem
mismatchRaisesAlert total details report =
  theorem
    ( holds (report.currency /= gelCurrency || report.amount /= total)
        ==>
          ( (transition total (Unpaid (AwaitingPayment details)) (BankStatusReported (BankPaid report))).alert
              === Just AmountMismatchAlert
          )
    )
    qed

-- | Ambiguous or retryable bank creation errors never reject or release stock.
retryableCreateErrorNeverReturnsStock :: Money -> Int -> Theorem
retryableCreateErrorNeverReturnsStock total code =
  theorem
    ( holds (code == 401 || code == 403 || code == 408 || code == 409 || code == 429 || code >= 500)
        ==> ((transition total (Unpaid AwaitingBankOrder) (BankCreateRefused code)).stock === NoStockChange)
    )
    qed

-- | One-time shop alert latching: once latched, the same alert never fires a second time.
alertLatchesOnce :: AlertKind -> AlertLatch -> Theorem
alertLatchesOnce kind latch =
  theorem ((latchAlert kind (latchAlert kind latch).latch).shouldSend === false)
    case kind of
      RefundRefusedAlert -> qed
      EmailFailedAlert -> qed
      AmountMismatchAlert -> qed
      BankWaitTooLongAlert -> qed

alertLatchMonotonic :: AlertKind -> AlertKind -> AlertLatch -> Theorem
alertLatchMonotonic k1 k2 latch =
  theorem
    (holds (isAlertLatched k1 latch) ==> holds (isAlertLatched k1 (latchAlert k2 latch).latch))
    case k1, k2 of
      RefundRefusedAlert, _ -> qed
      EmailFailedAlert, _ -> qed
      AmountMismatchAlert, _ -> qed
      BankWaitTooLongAlert, _ -> qed

-- | Outbox entries that succeeded or exhausted retries can never be claimed again.
sentOutboxCannotBeClaimed :: Timestamp -> Int -> Theorem
sentOutboxCannotBeClaimed now attempts =
  theorem (canClaimOutbox now { state: OutboxSent, attempts } === false) qed

failedOutboxCannotBeClaimed :: Timestamp -> Int -> Theorem
failedOutboxCannotBeClaimed now attempts =
  theorem (canClaimOutbox now { state: OutboxFailed, attempts } === false) qed

outboxFailureReachingLimitAlerts :: OutboxEntry -> Theorem
outboxFailureReachingLimitAlerts entry =
  theorem
    ( holds (entry.attempts == outboxMaxAttempts - 1)
        ==>
          ( case entry.state of
              OutboxPending -> (recordOutboxFailure entry).alert === Just EmailFailedAlert
              OutboxClaimed _ -> (recordOutboxFailure entry).alert === Just EmailFailedAlert
              OutboxSent -> (recordOutboxFailure entry).alert === Nothing
              OutboxFailed -> (recordOutboxFailure entry).alert === Nothing
          )
    )
    case entry.state of
      OutboxPending -> qed
      OutboxClaimed _ -> qed
      OutboxSent -> qed
      OutboxFailed -> qed
