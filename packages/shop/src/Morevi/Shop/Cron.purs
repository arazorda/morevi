-- | Periodic 1-minute maintenance job: recovers stuck step-2 orders, reconciles pending
-- | payments, advances refunds, flushes due outbox emails, and delivers shop alerts.
module Morevi.Shop.Cron
  ( advanceOrderRefund
  , advanceRefunds
  , reconcilePendingOrders
  , recoverAwaitingBankOrders
  , runCronTick
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldM)
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Morevi.Order
  ( AlertKind(..)
  , OrderState(..)
  , RefundState(..)
  , shouldAlertBankWait
  )
import Morevi.Shop.Checkout (ensureBankOrder)
import Morevi.Shop.Outbox (flushAlerts, flushOutbox)
import Morevi.Shop.Reconcile (reconcileOrderCore)
import Morevi.Shop.Types
  ( BankReceiptStatus(..)
  , BankRefundFailure(..)
  , CronSummary
  , OrderRecord
  , Services
  , refundIdempotencyKey
  )
import Morevi.Time as Time

-- | Runs all four periodic maintenance stages plus shop alert delivery.
runCronTick :: Services -> Aff CronSummary
runCronTick services = do
  bankOrdersRecovered <- recoverAwaitingBankOrders services
  ordersReconciled <- reconcilePendingOrders services
  refundsAdvanced <- advanceRefunds services
  outbox <- flushOutbox services
  alertsSent <- flushAlerts services
  pure
    { bankOrdersRecovered
    , ordersReconciled
    , refundsAdvanced
    , outbox
    , alertsSent
    }

-- | Step 1 of the 1-minute job: replays step 2 with the same `Idempotency-Key` for
-- | `AwaitingBankOrder` orders older than `bankCreationGrace` (1 minute), and latches
-- | `BankWaitTooLongAlert` once if an order remains unpaid past 1 hour.
recoverAwaitingBankOrders :: Services -> Aff Int
recoverAwaitingBankOrders services = do
  now <- services.clock.now
  orders <- services.db.listAwaitingBankOrder
  let due = Array.filter (\o -> Time.isPastStep2Grace { createdAt: o.createdAt, now }) orders
  foldM recoverOne 0 due
  where
  recoverOne :: Int -> OrderRecord -> Aff Int
  recoverOne count order = do
    outcome <- ensureBankOrder services order false
    now <- services.clock.now
    latest <- services.db.findOrderById order.id
    case latest of
      Just current ->
        when
          ( shouldAlertBankWait
              { state: current.state
              , createdAt: current.createdAt
              , now
              , alerts: current.alerts
              }
          )
          (void (services.db.latchOrderAlert { orderId: current.id, kind: BankWaitTooLongAlert, now }))
      Nothing -> pure unit
    case outcome of
      Right _ -> pure (count + 1)
      Left _ -> pure count

-- | Step 2 of the 1-minute job: reconciles every `AwaitingPayment` order (skipping orders
-- | already flagged for amount mismatch) and latches `BankWaitTooLongAlert` once if still
-- | unpaid after 1 hour without an amount mismatch alert.
reconcilePendingOrders :: Services -> Aff Int
reconcilePendingOrders services = do
  orders <- services.db.listAwaitingPayment
  let active = Array.filter (not <<< _.alerts.amountMismatch) orders
  foldM reconcileOne 0 active
  where
  reconcileOne :: Int -> OrderRecord -> Aff Int
  reconcileOne count order = do
    { order: current } <- reconcileOrderCore services order
    now <- services.clock.now
    when
      ( not current.alerts.amountMismatch
          && shouldAlertBankWait
            { state: current.state
            , createdAt: current.createdAt
            , now
            , alerts: current.alerts
            }
      )
      (void (services.db.latchOrderAlert { orderId: current.id, kind: BankWaitTooLongAlert, now }))
    pure (count + 1)

-- | Step 3 of the 1-minute job: advances all `RefundWanted` and `RefundRequested` orders.
advanceRefunds :: Services -> Aff Int
advanceRefunds services = do
  orders <- services.db.listPendingRefunds
  foldM
    ( \count order -> do
        advanced <- advanceOrderRefund services order
        pure (count + if advanced then 1 else 0)
    )
    0
    orders

-- | Advances a single order in `RefundWanted` or `RefundRequested` using a deterministic
-- | refund `Idempotency-Key`. Checks bank status before requesting a refund so post-crash
-- | `Refunded` confirmations or `RefundRequested` states are recovered cleanly from `RefundWanted`.
advanceOrderRefund :: Services -> OrderRecord -> Aff Boolean
advanceOrderRefund services order = case order.state, order.bankOrderId of
  OrderRefund { state: RefundWanted }, Just bankOrderId ->
    services.bank.getOrderStatus bankOrderId >>= case _ of
      Right ReceiptRefunded ->
        confirmRefund order.id

      Right ReceiptRefundRefused ->
        refuseRefund order.id

      Right ReceiptRefundRequested -> do
        _ <- services.db.markRefundRequested order.id
        pure true

      Right _ ->
        services.bank.requestRefund
          { bankOrderId
          , idempotencyKey: refundIdempotencyKey order.id
          }
          >>= case _ of
            Right _ -> do
              _ <- services.db.markRefundRequested order.id
              pure true
            Left (BankRefundRefused _) ->
              refuseRefund order.id
            Left (BankRefundTransientError _) ->
              pure false

      Left _ ->
        pure false

  OrderRefund { state: RefundRequested }, Just bankOrderId ->
    services.bank.getOrderStatus bankOrderId >>= case _ of
      Right ReceiptRefunded ->
        confirmRefund order.id

      Right ReceiptRefundRefused ->
        refuseRefund order.id

      _ ->
        pure false

  _, _ ->
    pure false
  where
  confirmRefund :: String -> Aff Boolean
  confirmRefund orderId = do
    outboxId <- services.ids.newOutboxId
    now <- services.clock.now
    { transitioned } <- services.db.markRefundConfirmed { orderId, outboxId, now }
    pure transitioned

  refuseRefund :: String -> Aff Boolean
  refuseRefund orderId = do
    now <- services.clock.now
    { transitioned } <- services.db.markRefundRefused { orderId, now }
    pure transitioned
