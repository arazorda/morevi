-- | Order reconciliation shared by bank callbacks, customer return pages, and the 1-minute job.
module Morevi.Shop.Reconcile
  ( reconcileByBankOrderId
  , reconcileOrder
  , reconcileOrderCore
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff (Aff, attempt)
import Morevi.Order (AlertKind(..), OrderState(..), UnpaidStage(..), verifyPayment)
import Morevi.Shop.Outbox (flushOutbox, invalidateProductsBestEffort)
import Morevi.Shop.Types
  ( BankReceiptStatus(..)
  , LatePaymentPaidResult(..)
  , OrderRecord
  , ReconcileResult(..)
  , Services
  )

-- | Reconciles an order by internal order id, then flushes the outbox best-effort if a
-- | customer email was enqueued.
reconcileOrder :: Services -> String -> Aff ReconcileResult
reconcileOrder services orderId =
  services.db.findOrderById orderId >>= case _ of
    Nothing -> pure ReconcileNotFound
    Just order -> do
      { result, emailEnqueued } <- reconcileOrderCore services order
      when emailEnqueued (void (attempt (flushOutbox services)))
      pure result

-- | Reconciles an order by bank order id (for webhook callbacks). Returns `ReconcileIgnored`
-- | if the bank order id has not been saved yet.
reconcileByBankOrderId :: Services -> String -> Aff ReconcileResult
reconcileByBankOrderId services bankOrderId =
  services.db.findOrderByBankOrderId bankOrderId >>= case _ of
    Nothing -> pure ReconcileIgnored
    Just order -> do
      { result, emailEnqueued } <- reconcileOrderCore services order
      when emailEnqueued (void (attempt (flushOutbox services)))
      pure result

-- | Core reconciliation logic without outbox flushing (used by `runCronTick` which flushes
-- | the outbox once at the end of the tick).
reconcileOrderCore
  :: Services
  -> OrderRecord
  -> Aff { result :: ReconcileResult, order :: OrderRecord, emailEnqueued :: Boolean }
reconcileOrderCore services order
  -- | Once an amount/currency mismatch has been alerted for manual review, stop polling BOG.
  | order.alerts.amountMismatch =
      pure { result: ReconcileUnchanged order, order, emailEnqueued: false }
  | otherwise = case order.state, order.bankOrderId of
      -- | Ignore callbacks or status checks before step 2 has persisted `bankOrderId`.
      Unpaid AwaitingBankOrder, _ ->
        pure { result: ReconcileIgnored, order, emailEnqueued: false }
      _, Nothing ->
        pure { result: ReconcileIgnored, order, emailEnqueued: false }

      Unpaid (AwaitingPayment _), Just bankOrderId ->
        services.bank.getOrderStatus bankOrderId >>= case _ of
          Left _ ->
            pure { result: ReconcileBankUnavailable order, order, emailEnqueued: false }

          Right ReceiptPending ->
            pure { result: ReconcileUnchanged order, order, emailEnqueued: false }

          Right ReceiptRejected -> do
            { order: maybeUpdated, transitioned } <- services.db.markOrderRejected order.id
            let current = fromMaybe order maybeUpdated
            when transitioned (invalidateProductsBestEffort services (map _.productId current.lines))
            pure { result: if transitioned then ReconcileRejected current else ReconcileUnchanged current, order: current, emailEnqueued: false }

          Right (ReceiptPaid report) -> case verifyPayment order.total report of
            Left mismatch -> do
              now <- services.clock.now
              { order: maybeUpdated } <- services.db.latchOrderAlert { orderId: order.id, kind: AmountMismatchAlert, now }
              let current = fromMaybe order maybeUpdated
              pure { result: ReconcileAmountMismatch { order: current, mismatch }, order: current, emailEnqueued: false }

            Right _ -> do
              outboxId <- services.ids.newOutboxId
              now <- services.clock.now
              { order: maybeUpdated, transitioned } <- services.db.markOrderPaid { orderId: order.id, outboxId, now }
              let current = fromMaybe order maybeUpdated
              pure
                { result: if transitioned then ReconcilePaid current else ReconcileUnchanged current
                , order: current
                , emailEnqueued: transitioned
                }

          Right _ ->
            pure { result: ReconcileUnchanged order, order, emailEnqueued: false }

      -- | Late payment arriving after the order was rejected: verify amount/currency, try to
      -- | retake stock and mark paid in one batch, or enter `LatePaymentOutOfStock` refund
      -- | without ever adding stock.
      Rejected, Just bankOrderId ->
        services.bank.getOrderStatus bankOrderId >>= case _ of
          Left _ ->
            pure { result: ReconcileBankUnavailable order, order, emailEnqueued: false }

          Right (ReceiptPaid report) -> case verifyPayment order.total report of
            Left mismatch -> do
              now <- services.clock.now
              { order: maybeUpdated } <- services.db.latchOrderAlert { orderId: order.id, kind: AmountMismatchAlert, now }
              let current = fromMaybe order maybeUpdated
              pure { result: ReconcileAmountMismatch { order: current, mismatch }, order: current, emailEnqueued: false }

            Right _ -> do
              outboxId <- services.ids.newOutboxId
              now <- services.clock.now
              services.db.applyLatePaymentPaid { orderId: order.id, outboxId, now } >>= case _ of
                LatePaymentStockRetaken current -> do
                  invalidateProductsBestEffort services (map _.productId current.lines)
                  pure { result: ReconcilePaid current, order: current, emailEnqueued: true }

                LatePaymentNoStock -> do
                  { order: maybeUpdated, transitioned } <- services.db.markLatePaymentRefundWanted order.id
                  let current = fromMaybe order maybeUpdated
                  pure
                    { result: if transitioned then ReconcileLatePaymentRefundWanted current else ReconcileUnchanged current
                    , order: current
                    , emailEnqueued: false
                    }

                LatePaymentNotRejected maybeUpdated ->
                  let
                    current = fromMaybe order maybeUpdated
                  in
                    pure { result: ReconcileUnchanged current, order: current, emailEnqueued: false }

          Right _ ->
            pure { result: ReconcileUnchanged order, order, emailEnqueued: false }

      -- | Paid, Ready, PickedUp, and OrderRefund orders are not modified by payment reconciliation.
      _, Just _ ->
        pure { result: ReconcileUnchanged order, order, emailEnqueued: false }
