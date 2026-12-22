-- | Email outbox delivery, one-time shop alert delivery, and best-effort cache invalidation.
module Morevi.Shop.Outbox
  ( flushAlerts
  , flushOutbox
  , invalidateProductsBestEffort
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldM)
import Effect.Aff (Aff, attempt)
import Morevi.Cart (ProductId)
import Morevi.Shop.Types (AlertRecord, OutboxFlushSummary, OutboxItem, Services)

-- | Best-effort product cache invalidation. Failures never roll back or fail a committed write.
invalidateProductsBestEffort :: Services -> Array ProductId -> Aff Unit
invalidateProductsBestEffort services productIds =
  if Array.null productIds then
    pure unit
  else
    void (attempt (services.cache.invalidateProducts (Array.nub productIds)))

-- | Claims due outbox emails with a 5-minute lease, attempts delivery, and either marks each
-- | email sent or records the failure (latching `EmailFailedAlert` once at `outboxMaxAttempts`).
flushOutbox :: Services -> Aff OutboxFlushSummary
flushOutbox services = do
  now <- services.clock.now
  claimed <- services.db.claimDueOutbox now
  summary <- foldM deliverOne { claimed: Array.length claimed, sent: 0, failed: 0, alertsLatched: 0 } claimed
  pure summary
  where
  deliverOne :: OutboxFlushSummary -> OutboxItem -> Aff OutboxFlushSummary
  deliverOne acc item = do
    result <- attempt
      ( services.mail.sendOrderEmail
          { outboxId: item.id
          , orderId: item.orderId
          , orderNumber: item.orderNumber
          , accessToken: item.accessToken
          , recipient: item.recipient
          , language: item.language
          , kind: item.kind
          }
      )
    case result of
      Right (Right _) -> do
        services.db.markOutboxSent item.id
        pure (acc { sent = acc.sent + 1 })
      _ -> do
        failNow <- services.clock.now
        { alertLatched } <- services.db.recordOutboxFailure { outboxId: item.id, now: failNow }
        pure
          ( acc
              { failed = acc.failed + 1
              , alertsLatched = acc.alertsLatched + if alertLatched then 1 else 0
              }
          )

-- | Claims and delivers any recorded shop alerts that have not been sent yet.
flushAlerts :: Services -> Aff Int
flushAlerts services = do
  now <- services.clock.now
  alerts <- services.db.claimDueAlerts now
  if Array.null alerts then
    pure 0
  else
    foldM deliverAlert 0 alerts
  where
  deliverAlert :: Int -> AlertRecord -> Aff Int
  deliverAlert sentCount alert = do
    result <- attempt
      ( services.mail.sendShopAlert
          { orderId: alert.orderId
          , orderNumber: alert.orderNumber
          , kind: alert.kind
          }
      )
    case result of
      Right (Right _) -> do
        services.db.markAlertSent { orderId: alert.orderId, kind: alert.kind }
        pure (sentCount + 1)
      _ -> pure sentCount
