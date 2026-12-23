-- | SQLite / Turso implementations of `Morevi.Shop.Types.DatabaseService` and `ShopQueries`.
-- | Every write is a single atomic `Turso.write` batch whose statement order and constraints
-- | match the proved model in `Morevi.Shop.World` and `PLAN.md`.
module Turso.Shop
  ( AdminProductSummary
  , LegacyOrderSummary
  , ShopQueries
  , databaseService
  , shopQueries
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (foldl, traverse_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff, throwError)
import Effect.Exception (error)
import Morevi.Cart (CartLine)
import Morevi.Fulfilment (Fulfilment, fulfilmentCode, parseFulfilmentCode)
import Morevi.Language (Language, languageCode, parseLanguageCode)
import Morevi.Money (Money, fromTetri, multiply, toTetri)
import Morevi.Order
  ( AlertKind(..)
  , OrderEmailKind(..)
  , OrderState(..)
  , OutboxEntry
  , OutboxState(..)
  , RefundReason(..)
  , RefundState(..)
  , UnpaidStage(..)
  , outboxMaxAttempts
  )
import Morevi.Shop.Types
  ( AdminError(..)
  , AlertRecord
  , AlertSendState(..)
  , DatabaseService
  , LatePaymentPaidResult(..)
  , LoginCodeCreateError(..)
  , LoginCodeVerifyResult(..)
  , OrderRecord
  , OutboxItem
  , ReserveBatchError(..)
  , SoldInShopBatchResult(..)
  , loginCodeRateLimitWindow
  , unpaidBrowserIdOf
  )
import Morevi.Time (Timestamp(..), isExpired, minutes, otpMaxAttempts, outboxLeaseUntil, toEpochMs, toMilliseconds)
import Turso (Batch, Database, Value, Violation(..), Write, execute, executeReturning, query, read, toValue, write)

type LegacyOrderSummary =
  { id :: String
  , orderNumber :: String
  , status :: String
  , totalTetri :: Int
  , currency :: String
  , itemsJson :: String
  , createdAt :: Timestamp
  }

type AdminProductSummary =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , priceTetri :: Int
  , stock :: Int
  , reservedOnline :: Int
  , coverImageUrl :: String
  , status :: String
  }

type ShopQueries =
  { findOrderByAccessToken :: String -> Aff (Maybe OrderRecord)
  , listOrdersByCustomerEmail :: String -> Aff (Array OrderRecord)
  , listLegacyOrdersByCustomerEmail :: String -> Aff (Array LegacyOrderSummary)
  , listAdminOrders :: { limit :: Int, state :: Maybe String } -> Aff (Array OrderRecord)
  , listAdminActiveProducts :: { limit :: Int } -> Aff (Array AdminProductSummary)
  , findOrderEmailContext :: String -> Aff (Maybe { items :: Array { title :: String, quantity :: Int, unitPrice :: Money, lineTotal :: Money }, total :: Money })
  , createSession :: { id :: String, tokenHash :: String, email :: String, createdAt :: Timestamp, expiresAt :: Timestamp } -> Aff Unit
  , findSessionByTokenHash :: { tokenHash :: String, now :: Timestamp } -> Aff (Maybe { id :: String, email :: String, isAdmin :: Boolean, expiresAt :: Timestamp })
  , deleteSessionByTokenHash :: String -> Aff Unit
  , isAdminEmail :: String -> Aff Boolean
  , listAdminAlertsOverview :: Timestamp -> Aff { alerts :: Array AlertRecord, failedOutbox :: Array OutboxItem, stuckOrders :: Array OrderRecord }
  , pruneExpiredAuth :: Timestamp -> Aff { deletedSessions :: Int, deletedLoginCodes :: Int }
  , upsertProduct :: { id :: String, slug :: String, artist :: String, title :: String, label :: String, priceTetri :: Int, stock :: Int, descriptionKa :: String, descriptionEn :: String, status :: String } -> Aff Unit
  , addAdminEmail :: String -> Aff Unit
  }

type OrderRow =
  { id :: String
  , order_number :: String
  , access_token :: String
  , browser_id :: String
  , unpaid_browser_id :: Maybe String
  , customer_email :: String
  , language :: String
  , fulfilment :: String
  , total_tetri :: Int
  , bank_idempotency_key :: String
  , bank_order_id :: Maybe String
  , payment_url :: Maybe String
  , state :: String
  , refund_reason :: String
  , refund_state :: String
  , alert_refund_refused :: Int
  , alert_email_failed :: Int
  , alert_amount_mismatch :: Int
  , alert_bank_wait_too_long :: Int
  , created_at :: Number
  }

type OrderLineRow =
  { order_id :: String
  , product_id :: String
  , unit_price_tetri :: Int
  , quantity :: Int
  }

type OutboxReturningRow =
  { id :: String
  , order_id :: String
  , kind :: String
  , state :: String
  , claimed_until :: Maybe Number
  , attempts :: Int
  , created_at :: Number
  }

type OutboxOrderMetaRow =
  { id :: String
  , order_number :: String
  , access_token :: String
  , customer_email :: String
  , language :: String
  }

type OutboxJoinedRow =
  { id :: String
  , order_id :: String
  , order_number :: String
  , access_token :: String
  , customer_email :: String
  , language :: String
  , kind :: String
  , state :: String
  , claimed_until :: Maybe Number
  , attempts :: Int
  , created_at :: Number
  }

type AlertReturningRow =
  { order_id :: String
  , kind :: String
  , send_state :: String
  , claimed_until :: Maybe Number
  , created_at :: Number
  }

type AlertOrderMetaRow =
  { id :: String
  , order_number :: String
  }

type AlertJoinedRow =
  { order_id :: String
  , order_number :: String
  , kind :: String
  , send_state :: String
  , claimed_until :: Maybe Number
  , created_at :: Number
  }

type LoginCodeCheckRow =
  { id :: String
  , code_hash :: String
  , attempts :: Int
  , used :: Int
  , expires_at :: Number
  }

type OrderEmailLineRow =
  { artist :: String
  , title :: String
  , quantity :: Int
  , unit_price_tetri :: Int
  }

type LegacyOrderRow =
  { id :: String
  , order_number :: String
  , status :: String
  , total_tetri :: Int
  , currency :: String
  , items_json :: String
  , created_at :: Number
  }

type AdminProductRow =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , price_tetri :: Int
  , stock :: Int
  , reserved_online :: Int
  , cover_image_url :: String
  , status :: String
  }

type SessionRow =
  { id :: String
  , email :: String
  , expires_at :: Number
  , is_admin :: Int
  }

databaseService :: Database -> DatabaseService
databaseService db =
  { reserveOrder: \newOrder -> do
      let
        unpaidBrowser = unpaidBrowserIdOf (Unpaid AwaitingBankOrder) newOrder.browserId
        batch =
          execute
            """INSERT INTO orders (
              id, order_number, access_token, browser_id, customer_email,
              language, fulfilment, total_tetri, bank_idempotency_key,
              bank_order_id, payment_url, state, refund_reason, refund_state,
              alert_refund_refused, alert_email_failed, alert_amount_mismatch, alert_bank_wait_too_long,
              created_at, unpaid_browser_id
            ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, NULL, NULL, 'awaiting_bank_order', '', '', 0, 0, 0, 0, ?10, ?11)"""
            [ toValue newOrder.id
            , toValue newOrder.orderNumber
            , toValue newOrder.accessToken
            , toValue newOrder.browserId
            , toValue newOrder.customerEmail
            , toValue (languageCode newOrder.language)
            , toValue (fulfilmentCode newOrder.fulfilment)
            , toValue (toTetri newOrder.total)
            , toValue newOrder.bankIdempotencyKey
            , toValue (toEpochMs newOrder.createdAt)
            , toValue unpaidBrowser
            ]
            *> traverse_
              ( \line ->
                  execute
                    """INSERT INTO order_lines (order_id, product_id, unit_price_tetri, current_price_tetri, product_status, quantity)
                    VALUES (
                      ?1,
                      ?2,
                      ?3,
                      COALESCE((SELECT price_tetri FROM products WHERE id = ?2), ?3),
                      COALESCE((SELECT status FROM products WHERE id = ?2), 'active'),
                      ?4
                    )"""
                    [ toValue newOrder.id
                    , toValue line.productId
                    , toValue (toTetri line.unitPrice)
                    , toValue line.quantity
                    ]
              )
              newOrder.lines
            *> traverse_
              ( \line ->
                  execute
                    "UPDATE products SET stock = stock - ?1 WHERE id = ?2"
                    [ toValue line.quantity, toValue line.productId ]
              )
              newOrder.lines
      write db batch >>= case _ of
        Right _ -> pure (Right unit)
        Left (Unique "orders.unpaid_browser_id") -> pure (Left UniqueUnpaidBrowser)
        Left (Unique "orders.id") -> pure (Left UniqueOrderId)
        Left ForeignKey -> pure (Left ProductMissing)
        Left (Check "product_active") -> pure (Left ProductMissing)
        Left (Check "price_unchanged") -> pure (Left PriceMismatch)
        Left (Check "stock_non_negative") -> pure (Left InsufficientStock)
        Left other -> throwError (error ("reserveOrder unexpected violation: " <> show other))

  , findOrderById: \orderId -> do
      rows <- read db (selectOrderById orderId)
      decodeSingleOrder rows

  , findOrderByBankOrderId: \bankOrderId -> do
      rows <- read db (selectOrdersWhere "bank_order_id = ?1" "" [ toValue bankOrderId ])
      decodeSingleOrder rows

  , findUnpaidOrderByBrowser: \browserId -> do
      rows <- read db (selectOrdersWhere "unpaid_browser_id = ?1" "" [ toValue browserId ])
      decodeSingleOrder rows

  , saveBankOrder: \orderId details -> do
      rows <- mustWrite db ("saveBankOrder " <> orderId) ado
        _ <- execute
          """UPDATE orders
          SET state = 'awaiting_payment', bank_order_id = ?2, payment_url = ?3
          WHERE id = ?1 AND state = 'awaiting_bank_order'"""
          [ toValue orderId, toValue details.bankOrderId, toValue details.paymentUrl ]
        loaded <- selectOrderById orderId
        in loaded
      decodeSingleOrder rows

  , rejectAwaitingBankOrder: \orderId -> do
      rows <- mustWrite db ("rejectAwaitingBankOrder " <> orderId) ado
        _ <- execute
          """UPDATE products
          SET stock = stock + COALESCE((
            SELECT ol.quantity
            FROM order_lines ol
            JOIN orders o ON o.id = ol.order_id
            WHERE ol.order_id = ?1 AND ol.product_id = products.id AND o.state = 'awaiting_bank_order'
          ), 0)
          WHERE id IN (
            SELECT ol.product_id
            FROM order_lines ol
            JOIN orders o ON o.id = ol.order_id
            WHERE ol.order_id = ?1 AND o.state = 'awaiting_bank_order'
          )"""
          [ toValue orderId ]
        _ <- execute
          """UPDATE orders
          SET state = 'rejected', unpaid_browser_id = NULL
          WHERE id = ?1 AND state = 'awaiting_bank_order'"""
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in loaded
      decodeSingleOrder rows

  , markOrderPaid: \{ orderId, outboxId, now } -> do
      result <- mustWrite db ("markOrderPaid " <> orderId) ado
        _ <- execute
          """INSERT OR IGNORE INTO outbox (id, order_id, kind, state, claimed_until, attempts, created_at)
          SELECT ?1, o.id, 'order_confirmed', 'pending', NULL, 0, ?3
          FROM orders o
          WHERE o.id = ?2 AND o.state = 'awaiting_payment'"""
          [ toValue outboxId, toValue orderId, toValue (toEpochMs now) ]
        updated <- execute
          """UPDATE orders
          SET state = 'paid', unpaid_browser_id = NULL
          WHERE id = ?1 AND state = 'awaiting_payment'"""
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      order <- decodeSingleOrder result.loaded
      pure { order, transitioned: result.updated > 0 }

  , markOrderRejected: \orderId -> do
      result <- mustWrite db ("markOrderRejected " <> orderId) ado
        _ <- execute
          """UPDATE products
          SET stock = stock + COALESCE((
            SELECT ol.quantity
            FROM order_lines ol
            JOIN orders o ON o.id = ol.order_id
            WHERE ol.order_id = ?1 AND ol.product_id = products.id AND o.state = 'awaiting_payment'
          ), 0)
          WHERE id IN (
            SELECT ol.product_id
            FROM order_lines ol
            JOIN orders o ON o.id = ol.order_id
            WHERE ol.order_id = ?1 AND o.state = 'awaiting_payment'
          )"""
          [ toValue orderId ]
        updated <- execute
          """UPDATE orders
          SET state = 'rejected', unpaid_browser_id = NULL
          WHERE id = ?1 AND state = 'awaiting_payment'"""
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      order <- decodeSingleOrder result.loaded
      pure { order, transitioned: result.updated > 0 }

  , applyLatePaymentPaid: \{ orderId, outboxId, now } -> do
      res <- write db ado
        _ <- execute
          """UPDATE products
          SET stock = stock - COALESCE((
            SELECT ol.quantity
            FROM order_lines ol
            JOIN orders o ON o.id = ol.order_id
            WHERE ol.order_id = ?1 AND ol.product_id = products.id AND o.state = 'rejected'
          ), 0)
          WHERE id IN (
            SELECT ol.product_id
            FROM order_lines ol
            JOIN orders o ON o.id = ol.order_id
            WHERE ol.order_id = ?1 AND o.state = 'rejected'
          )"""
          [ toValue orderId ]
        _ <- execute
          """INSERT OR IGNORE INTO outbox (id, order_id, kind, state, claimed_until, attempts, created_at)
          SELECT ?1, o.id, 'order_confirmed', 'pending', NULL, 0, ?3
          FROM orders o
          WHERE o.id = ?2 AND o.state = 'rejected'"""
          [ toValue outboxId, toValue orderId, toValue (toEpochMs now) ]
        updated <- execute
          """UPDATE orders
          SET state = 'paid'
          WHERE id = ?1 AND state = 'rejected'"""
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      case res of
        Left (Check "stock_non_negative") -> pure LatePaymentNoStock
        Left other -> throwError (error ("applyLatePaymentPaid unexpected violation: " <> show other))
        Right { updated, loaded } -> do
          order <- decodeSingleOrder loaded
          if updated > 0 then
            case order of
              Just o -> pure (LatePaymentStockRetaken o)
              Nothing -> pure (LatePaymentNotRejected Nothing)
          else
            pure (LatePaymentNotRejected order)

  , markLatePaymentRefundWanted: \orderId -> do
      result <- mustWrite db ("markLatePaymentRefundWanted " <> orderId) ado
        updated <- execute
          """UPDATE orders
          SET state = 'refund', refund_reason = 'late_payment_out_of_stock', refund_state = 'wanted'
          WHERE id = ?1 AND state = 'rejected'"""
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      order <- decodeSingleOrder result.loaded
      pure { order, transitioned: result.updated > 0 }

  , latchOrderAlert: \{ orderId, kind, now } -> do
      let
        col = alertColumn kind
        kindCode = alertKindCode kind
      result <- mustWrite db ("latchOrderAlert " <> orderId) ado
        _ <- execute
          ( """INSERT OR IGNORE INTO shop_alerts (order_id, kind, send_state, claimed_until, created_at)
            SELECT o.id, ?2, 'pending', NULL, ?3
            FROM orders o
            WHERE o.id = ?1 AND o.""" <> col <> " = 0"
          )
          [ toValue orderId, toValue kindCode, toValue (toEpochMs now) ]
        updated <- execute
          ("UPDATE orders SET " <> col <> " = 1 WHERE id = ?1 AND " <> col <> " = 0")
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      order <- decodeSingleOrder result.loaded
      pure { order, newlyLatched: result.updated > 0 }

  , listAwaitingBankOrder: do
      rows <- read db (selectOrdersWhere "state = 'awaiting_bank_order'" "ORDER BY created_at ASC, id ASC" [])
      decodeOrderList rows

  , listAwaitingPayment: do
      rows <- read db (selectOrdersWhere "state = 'awaiting_payment'" "ORDER BY created_at ASC, id ASC" [])
      decodeOrderList rows

  , listPendingRefunds: do
      rows <- read db
        ( selectOrdersWhere
            "state = 'refund' AND refund_state IN ('wanted', 'requested')"
            "ORDER BY created_at ASC, id ASC"
            []
        )
      decodeOrderList rows

  , markRefundRequested: \orderId -> do
      rows <- mustWrite db ("markRefundRequested " <> orderId) ado
        _ <- execute
          """UPDATE orders
          SET refund_state = 'requested'
          WHERE id = ?1 AND state = 'refund' AND refund_state = 'wanted'"""
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in loaded
      decodeSingleOrder rows

  , markRefundConfirmed: \{ orderId, outboxId, now } -> do
      result <- mustWrite db ("markRefundConfirmed " <> orderId) ado
        _ <- execute
          """INSERT OR IGNORE INTO outbox (id, order_id, kind, state, claimed_until, attempts, created_at)
          SELECT ?1, o.id, 'order_refunded', 'pending', NULL, 0, ?3
          FROM orders o
          WHERE o.id = ?2 AND o.state = 'refund' AND o.refund_state IN ('wanted', 'requested')"""
          [ toValue outboxId, toValue orderId, toValue (toEpochMs now) ]
        updated <- execute
          """UPDATE orders
          SET refund_state = 'done'
          WHERE id = ?1 AND state = 'refund' AND refund_state IN ('wanted', 'requested')"""
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      order <- decodeSingleOrder result.loaded
      pure { order, transitioned: result.updated > 0 }

  , markRefundRefused: \{ orderId, now } -> do
      result <- mustWrite db ("markRefundRefused " <> orderId) ado
        _ <- execute
          """INSERT OR IGNORE INTO shop_alerts (order_id, kind, send_state, claimed_until, created_at)
          SELECT o.id, 'refund_refused', 'pending', NULL, ?2
          FROM orders o
          WHERE o.id = ?1
            AND o.state = 'refund'
            AND o.refund_state IN ('wanted', 'requested')
            AND o.alert_refund_refused = 0"""
          [ toValue orderId, toValue (toEpochMs now) ]
        updated <- execute
          """UPDATE orders
          SET refund_state = 'refused', alert_refund_refused = 1
          WHERE id = ?1 AND state = 'refund' AND refund_state IN ('wanted', 'requested')"""
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      order <- decodeSingleOrder result.loaded
      pure { order, transitioned: result.updated > 0 }

  , claimDueOutbox: \now -> do
      let
        leaseUntil = toEpochMs (outboxLeaseUntil now)
        nowMs = toEpochMs now
      { claimed, orderMeta } <- mustWrite db "claimDueOutbox" ado
        claimed <-
          executeReturning
            """UPDATE outbox
          SET state = 'claimed', claimed_until = ?1
          WHERE attempts < ?2
            AND (state = 'pending' OR (state = 'claimed' AND claimed_until <= ?3))
          RETURNING id, order_id, kind, state, claimed_until, attempts, created_at"""
            [ toValue leaseUntil, toValue outboxMaxAttempts, toValue nowMs ]
            :: Batch Write (Array OutboxReturningRow)
        orderMeta <-
          query
            """SELECT id, order_number, access_token, customer_email, language
          FROM orders
          WHERE id IN (SELECT order_id FROM outbox WHERE state = 'claimed')"""
            []
            :: Batch Write (Array OutboxOrderMetaRow)
        in { claimed, orderMeta }
      decodeOrThrow (assembleClaimedOutbox claimed orderMeta)

  , markOutboxSent: \outboxId ->
      void $ mustWrite db ("markOutboxSent " <> outboxId)
        ( execute
            """UPDATE outbox
            SET state = 'sent', claimed_until = NULL
            WHERE id = ?1 AND state IN ('pending', 'claimed')"""
            [ toValue outboxId ]
        )

  , recordOutboxFailure: \{ outboxId, now } -> do
      latchedCount <- mustWrite db ("recordOutboxFailure " <> outboxId) ado
        _ <- execute
          """INSERT OR IGNORE INTO shop_alerts (order_id, kind, send_state, claimed_until, created_at)
          SELECT o.id, 'email_failed', 'pending', NULL, ?2
          FROM outbox e
          JOIN orders o ON o.id = e.order_id
          WHERE e.id = ?1
            AND e.state IN ('pending', 'claimed')
            AND e.attempts + 1 >= ?3
            AND o.alert_email_failed = 0"""
          [ toValue outboxId, toValue (toEpochMs now), toValue outboxMaxAttempts ]
        latched <- execute
          """UPDATE orders
          SET alert_email_failed = 1
          WHERE alert_email_failed = 0
            AND id IN (
              SELECT e.order_id
              FROM outbox e
              WHERE e.id = ?1
                AND e.state IN ('pending', 'claimed')
                AND e.attempts + 1 >= ?2
            )"""
          [ toValue outboxId, toValue outboxMaxAttempts ]
        _ <- execute
          """UPDATE outbox
          SET
            state = CASE WHEN attempts + 1 >= ?2 THEN 'failed' ELSE 'pending' END,
            attempts = attempts + 1,
            claimed_until = NULL
          WHERE id = ?1 AND state IN ('pending', 'claimed')"""
          [ toValue outboxId, toValue outboxMaxAttempts ]
        in latched
      pure { alertLatched: latchedCount > 0 }

  , claimDueAlerts: \now -> do
      let
        leaseUntil = toEpochMs (outboxLeaseUntil now)
        nowMs = toEpochMs now
      { claimed, orderMeta } <- mustWrite db "claimDueAlerts" ado
        claimed <-
          executeReturning
            """UPDATE shop_alerts
          SET send_state = 'claimed', claimed_until = ?1
          WHERE send_state = 'pending' OR (send_state = 'claimed' AND claimed_until <= ?2)
          RETURNING order_id, kind, send_state, claimed_until, created_at"""
            [ toValue leaseUntil, toValue nowMs ]
            :: Batch Write (Array AlertReturningRow)
        orderMeta <-
          query
            """SELECT id, order_number
          FROM orders
          WHERE id IN (SELECT order_id FROM shop_alerts WHERE send_state = 'claimed')"""
            []
            :: Batch Write (Array AlertOrderMetaRow)
        in { claimed, orderMeta }
      decodeOrThrow (assembleClaimedAlerts claimed orderMeta)

  , markAlertSent: \{ orderId, kind } ->
      void $ mustWrite db ("markAlertSent " <> orderId)
        ( execute
            """UPDATE shop_alerts
            SET send_state = 'sent', claimed_until = NULL
            WHERE order_id = ?1 AND kind = ?2"""
            [ toValue orderId, toValue (alertKindCode kind) ]
        )

  , adminMarkReady: \{ orderId, outboxId, now } -> do
      result <- mustWrite db ("adminMarkReady " <> orderId) ado
        _ <- execute
          """INSERT OR IGNORE INTO outbox (id, order_id, kind, state, claimed_until, attempts, created_at)
          SELECT ?1, o.id, 'order_ready', 'pending', NULL, 0, ?3
          FROM orders o
          WHERE o.id = ?2 AND o.state = 'paid'"""
          [ toValue outboxId, toValue orderId, toValue (toEpochMs now) ]
        updated <- execute
          "UPDATE orders SET state = 'ready' WHERE id = ?1 AND state = 'paid'"
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      order <- decodeSingleOrder result.loaded
      pure case order of
        Nothing -> Left AdminOrderNotFound
        Just o
          | result.updated > 0 -> Right o
          | otherwise -> Left (AdminInvalidOrderState o.state)

  , adminMarkPickedUp: \orderId -> do
      result <- mustWrite db ("adminMarkPickedUp " <> orderId) ado
        updated <- execute
          "UPDATE orders SET state = 'picked_up' WHERE id = ?1 AND state = 'ready'"
          [ toValue orderId ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      order <- decodeSingleOrder result.loaded
      pure case order of
        Nothing -> Left AdminOrderNotFound
        Just o
          | result.updated > 0 -> Right o
          | otherwise -> Left (AdminInvalidOrderState o.state)

  , adminCancel: \{ orderId, restock } -> do
      let reasonCode = if restock then "admin_cancelled_restock" else "admin_cancelled_no_restock"
      result <- mustWrite db ("adminCancel " <> orderId) ado
        _ <-
          if restock then
            execute
              """UPDATE products
              SET stock = stock + COALESCE((
                SELECT ol.quantity
                FROM order_lines ol
                JOIN orders o ON o.id = ol.order_id
                WHERE ol.order_id = ?1 AND ol.product_id = products.id AND o.state IN ('paid', 'ready')
              ), 0)
              WHERE id IN (
                SELECT ol.product_id
                FROM order_lines ol
                JOIN orders o ON o.id = ol.order_id
                WHERE ol.order_id = ?1 AND o.state IN ('paid', 'ready')
              )"""
              [ toValue orderId ]
          else
            pure 0
        updated <- execute
          """UPDATE orders
          SET state = 'refund', refund_reason = ?2, refund_state = 'wanted'
          WHERE id = ?1 AND state IN ('paid', 'ready')"""
          [ toValue orderId, toValue reasonCode ]
        loaded <- selectOrderById orderId
        in { updated, loaded }
      order <- decodeSingleOrder result.loaded
      pure case order of
        Nothing -> Left AdminOrderNotFound
        Just o
          | result.updated > 0 -> Right o
          | otherwise -> Left (AdminInvalidOrderState o.state)

  , adminSoldInShop: \{ productId, quantity } -> do
      res <- write db ado
        updated <- execute
          "UPDATE products SET stock = stock - ?1 WHERE id = ?2"
          [ toValue quantity, toValue productId ]
        prod <-
          query
            "SELECT stock FROM products WHERE id = ?1"
            [ toValue productId ]
            :: Batch Write (Array { stock :: Int })
        reserved <-
          query
            """SELECT COALESCE(SUM(ol.quantity), 0) AS reserved
          FROM order_lines ol
          JOIN orders o ON o.id = ol.order_id
          WHERE ol.product_id = ?1 AND o.state IN ('awaiting_bank_order', 'awaiting_payment')"""
            [ toValue productId ]
            :: Batch Write (Array { reserved :: Int })
        in { updated, prod, reserved }
      case res of
        Right { updated, prod, reserved }
          | updated == 0 -> pure SoldInShopProductMissing
          | otherwise ->
              pure
                ( SoldInShopUpdated
                    { remainingStock: fromMaybe 0 (map _.stock (Array.head prod))
                    , activeOnlineReservations: fromMaybe 0 (map _.reserved (Array.head reserved))
                    }
                )
        Left (Check "stock_non_negative") -> do
          { prod, reserved } <- read db ado
            prod <-
              query
                "SELECT stock FROM products WHERE id = ?1"
                [ toValue productId ]
                :: _ (Array { stock :: Int })
            reserved <-
              query
                """SELECT COALESCE(SUM(ol.quantity), 0) AS reserved
              FROM order_lines ol
              JOIN orders o ON o.id = ol.order_id
              WHERE ol.product_id = ?1 AND o.state IN ('awaiting_bank_order', 'awaiting_payment')"""
                [ toValue productId ]
                :: _ (Array { reserved :: Int })
            in { prod, reserved }
          pure
            ( SoldInShopBlocked
                { availableStock: fromMaybe 0 (map _.stock (Array.head prod))
                , reservedOnline: fromMaybe 0 (map _.reserved (Array.head reserved))
                }
            )
        Left other ->
          throwError (error ("adminSoldInShop unexpected violation: " <> show other))

  , createLoginCode: \newCode -> do
      res <- write db
        ( execute
            """INSERT INTO login_codes (id, email, code_hash, attempts, used, created_at, expires_at, recent_count)
            VALUES (
              ?1,
              ?2,
              ?3,
              0,
              0,
              ?4,
              ?5,
              (SELECT COUNT(*) FROM login_codes WHERE email = ?2 AND created_at >= ?6)
            )"""
            [ toValue newCode.id
            , toValue newCode.email
            , toValue newCode.codeHash
            , toValue (toEpochMs newCode.createdAt)
            , toValue (toEpochMs newCode.expiresAt)
            , toValue (toEpochMs newCode.rateLimitWindowStart)
            ]
        )
      case res of
        Right _ -> pure (Right unit)
        Left (Check "login_rate_limit") -> pure (Left LoginCodeRateLimited)
        Left other -> throwError (error ("createLoginCode unexpected violation: " <> show other))

  , verifyLoginCode: \{ email, codeHash, now } -> do
      latestRows <- mustWrite db ("verifyLoginCode " <> email) ado
        latest <-
          query
            """SELECT id, code_hash, attempts, used, expires_at
          FROM login_codes
          WHERE email = ?1
          ORDER BY created_at DESC, rowid DESC
          LIMIT 1"""
            [ toValue email ]
            :: Batch Write (Array LoginCodeCheckRow)
        _ <- execute
          """UPDATE login_codes
          SET
            used = CASE WHEN code_hash = ?2 THEN 1 ELSE used END,
            attempts = attempts + 1
          WHERE id = (
            SELECT id
            FROM login_codes
            WHERE email = ?1
            ORDER BY created_at DESC, rowid DESC
            LIMIT 1
          )
            AND used = 0
            AND expires_at > ?3
            AND attempts < ?4"""
          [ toValue email
          , toValue codeHash
          , toValue (toEpochMs now)
          , toValue otpMaxAttempts
          ]
        in latest
      pure case Array.head latestRows of
        Nothing -> LoginCodeNotFound
        Just target
          | target.used /= 0 -> LoginCodeAlreadyUsed
          | isExpired { expiresAt: Timestamp target.expires_at, now } -> LoginCodeExpired
          | target.attempts >= otpMaxAttempts -> LoginCodeTooManyAttempts
          | target.code_hash == codeHash -> LoginCodeVerified email
          | target.attempts + 1 >= otpMaxAttempts -> LoginCodeTooManyAttempts
          | otherwise -> LoginCodeMismatch
  }

shopQueries :: Database -> ShopQueries
shopQueries db =
  { findOrderByAccessToken: \token -> do
      rows <- read db (selectOrdersWhere "access_token = ?1" "" [ toValue token ])
      decodeSingleOrder rows

  , listOrdersByCustomerEmail: \email -> do
      rows <- read db
        ( selectOrdersWhere
            "lower(customer_email) = lower(?1)"
            "ORDER BY created_at DESC, id DESC"
            [ toValue (String.trim email) ]
        )
      decodeOrderList rows

  , listLegacyOrdersByCustomerEmail: \email -> do
      rows <- read db
        ( query
            """SELECT id, order_number, status, total_tetri, currency, items_json, created_at
            FROM legacy_orders
            WHERE lower(customer_email) = lower(?1)
            ORDER BY created_at DESC, id DESC"""
            [ toValue (String.trim email) ]
            :: _ (Array LegacyOrderRow)
        )
      pure $ map
        ( \r ->
            { id: r.id
            , orderNumber: r.order_number
            , status: r.status
            , totalTetri: r.total_tetri
            , currency: r.currency
            , itemsJson: r.items_json
            , createdAt: Timestamp r.created_at
            }
        )
        rows

  , listAdminOrders: \{ limit, state } -> do
      let safeLimit = clamp 1 200 limit
      rows <- case state of
        Just s | String.trim s /= "" ->
          read db
            ( selectOrdersWhere
                "state = ?1"
                ("ORDER BY created_at DESC, id DESC LIMIT " <> show safeLimit)
                [ toValue (String.trim s) ]
            )
        _ ->
          read db
            ( selectOrdersWhere
                "1 = 1"
                ("ORDER BY created_at DESC, id DESC LIMIT " <> show safeLimit)
                []
            )
      decodeOrderList rows

  , listAdminActiveProducts: \{ limit } -> do
      let safeLimit = clamp 1 200 limit
      rows <- read db
        ( query
            """SELECT p.id, p.slug, p.artist, p.title, p.label, p.catno,
                      p.price_tetri, p.stock,
                      COALESCE((
                        SELECT SUM(ol.quantity)
                        FROM order_lines ol
                        JOIN orders o ON o.id = ol.order_id
                        WHERE ol.product_id = p.id
                          AND o.state IN ('awaiting_bank_order', 'awaiting_payment')
                      ), 0) AS reserved_online,
                      p.cover_image_url, p.status
            FROM products p
            WHERE p.status = 'active'
            ORDER BY p.updated_at DESC, p.slug ASC
            LIMIT ?1"""
            [ toValue safeLimit ]
            :: _ (Array AdminProductRow)
        )
      pure $ map
        ( \r ->
            { id: r.id
            , slug: r.slug
            , artist: r.artist
            , title: r.title
            , label: r.label
            , catno: r.catno
            , priceTetri: r.price_tetri
            , stock: r.stock
            , reservedOnline: r.reserved_online
            , coverImageUrl: r.cover_image_url
            , status: r.status
            }
        )
        rows

  , findOrderEmailContext: \orderId -> do
      { orderRows, lineRows } <- read db ado
        orderRows <-
          query
            "SELECT total_tetri FROM orders WHERE id = ?1"
            [ toValue orderId ]
            :: _ (Array { total_tetri :: Int })
        lineRows <-
          query
            """SELECT p.artist, p.title, ol.quantity, ol.unit_price_tetri
          FROM order_lines ol
          JOIN products p ON p.id = ol.product_id
          WHERE ol.order_id = ?1
          ORDER BY ol.rowid ASC"""
            [ toValue orderId ]
            :: _ (Array OrderEmailLineRow)
        in { orderRows, lineRows }
      case Array.head orderRows of
        Nothing -> pure Nothing
        Just orderRow -> do
          total <- decodeOrThrow (decodeMoney "orders.total_tetri" orderRow.total_tetri)
          items <- decodeOrThrow (traverse decodeEmailLine lineRows)
          pure (Just { items, total })

  , createSession: \session ->
      void $ mustWrite db ("createSession " <> session.id)
        ( execute
            """INSERT INTO sessions (id, token_hash, email, created_at, expires_at)
            VALUES (?1, ?2, ?3, ?4, ?5)"""
            [ toValue session.id
            , toValue session.tokenHash
            , toValue session.email
            , toValue (toEpochMs session.createdAt)
            , toValue (toEpochMs session.expiresAt)
            ]
        )

  , findSessionByTokenHash: \{ tokenHash, now } -> do
      rows <- read db
        ( query
            """SELECT s.id, s.email, s.expires_at, CASE WHEN a.email IS NOT NULL THEN 1 ELSE 0 END AS is_admin
            FROM sessions s
            LEFT JOIN admins a ON lower(a.email) = lower(s.email)
            WHERE s.token_hash = ?1 AND s.expires_at > ?2
            LIMIT 1"""
            [ toValue tokenHash, toValue (toEpochMs now) ]
            :: _ (Array SessionRow)
        )
      pure $ map
        ( \r ->
            { id: r.id
            , email: r.email
            , isAdmin: r.is_admin /= 0
            , expiresAt: Timestamp r.expires_at
            }
        )
        (Array.head rows)

  , deleteSessionByTokenHash: \tokenHash ->
      void $ mustWrite db "deleteSessionByTokenHash"
        (execute "DELETE FROM sessions WHERE token_hash = ?1" [ toValue tokenHash ])

  , isAdminEmail: \email -> do
      rows <- read db
        ( query
            "SELECT 1 AS found FROM admins WHERE lower(email) = lower(?1) LIMIT 1"
            [ toValue (String.trim email) ]
            :: _ (Array { found :: Int })
        )
      pure (not (Array.null rows))

  , listAdminAlertsOverview: \now -> do
      let
        stuckCutoffMs = toEpochMs now - toMilliseconds (minutes 20.0)
        stuckPredicate =
          """(state IN ('awaiting_bank_order', 'awaiting_payment') AND created_at <= ?1)
             OR (state = 'refund' AND refund_state = 'refused')
             OR alert_refund_refused = 1
             OR alert_email_failed = 1
             OR alert_amount_mismatch = 1
             OR alert_bank_wait_too_long = 1"""
      { alertRows, failedOutboxRows, stuckOrderRows, stuckLineRows } <- read db ado
        alertRows <-
          query
            """SELECT sa.order_id, o.order_number, sa.kind, sa.send_state, sa.claimed_until, sa.created_at
          FROM shop_alerts sa
          JOIN orders o ON o.id = sa.order_id
          ORDER BY sa.created_at DESC, sa.order_id DESC, sa.kind ASC"""
            []
            :: _ (Array AlertJoinedRow)
        failedOutboxRows <-
          query
            """SELECT e.id, e.order_id, o.order_number, o.access_token, o.customer_email, o.language,
                    e.kind, e.state, e.claimed_until, e.attempts, e.created_at
          FROM outbox e
          JOIN orders o ON o.id = e.order_id
          WHERE e.state = 'failed'
          ORDER BY e.created_at DESC, e.id DESC"""
            []
            :: _ (Array OutboxJoinedRow)
        stuckOrderRows <-
          query
            ( "SELECT " <> orderSelectColumns <> " FROM orders WHERE " <> stuckPredicate
                <> " ORDER BY created_at DESC, id DESC"
            )
            [ toValue stuckCutoffMs ]
            :: _ (Array OrderRow)
        stuckLineRows <-
          query
            ( "SELECT order_id, product_id, unit_price_tetri, quantity FROM order_lines WHERE order_id IN (SELECT id FROM orders WHERE "
                <> stuckPredicate
                <> ") ORDER BY rowid ASC"
            )
            [ toValue stuckCutoffMs ]
            :: _ (Array OrderLineRow)
        in { alertRows, failedOutboxRows, stuckOrderRows, stuckLineRows }
      alerts <- decodeOrThrow (traverse decodeAlertJoinedRow alertRows)
      failedOutbox <- decodeOrThrow (traverse decodeOutboxJoinedRow failedOutboxRows)
      stuckOrders <- decodeOrderList { orders: stuckOrderRows, lines: stuckLineRows }
      pure { alerts, failedOutbox, stuckOrders }

  , pruneExpiredAuth: \now -> do
      let
        nowMs = toEpochMs now
        rateWindowStartMs = nowMs - toMilliseconds loginCodeRateLimitWindow
      mustWrite db "pruneExpiredAuth" ado
        deletedSessions <- execute
          "DELETE FROM sessions WHERE expires_at <= ?1"
          [ toValue nowMs ]
        deletedLoginCodes <- execute
          "DELETE FROM login_codes WHERE expires_at <= ?1 AND created_at < ?2"
          [ toValue nowMs, toValue rateWindowStartMs ]
        in { deletedSessions, deletedLoginCodes }

  , upsertProduct: \p ->
      void $ mustWrite db ("upsertProduct " <> p.id)
        ( execute
            """INSERT INTO products (
              id, slug, artist, title, label, price_tetri, stock,
              description_ka, description_en, status, created_at, updated_at
            )
            VALUES (
              ?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10,
              CAST(strftime('%s', 'now') AS INTEGER) * 1000,
              CAST(strftime('%s', 'now') AS INTEGER) * 1000
            )
            ON CONFLICT (id) DO UPDATE SET
              slug = excluded.slug,
              artist = excluded.artist,
              title = excluded.title,
              label = excluded.label,
              price_tetri = excluded.price_tetri,
              stock = excluded.stock,
              description_ka = excluded.description_ka,
              description_en = excluded.description_en,
              status = excluded.status,
              updated_at = excluded.updated_at"""
            [ toValue p.id
            , toValue p.slug
            , toValue p.artist
            , toValue p.title
            , toValue p.label
            , toValue p.priceTetri
            , toValue p.stock
            , toValue p.descriptionKa
            , toValue p.descriptionEn
            , toValue p.status
            ]
        )

  , addAdminEmail: \email ->
      void $ mustWrite db "addAdminEmail"
        (execute "INSERT OR IGNORE INTO admins (email) VALUES (lower(trim(?1)))" [ toValue email ])
  }

-- Helpers

mustWrite :: forall a. Database -> String -> Batch Write a -> Aff a
mustWrite db label batch = write db batch >>= case _ of
  Right a -> pure a
  Left violation -> throwError (error (label <> " failed constraint: " <> show violation))

decodeOrThrow :: forall a. Either String a -> Aff a
decodeOrThrow = either (throwError <<< error) pure

orderSelectColumns :: String
orderSelectColumns =
  """id, order_number, access_token, browser_id, unpaid_browser_id, customer_email,
     language, fulfilment, total_tetri, bank_idempotency_key, bank_order_id, payment_url,
     state, refund_reason, refund_state,
     alert_refund_refused, alert_email_failed, alert_amount_mismatch, alert_bank_wait_too_long,
     created_at"""

selectOrderById :: forall access. String -> Batch access { orders :: Array OrderRow, lines :: Array OrderLineRow }
selectOrderById orderId = ado
  orders <- query
    ("SELECT " <> orderSelectColumns <> " FROM orders WHERE id = ?1")
    [ toValue orderId ]
  lines <- query
    "SELECT order_id, product_id, unit_price_tetri, quantity FROM order_lines WHERE order_id = ?1 ORDER BY rowid ASC"
    [ toValue orderId ]
  in { orders, lines }

selectOrdersWhere
  :: forall access
   . String
  -> String
  -> Array Value
  -> Batch access { orders :: Array OrderRow, lines :: Array OrderLineRow }
selectOrdersWhere whereClause orderByClause params = ado
  orders <- query
    ( "SELECT " <> orderSelectColumns <> " FROM orders WHERE " <> whereClause
        <> if String.null orderByClause then "" else " " <> orderByClause
    )
    params
  lines <- query
    ( "SELECT order_id, product_id, unit_price_tetri, quantity FROM order_lines WHERE order_id IN (SELECT id FROM orders WHERE "
        <> whereClause
        <> ") ORDER BY rowid ASC"
    )
    params
  in { orders, lines }

decodeSingleOrder :: { orders :: Array OrderRow, lines :: Array OrderLineRow } -> Aff (Maybe OrderRecord)
decodeSingleOrder rows = Array.head <$> decodeOrderList rows

decodeOrderList :: { orders :: Array OrderRow, lines :: Array OrderLineRow } -> Aff (Array OrderRecord)
decodeOrderList { orders, lines } = decodeOrThrow do
  decodedLines <- traverse decodeLineRow lines
  let
    linesByOrder :: Map String (Array CartLine)
    linesByOrder = foldl
      (\acc (Tuple oid line) -> Map.alter (Just <<< flip Array.snoc line <<< fromMaybe []) oid acc)
      Map.empty
      decodedLines
  traverse (decodeOrderRow linesByOrder) orders

decodeLineRow :: OrderLineRow -> Either String (Tuple String CartLine)
decodeLineRow row = do
  unitPrice <- decodeMoney "order_lines.unit_price_tetri" row.unit_price_tetri
  pure (Tuple row.order_id { productId: row.product_id, unitPrice, quantity: row.quantity })

decodeOrderRow :: Map String (Array CartLine) -> OrderRow -> Either String OrderRecord
decodeOrderRow linesByOrder row = do
  language <- decodeLanguage row.language
  fulfilment <- decodeFulfilment row.fulfilment
  total <- decodeMoney "orders.total_tetri" row.total_tetri
  state <- decodeOrderState row
  pure
    { id: row.id
    , orderNumber: row.order_number
    , accessToken: row.access_token
    , browserId: row.browser_id
    , unpaidBrowserId: row.unpaid_browser_id
    , customerEmail: row.customer_email
    , language
    , fulfilment
    , lines: fromMaybe [] (Map.lookup row.id linesByOrder)
    , total
    , bankIdempotencyKey: row.bank_idempotency_key
    , bankOrderId: row.bank_order_id
    , paymentUrl: row.payment_url
    , state
    , alerts:
        { refundRefused: row.alert_refund_refused /= 0
        , emailFailed: row.alert_email_failed /= 0
        , amountMismatch: row.alert_amount_mismatch /= 0
        , bankWaitTooLong: row.alert_bank_wait_too_long /= 0
        }
    , createdAt: Timestamp row.created_at
    }

decodeOrderState :: OrderRow -> Either String OrderState
decodeOrderState row = case row.state of
  "awaiting_bank_order" -> Right (Unpaid AwaitingBankOrder)
  "awaiting_payment" -> case row.bank_order_id, row.payment_url of
    Just bankOrderId, Just paymentUrl ->
      Right (Unpaid (AwaitingPayment { bankOrderId, paymentUrl }))
    _, _ ->
      Left ("awaiting_payment order missing bank_order_id or payment_url: " <> row.id)
  "paid" -> Right Paid
  "ready" -> Right Ready
  "picked_up" -> Right PickedUp
  "rejected" -> Right Rejected
  "refund" -> do
    reason <- case row.refund_reason of
      "late_payment_out_of_stock" -> Right LatePaymentOutOfStock
      "admin_cancelled_restock" -> Right (AdminCancelled { restock: true })
      "admin_cancelled_no_restock" -> Right (AdminCancelled { restock: false })
      other -> Left ("unknown refund_reason: " <> other)
    refundState <- case row.refund_state of
      "wanted" -> Right RefundWanted
      "requested" -> Right RefundRequested
      "done" -> Right RefundDone
      "refused" -> Right RefundRefused
      other -> Left ("unknown refund_state: " <> other)
    Right (OrderRefund { reason, state: refundState })
  other -> Left ("unknown order state: " <> other)

decodeMoney :: String -> Int -> Either String Money
decodeMoney field tetri = case fromTetri tetri of
  Just m -> Right m
  Nothing -> Left ("invalid money value for " <> field <> ": " <> show tetri)

decodeLanguage :: String -> Either String Language
decodeLanguage code = case parseLanguageCode code of
  Just lang -> Right lang
  Nothing -> Left ("unknown language code: " <> code)

decodeFulfilment :: String -> Either String Fulfilment
decodeFulfilment code = case parseFulfilmentCode code of
  Just f -> Right f
  Nothing -> Left ("unknown fulfilment code: " <> code)

decodeEmailKind :: String -> Either String OrderEmailKind
decodeEmailKind = case _ of
  "order_confirmed" -> Right OrderConfirmedEmail
  "order_ready" -> Right OrderReadyEmail
  "order_refunded" -> Right OrderRefundedEmail
  other -> Left ("unknown outbox email kind: " <> other)

alertKindCode :: AlertKind -> String
alertKindCode = case _ of
  RefundRefusedAlert -> "refund_refused"
  EmailFailedAlert -> "email_failed"
  AmountMismatchAlert -> "amount_mismatch"
  BankWaitTooLongAlert -> "bank_wait_too_long"

decodeAlertKind :: String -> Either String AlertKind
decodeAlertKind = case _ of
  "refund_refused" -> Right RefundRefusedAlert
  "email_failed" -> Right EmailFailedAlert
  "amount_mismatch" -> Right AmountMismatchAlert
  "bank_wait_too_long" -> Right BankWaitTooLongAlert
  other -> Left ("unknown alert kind: " <> other)

alertColumn :: AlertKind -> String
alertColumn = case _ of
  RefundRefusedAlert -> "alert_refund_refused"
  EmailFailedAlert -> "alert_email_failed"
  AmountMismatchAlert -> "alert_amount_mismatch"
  BankWaitTooLongAlert -> "alert_bank_wait_too_long"

decodeOutboxEntry :: String -> Maybe Number -> Int -> Either String OutboxEntry
decodeOutboxEntry stateStr claimedUntil attempts = do
  state <- case stateStr of
    "pending" -> Right OutboxPending
    "claimed" -> case claimedUntil of
      Just ts -> Right (OutboxClaimed { claimedUntil: Timestamp ts })
      Nothing -> Left "claimed outbox entry missing claimed_until"
    "sent" -> Right OutboxSent
    "failed" -> Right OutboxFailed
    other -> Left ("unknown outbox state: " <> other)
  Right { state, attempts }

decodeAlertSendState :: String -> Maybe Number -> Either String AlertSendState
decodeAlertSendState stateStr claimedUntil = case stateStr of
  "pending" -> Right AlertPending
  "claimed" -> case claimedUntil of
    Just ts -> Right (AlertClaimed { claimedUntil: Timestamp ts })
    Nothing -> Left "claimed alert missing claimed_until"
  "sent" -> Right AlertSent
  other -> Left ("unknown alert send_state: " <> other)

assembleClaimedOutbox :: Array OutboxReturningRow -> Array OutboxOrderMetaRow -> Either String (Array OutboxItem)
assembleClaimedOutbox claimed orderMeta =
  let
    metaMap :: Map String OutboxOrderMetaRow
    metaMap = foldl (\acc m -> Map.insert m.id m acc) Map.empty orderMeta
  in
    traverse
      ( \row -> case Map.lookup row.order_id metaMap of
          Nothing -> Left ("outbox order metadata missing for order_id: " <> row.order_id)
          Just meta -> do
            language <- decodeLanguage meta.language
            kind <- decodeEmailKind row.kind
            entry <- decodeOutboxEntry row.state row.claimed_until row.attempts
            Right
              { id: row.id
              , orderId: row.order_id
              , orderNumber: meta.order_number
              , accessToken: meta.access_token
              , recipient: meta.customer_email
              , language
              , kind
              , entry
              , createdAt: Timestamp row.created_at
              }
      )
      claimed

decodeOutboxJoinedRow :: OutboxJoinedRow -> Either String OutboxItem
decodeOutboxJoinedRow row = do
  language <- decodeLanguage row.language
  kind <- decodeEmailKind row.kind
  entry <- decodeOutboxEntry row.state row.claimed_until row.attempts
  Right
    { id: row.id
    , orderId: row.order_id
    , orderNumber: row.order_number
    , accessToken: row.access_token
    , recipient: row.customer_email
    , language
    , kind
    , entry
    , createdAt: Timestamp row.created_at
    }

assembleClaimedAlerts :: Array AlertReturningRow -> Array AlertOrderMetaRow -> Either String (Array AlertRecord)
assembleClaimedAlerts claimed orderMeta =
  let
    metaMap :: Map String String
    metaMap = foldl (\acc m -> Map.insert m.id m.order_number acc) Map.empty orderMeta
  in
    traverse
      ( \row -> case Map.lookup row.order_id metaMap of
          Nothing -> Left ("alert order metadata missing for order_id: " <> row.order_id)
          Just orderNumber -> do
            kind <- decodeAlertKind row.kind
            sendState <- decodeAlertSendState row.send_state row.claimed_until
            Right
              { orderId: row.order_id
              , orderNumber
              , kind
              , sendState
              , createdAt: Timestamp row.created_at
              }
      )
      claimed

decodeAlertJoinedRow :: AlertJoinedRow -> Either String AlertRecord
decodeAlertJoinedRow row = do
  kind <- decodeAlertKind row.kind
  sendState <- decodeAlertSendState row.send_state row.claimed_until
  Right
    { orderId: row.order_id
    , orderNumber: row.order_number
    , kind
    , sendState
    , createdAt: Timestamp row.created_at
    }

decodeEmailLine
  :: OrderEmailLineRow
  -> Either String { title :: String, quantity :: Int, unitPrice :: Money, lineTotal :: Money }
decodeEmailLine row = do
  unitPrice <- decodeMoney "order_lines.unit_price_tetri" row.unit_price_tetri
  lineTotal <- case multiply unitPrice row.quantity of
    Just total -> Right total
    Nothing -> Left ("order_lines lineTotal overflow for: " <> row.title)
  let
    artist = String.trim row.artist
    title = if String.null artist then row.title else artist <> " — " <> row.title
  Right { title, quantity: row.quantity, unitPrice, lineTotal }
