-- | Admin and pickup workflows: mark ready, mark picked up, cancel with explicit restock
-- | choice, and record in-shop sales with warnings for active unpaid online reservations.
module Morevi.Shop.Admin
  ( adminCancel
  , adminMarkPickedUp
  , adminMarkReady
  , adminSoldInShop
  ) where

import Prelude

import Data.Either (Either(..))
import Effect.Aff (Aff, attempt)
import Morevi.Cart (ProductId)
import Morevi.Shop.Outbox (flushOutbox, invalidateProductsBestEffort)
import Morevi.Shop.Types
  ( AdminError(..)
  , OrderRecord
  , Services
  , SoldInShopBatchResult(..)
  , SoldInShopResult(..)
  )

-- | Marks a paid order ready for pickup, enqueues `OrderReadyEmail` in the same atomic
-- | batch, and triggers a best-effort outbox flush.
adminMarkReady :: Services -> String -> Aff (Either AdminError OrderRecord)
adminMarkReady services orderId = do
  outboxId <- services.ids.newOutboxId
  now <- services.clock.now
  result <- services.db.adminMarkReady { orderId, outboxId, now }
  case result of
    Right order -> do
      void (attempt (flushOutbox services))
      pure (Right order)
    Left err ->
      pure (Left err)

-- | Marks a ready order picked up by the customer.
adminMarkPickedUp :: Services -> String -> Aff (Either AdminError OrderRecord)
adminMarkPickedUp services orderId = services.db.adminMarkPickedUp orderId

-- | Cancels a `Paid` or `Ready` order into `RefundWanted`, returning stock ONLY when
-- | `restock` is `true`.
adminCancel :: Services -> { orderId :: String, restock :: Boolean } -> Aff (Either AdminError OrderRecord)
adminCancel services input = do
  result <- services.db.adminCancel input
  case result of
    Right order -> do
      when input.restock (invalidateProductsBestEffort services (map _.productId order.lines))
      pure (Right order)
    Left err ->
      pure (Left err)

-- | Records an in-person sale in the physical shop. Warns when stock cannot be decremented
-- | because `stock == 0` (or below requested quantity) is caused by an active unpaid online
-- | reservation.
adminSoldInShop
  :: Services
  -> { productId :: ProductId, quantity :: Int }
  -> Aff (Either AdminError SoldInShopResult)
adminSoldInShop services { productId, quantity }
  | quantity <= 0 = pure (Left AdminInvalidQuantity)
  | otherwise =
      services.db.adminSoldInShop { productId, quantity } >>= case _ of
        SoldInShopProductMissing ->
          pure (Left AdminProductNotFound)

        SoldInShopUpdated { remainingStock, activeOnlineReservations } -> do
          invalidateProductsBestEffort services [ productId ]
          pure
            ( Right
                ( SoldInShopRecorded
                    { productId
                    , remainingStock
                    , activeOnlineReservations
                    }
                )
            )

        SoldInShopBlocked { availableStock, reservedOnline }
          | reservedOnline > 0 ->
              pure
                ( Right
                    ( SoldInShopWarnOnlineReservation
                        { productId
                        , availableStock
                        , reservedOnline
                        }
                    )
                )
          | otherwise ->
              pure
                ( Left
                    ( AdminInsufficientStock
                        { productId
                        , requested: quantity
                        , available: availableStock
                        }
                    )
                )
