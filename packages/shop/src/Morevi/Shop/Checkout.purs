-- | Two-step checkout with atomic stock reservation, lost-answer retry recovery,
-- | "continue paying" resumption, and safe bank order creation.
module Morevi.Shop.Checkout
  ( checkout
  , checkoutWithRetries
  , continuePaying
  , ensureBankOrder
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String as String
import Effect.Aff (Aff, attempt, throwError)
import Morevi.Cart (CartError(..), CartLine, ProductId)
import Morevi.Cart as Cart
import Morevi.Money as Money
import Morevi.Order (OrderState(..), UnpaidStage(..), isDefinitiveCreateRefusal, noAlerts)
import Morevi.Shop.Outbox (invalidateProductsBestEffort)
import Morevi.Shop.Types
  ( BankCreateFailure(..)
  , CheckoutError(..)
  , CheckoutRequest
  , CheckoutResult(..)
  , NewOrder
  , OrderRecord
  , ReserveBatchError(..)
  , Services
  , unpaidBrowserIdOf
  )

-- | Runs checkout with automatic retry recovery if the step-1 database answer is lost.
checkout :: Services -> CheckoutRequest -> Aff (Either CheckoutError CheckoutResult)
checkout services = checkoutWithRetries services 2

-- | Runs checkout step 1 (atomic reservation + order insert) with up to `maxReserveAttempts`
-- | attempts using the same order id and bank idempotency key on lost DB answers, then step 2.
checkoutWithRetries
  :: Services
  -> Int
  -> CheckoutRequest
  -> Aff (Either CheckoutError CheckoutResult)
checkoutWithRetries services maxReserveAttempts req =
  case validateRequest req of
    Left err -> pure (Left err)
    Right { email, total } -> do
      orderId <- services.ids.newOrderId
      orderNumber <- services.ids.newOrderNumber
      accessToken <- services.ids.newAccessToken
      bankIdempotencyKey <- services.ids.newIdempotencyKey
      now <- services.clock.now
      let
        newOrder :: NewOrder
        newOrder =
          { id: orderId
          , orderNumber
          , accessToken
          , browserId: req.browserId
          , customerEmail: email
          , language: req.language
          , fulfilment: req.fulfilment
          , lines: req.lines
          , total
          , bankIdempotencyKey
          , createdAt: now
          }
      reserveAndProceed (max 1 maxReserveAttempts) newOrder
  where
  reserveAndProceed :: Int -> NewOrder -> Aff (Either CheckoutError CheckoutResult)
  reserveAndProceed triesLeft newOrder =
    attempt (services.db.reserveOrder newOrder) >>= case _ of
      Right (Right _) -> do
        invalidateProductsBestEffort services (map _.productId newOrder.lines)
        ensureBankOrder services (initialOrderRecord newOrder) false

      Right (Left UniqueUnpaidBrowser) ->
        recoverAfterUniqueBrowser triesLeft newOrder

      Right (Left UniqueOrderId) ->
        recoverAfterUniqueOrderId newOrder

      Right (Left ProductMissing) ->
        pure (Left CheckoutProductUnavailable)

      Right (Left PriceMismatch) ->
        pure (Left CheckoutPriceChanged)

      Right (Left InsufficientStock) ->
        pure (Left CheckoutOutOfStock)

      Left err
        | triesLeft > 1 -> reserveAndProceed (triesLeft - 1) newOrder
        | otherwise -> throwError err

  -- | SQLite reports `orders.unpaid_browser_id` when either our own earlier try went through
  -- | and is still unpaid, OR this browser already has a different unpaid order.
  recoverAfterUniqueBrowser :: Int -> NewOrder -> Aff (Either CheckoutError CheckoutResult)
  recoverAfterUniqueBrowser triesLeft newOrder =
    services.db.findUnpaidOrderByBrowser newOrder.browserId >>= case _ of
      Just existing
        | existing.id == newOrder.id -> do
            invalidateProductsBestEffort services (map _.productId existing.lines)
            ensureBankOrder services existing false
        | otherwise ->
            continuePaying services existing
      Nothing ->
        -- | The conflicting unpaid order left `Unpaid` before our lookup. Check whether it
        -- | was our own order; otherwise retry if attempts remain.
        services.db.findOrderById newOrder.id >>= case _ of
          Just existing ->
            pure (Right (OrderAlreadySettled existing))
          Nothing
            | triesLeft > 1 -> reserveAndProceed (triesLeft - 1) newOrder
            | otherwise -> pure (Left CheckoutConflict)

  -- | SQLite reports `orders.id` when our earlier try went through AND already left the
  -- | unpaid state before the retry arrived.
  recoverAfterUniqueOrderId :: NewOrder -> Aff (Either CheckoutError CheckoutResult)
  recoverAfterUniqueOrderId newOrder =
    services.db.findOrderById newOrder.id >>= case _ of
      Just existing -> case existing.state of
        Unpaid _ -> ensureBankOrder services existing false
        _ -> pure (Right (OrderAlreadySettled existing))
      Nothing -> pure (Left CheckoutConflict)

-- | Resumes an existing unpaid order: returns the saved payment link immediately if present,
-- | or runs step 2 on demand if `paymentUrl` was not saved yet.
continuePaying :: Services -> OrderRecord -> Aff (Either CheckoutError CheckoutResult)
continuePaying services order = ensureBankOrder services order true

-- | Step 2: ensures a bank order exists and is persisted strictly before returning a redirect.
-- | Releases stock immediately ONLY on a definitive creation refusal, never on transient errors.
ensureBankOrder
  :: Services
  -> OrderRecord
  -> Boolean
  -> Aff (Either CheckoutError CheckoutResult)
ensureBankOrder services order resumed = case order.state of
  Unpaid (AwaitingPayment details) ->
    pure (Right (RedirectToBank { order, paymentUrl: details.paymentUrl, resumed }))

  Unpaid AwaitingBankOrder -> do
    bankResult <- services.bank.createOrder
      { idempotencyKey: order.bankIdempotencyKey
      , externalOrderId: order.orderNumber
      , accessToken: order.accessToken
      , language: order.language
      , total: order.total
      , lines: order.lines
      }
    case bankResult of
      Right details -> do
        -- | Persist `bankOrderId` and `paymentUrl` strictly before returning a redirect,
        -- | and redirect to whichever link is stored in the database.
        saved <- services.db.saveBankOrder order.id details
        case saved of
          Just updated -> case updated.state of
            Unpaid (AwaitingPayment persisted) ->
              pure (Right (RedirectToBank { order: updated, paymentUrl: persisted.paymentUrl, resumed }))
            Unpaid AwaitingBankOrder ->
              pure (Left (CheckoutBankUnavailable "bank payment link was not persisted"))
            _ ->
              pure (Right (OrderAlreadySettled updated))
          Nothing ->
            pure (Left CheckoutConflict)

      Left (BankCreateDefinitiveRefusal statusCode msg) ->
        if isDefinitiveCreateRefusal statusCode then do
          _ <- services.db.rejectAwaitingBankOrder order.id
          invalidateProductsBestEffort services (map _.productId order.lines)
          pure (Left (CheckoutBankRefused msg))
        else
          pure (Left (CheckoutBankUnavailable msg))

      Left (BankCreateTransientError msg) ->
        pure (Left (CheckoutBankUnavailable msg))

  _ ->
    pure (Right (OrderAlreadySettled order))

validateRequest :: CheckoutRequest -> Either CheckoutError { email :: String, total :: Money.Money }
validateRequest req = do
  let email = String.trim req.customerEmail
  if String.null email then
    Left CheckoutInvalidEmail
  else if Array.null req.lines then
    Left (CheckoutInvalidCart EmptyCart)
  else do
    validateLines [] req.lines
    case Cart.orderTotal req.lines req.fulfilment of
      Nothing -> Left (CheckoutInvalidCart TotalOverflow)
      Just total -> Right { email, total }
  where
  validateLines :: Array ProductId -> Array CartLine -> Either CheckoutError Unit
  validateLines seen lines = case Array.uncons lines of
    Nothing -> Right unit
    Just { head, tail }
      | Array.elem head.productId seen -> Left (CheckoutDuplicateProduct head.productId)
      | head.quantity <= 0 -> Left (CheckoutInvalidCart (InvalidQuantity head.productId))
      | not (Money.isValid head.unitPrice) -> Left (CheckoutInvalidCart (InvalidPrice head.productId))
      | otherwise -> case Cart.lineTotal head of
          Nothing -> Left (CheckoutInvalidCart TotalOverflow)
          Just _ -> validateLines (Array.snoc seen head.productId) tail

initialOrderRecord :: NewOrder -> OrderRecord
initialOrderRecord newOrder =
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
