-- | Cart lines, price and stock validation, and checked order totals.
module Morevi.Cart
  ( CartError(..)
  , CartLine
  , ProductId
  , ProductSnapshot
  , lineTotal
  , linesTotal
  , orderTotal
  , totalRequestedFor
  , validateCart
  , validateLine
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Morevi.Fulfilment (Fulfilment, fulfilmentCost)
import Morevi.Money (Money, free)
import Morevi.Money as Money

type ProductId = String

type CartLine =
  { productId :: ProductId
  , unitPrice :: Money
  , quantity :: Int
  }

type ProductSnapshot =
  { productId :: ProductId
  , price :: Money
  , stock :: Int
  }

data CartError
  = EmptyCart
  | InvalidQuantity ProductId
  | InvalidPrice ProductId
  | ProductUnavailable ProductId
  | PriceChanged { productId :: ProductId, expected :: Money, actual :: Money }
  | OutOfStock { productId :: ProductId, requested :: Int, available :: Int }
  | TotalOverflow

derive instance Eq CartError
derive instance Ord CartError
derive instance Generic CartError _

instance Show CartError where
  show = case _ of
    EmptyCart -> "EmptyCart"
    InvalidQuantity pid -> "InvalidQuantity " <> show pid
    InvalidPrice pid -> "InvalidPrice " <> show pid
    ProductUnavailable pid -> "ProductUnavailable " <> show pid
    PriceChanged r ->
      "PriceChanged { productId: " <> show r.productId
        <> ", expected: "
        <> show r.expected
        <> ", actual: "
        <> show r.actual
        <> " }"
    OutOfStock r ->
      "OutOfStock { productId: " <> show r.productId
        <> ", requested: "
        <> show r.requested
        <> ", available: "
        <> show r.available
        <> " }"
    TotalOverflow -> "TotalOverflow"

-- | Checked total for a single cart line (`unitPrice * quantity`).
lineTotal :: CartLine -> Maybe Money
lineTotal line = Money.multiply line.unitPrice line.quantity

-- | Checked sum of all cart lines.
linesTotal :: Array CartLine -> Maybe Money
linesTotal lines = case Array.uncons lines of
  Nothing -> Just free
  Just { head, tail } -> case lineTotal head of
    Nothing -> Nothing
    Just lt -> case linesTotal tail of
      Nothing -> Nothing
      Just rest -> Money.add lt rest

-- | Order total: checked sum of all line totals plus fulfilment cost.
orderTotal :: Array CartLine -> Fulfilment -> Maybe Money
orderTotal lines fulfilment = case linesTotal lines of
  Nothing -> Nothing
  Just subtotal -> Money.add subtotal (fulfilmentCost fulfilment)

-- | Total quantity requested for a given product across all lines in the cart.
totalRequestedFor :: ProductId -> Array CartLine -> Int
totalRequestedFor pid lines = case Array.uncons lines of
  Nothing -> 0
  Just { head, tail } ->
    (if head.productId == pid then head.quantity else 0) + totalRequestedFor pid tail

-- | Validates a single cart line against the current product snapshot.
validateLine :: (ProductId -> Maybe ProductSnapshot) -> CartLine -> Either CartError Money
validateLine lookupProduct line
  | line.quantity <= 0 = Left (InvalidQuantity line.productId)
  | not (Money.isValid line.unitPrice) = Left (InvalidPrice line.productId)
  | otherwise = case lookupProduct line.productId of
      Nothing -> Left (ProductUnavailable line.productId)
      Just current
        | not (Money.isValid current.price) -> Left (InvalidPrice line.productId)
        | current.price /= line.unitPrice ->
            Left (PriceChanged { productId: line.productId, expected: line.unitPrice, actual: current.price })
        | current.stock < line.quantity ->
            Left (OutOfStock { productId: line.productId, requested: line.quantity, available: current.stock })
        | otherwise -> case lineTotal line of
            Nothing -> Left TotalOverflow
            Just total -> Right total

-- | Validates every line in a cart (including aggregate requested quantity per product)
-- | and returns the checked order total including fulfilment.
validateCart
  :: (ProductId -> Maybe ProductSnapshot)
  -> Array CartLine
  -> Fulfilment
  -> Either CartError Money
validateCart lookupProduct lines fulfilment = case Array.uncons lines of
  Nothing -> Left EmptyCart
  Just _ -> case validateLines lines of
    Left err -> Left err
    Right _ -> case orderTotal lines fulfilment of
      Nothing -> Left TotalOverflow
      Just total -> Right total
  where
  validateLines remaining = case Array.uncons remaining of
    Nothing -> Right unit
    Just { head, tail } -> case validateLine lookupProduct head of
      Left err -> Left err
      Right _ -> case lookupProduct head.productId of
        Nothing -> Left (ProductUnavailable head.productId)
        Just current ->
          let
            requested = totalRequestedFor head.productId lines
          in
            if current.stock < requested then
              Left (OutOfStock { productId: head.productId, requested, available: current.stock })
            else
              validateLines tail
