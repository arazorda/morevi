-- | How an order is fulfilled. Pickup only for now; adding a `Delivery` constructor later
-- | causes the compiler to point out every place that must handle it.
module Morevi.Fulfilment
  ( Fulfilment(..)
  , fulfilmentCode
  , fulfilmentCost
  , parseFulfilmentCode
  ) where

import Prelude

import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Morevi.Money (Money, free)

data Fulfilment = Pickup

derive instance Eq Fulfilment
derive instance Ord Fulfilment
derive instance Generic Fulfilment _

instance Show Fulfilment where
  show Pickup = "Pickup"

fulfilmentCost :: Fulfilment -> Money
fulfilmentCost Pickup = free

fulfilmentCode :: Fulfilment -> String
fulfilmentCode Pickup = "pickup"

parseFulfilmentCode :: String -> Maybe Fulfilment
parseFulfilmentCode = case _ of
  "pickup" -> Just Pickup
  _ -> Nothing
