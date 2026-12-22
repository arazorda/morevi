module Morevi.Money (Money(..), free) where

import Prelude

-- | In tetri, of which a lari has 100.
newtype Money = Money Int

derive newtype instance Eq Money
derive newtype instance Ord Money
derive newtype instance Show Money

instance Semigroup Money where
  append (Money a) (Money b) = Money (a + b)

instance Monoid Money where
  mempty = free

free :: Money
free = Money 0
