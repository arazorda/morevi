-- | Georgian Lari (GEL) amounts in integer tetri (1 GEL = 100 tetri), bounded to prevent
-- | 32-bit `Int` wraparound.
module Morevi.Money
  ( Money(..)
  , add
  , formatGel
  , free
  , fromLari
  , fromTetri
  , isValid
  , maxLari
  , maxMoney
  , maxTetri
  , minTetri
  , multiply
  , parseGel
  , remainderTetri
  , sub
  , sum
  , toTetri
  , wholeLari
  ) where

import Prelude hiding (add, sub)

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Data.String.Common as String
import Data.String.Pattern (Pattern(..))
import Morevi.Money.Internal (digitChar, formatNatChars, parseNat, parseTetriChars)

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

minTetri :: Int
minTetri = 0

-- | 1,000,000.00 GEL in tetri. Well below 2^31 - 1 so checked addition, multiplication,
-- | and base-10 parsing never wrap 32-bit `Int`.
maxTetri :: Int
maxTetri = 100000000

maxLari :: Int
maxLari = 1000000

maxMoney :: Money
maxMoney = Money maxTetri

isValid :: Money -> Boolean
isValid (Money t) = t >= minTetri && t <= maxTetri

fromTetri :: Int -> Maybe Money
fromTetri t
  | t >= minTetri && t <= maxTetri = Just (Money t)
  | otherwise = Nothing

fromLari :: Int -> Maybe Money
fromLari l
  | l >= 0 && l <= maxLari = Just (Money (l * 100))
  | otherwise = Nothing

toTetri :: Money -> Int
toTetri (Money t) = t

wholeLari :: Money -> Int
wholeLari (Money t) = t / 100

remainderTetri :: Money -> Int
remainderTetri (Money t) = t `mod` 100

-- | Checked addition that refuses invalid amounts and overflow past `maxMoney`.
add :: Money -> Money -> Maybe Money
add (Money a) (Money b) =
  if a >= minTetri && a <= maxTetri && b >= minTetri && b <= maxTetri && a <= maxTetri - b then
    Just (Money (a + b))
  else
    Nothing

-- | Checked subtraction that refuses invalid amounts and negative results.
sub :: Money -> Money -> Maybe Money
sub (Money a) (Money b)
  | a < minTetri || a > maxTetri || b < minTetri || b > maxTetri = Nothing
  | a < b = Nothing
  | otherwise = Just (Money (a - b))

-- | Checked multiplication of a unit price by a non-negative integer quantity.
multiply :: Money -> Int -> Maybe Money
multiply (Money unitPrice) qty
  | unitPrice < minTetri || unitPrice > maxTetri || qty < 0 = Nothing
  | unitPrice == 0 || qty == 0 = Just free
  | qty > maxTetri / unitPrice = Nothing
  | otherwise =
      let
        total = unitPrice * qty
      in
        if total < minTetri || total > maxTetri then Nothing else Just (Money total)

-- | Checked sum of an array of amounts.
sum :: Array Money -> Maybe Money
sum xs = case Array.uncons xs of
  Nothing -> Just free
  Just { head, tail } -> case sum tail of
    Nothing -> Nothing
    Just rest -> add head rest

-- | Formats a `Money` amount as exact decimal GEL (e.g. `"0.00"`, `"12.34"`) using
-- | integer division and modulo only.
formatGel :: Money -> String
formatGel (Money t) =
  if t < 0 then "-" <> formatNonNeg (if t == bottom then maxTetri else negate t)
  else formatNonNeg t
  where
  formatNonNeg n =
    let
      lari = n / 100
      tetri = n `mod` 100
    in
      CodeUnits.fromCharArray
        (formatNatChars lari <> [ '.', digitChar (tetri / 10), digitChar (tetri `mod` 10) ])

-- | Parses a canonical decimal GEL string (e.g. `"12"`, `"12.5"`, `"12.34"`) into bounded
-- | `Money` without floating-point arithmetic.
parseGel :: String -> Maybe Money
parseGel input = case String.split (Pattern ".") input of
  [ lariStr ] -> case parseNat maxLari (CodeUnits.toCharArray lariStr) of
    Nothing -> Nothing
    Just lari -> fromLari lari
  [ lariStr, tetriStr ] -> case parseNat maxLari (CodeUnits.toCharArray lariStr) of
    Nothing -> Nothing
    Just lari -> case parseTetriChars (CodeUnits.toCharArray tetriStr) of
      Nothing -> Nothing
      Just tetri -> fromTetri (lari * 100 + tetri)
  _ -> Nothing
