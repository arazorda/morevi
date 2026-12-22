-- | Internal digit formatting and parsing helpers for exact GEL amounts.
-- | Pure integer div/mod only, with zero floating-point arithmetic.
module Morevi.Money.Internal
  ( charDigit
  , digitChar
  , formatNatChars
  , parseNat
  , parseNatFrom
  , parseTetriChars
  ) where

import Prelude

import Data.Array as Array
import Data.Char as Char
import Data.Maybe (Maybe(..))

digitChar :: Int -> Char
digitChar = case _ of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  _ -> '9'

charDigit :: Char -> Maybe Int
charDigit c =
  let
    code = Char.toCharCode c
  in
    if code >= 48 && code <= 57 then Just (code - 48) else Nothing

-- | Formats a non-negative integer as base-10 ASCII digit characters.
formatNatChars :: Int -> Array Char
formatNatChars n
  | n < 10 = [ digitChar n ]
  | otherwise = Array.snoc (formatNatChars (n / 10)) (digitChar (n `mod` 10))

-- | Parses ASCII digits into a bounded non-negative integer without 32-bit overflow.
-- | Assumes `limit <= 200000000` so `acc * 10 + 9` never wraps `Int`.
parseNatFrom :: Array Char -> Int -> Int -> Maybe Int
parseNatFrom chars limit acc = case Array.uncons chars of
  Nothing -> Just acc
  Just { head, tail } -> case charDigit head of
    Nothing -> Nothing
    Just d ->
      if acc < 0 || acc > limit then Nothing
      else
        let
          next = acc * 10 + d
        in
          if next > limit then Nothing
          else parseNatFrom tail limit next

-- | Parses a non-empty array of ASCII digits up to `limit`.
parseNat :: Int -> Array Char -> Maybe Int
parseNat limit chars = case Array.uncons chars of
  Nothing -> Nothing
  Just { head, tail } -> case charDigit head of
    Nothing -> Nothing
    Just d ->
      if d > limit then Nothing
      else parseNatFrom tail limit d

-- | Parses 1 or 2 fractional tetri digits (e.g. "5" -> 50, "05" -> 5, "34" -> 34).
parseTetriChars :: Array Char -> Maybe Int
parseTetriChars chars = case Array.uncons chars of
  Nothing -> Nothing
  Just { head: c1, tail: rest1 } -> case charDigit c1 of
    Nothing -> Nothing
    Just d1 -> case Array.uncons rest1 of
      Nothing -> Just (d1 * 10)
      Just { head: c2, tail: rest2 } -> case charDigit c2 of
        Nothing -> Nothing
        Just d2 -> case Array.uncons rest2 of
          Nothing -> Just (d1 * 10 + d2)
          Just _ -> Nothing
