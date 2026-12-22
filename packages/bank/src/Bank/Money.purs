-- | Exact GEL amounts in integer tetri, formatted and parsed without floating-point arithmetic.
module Bank.Money
  ( Tetri(..)
  , formatLari
  , parseLari
  ) where

import Prelude

import Data.Array (foldM)
import Data.Either (Either(..))
import Data.Enum (fromEnum)
import Data.Newtype (class Newtype)
import Data.String (Pattern(..), split)
import Data.String.CodeUnits (toCharArray)

-- | Currency amount in tetri (1 GEL = 100 tetri).
newtype Tetri = Tetri Int

derive instance Newtype Tetri _
derive newtype instance Eq Tetri
derive newtype instance Ord Tetri
derive newtype instance Show Tetri

-- | Formats integer tetri as an exact two-decimal GEL string (e.g., `Tetri 1234` -> `"12.34"`).
formatLari :: Tetri -> String
formatLari (Tetri n) = case unit of
  _
    | n == bottom -> "-21474836.48"
    | n < 0 -> "-" <> formatNonNegative (-n)
    | otherwise -> formatNonNegative n
  where
  formatNonNegative k =
    let
      lari = k / 100
      tetri = k `mod` 100
      pad = if tetri < 10 then "0" else ""
    in
      show lari <> "." <> pad <> show tetri

-- | Parses a non-negative decimal GEL string (with 0, 1, or 2 fractional digits) into exact tetri.
parseLari :: String -> Either String Tetri
parseLari raw = case split (Pattern ".") raw of
  [ wholeStr ] -> do
    whole <- parseWhole wholeStr
    combine whole 0
  [ wholeStr, fracStr ] -> do
    whole <- parseWhole wholeStr
    frac <- parseFraction fracStr
    combine whole frac
  _ -> Left ("invalid GEL amount: " <> show raw)
  where
  maxWhole = 21474836
  maxWholeBeforeLastDigit = 2147483
  maxLastWholeDigit = 6
  maxTetriAtMaxWhole = 47

  parseWhole str = case toCharArray str of
    [] -> Left ("invalid GEL amount: " <> show raw)
    chars -> foldM step 0 chars
    where
    step acc ch = do
      d <- parseDigit ch
      if acc > maxWholeBeforeLastDigit || (acc == maxWholeBeforeLastDigit && d > maxLastWholeDigit) then
        Left ("GEL amount out of range: " <> show raw)
      else
        Right (acc * 10 + d)

  parseFraction str = case toCharArray str of
    [ c1 ] -> (\d1 -> d1 * 10) <$> parseDigit c1
    [ c1, c2 ] -> (\d1 d2 -> d1 * 10 + d2) <$> parseDigit c1 <*> parseDigit c2
    _ -> Left ("invalid fractional GEL amount: " <> show raw)

  combine whole frac
    | whole == maxWhole && frac > maxTetriAtMaxWhole =
        Left ("GEL amount out of range: " <> show raw)
    | otherwise = Right (Tetri (whole * 100 + frac))

  parseDigit ch =
    let
      code = fromEnum ch
    in
      if code >= 48 && code <= 57 then
        Right (code - 48)
      else
        Left ("invalid GEL amount: " <> show raw)
