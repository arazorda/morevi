module Morevi.Money.Proofs where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Data.String.Common as String
import Data.String.Pattern (Pattern(..))
import Morevi.Money (Money(..), formatGel, free, isValid, maxLari, maxTetri, parseGel, toTetri)
import Morevi.Money as Money
import Morevi.Money.Internal (charDigit, digitChar, formatNatChars, parseNat, parseNatFrom, parseTetriChars)
import Proof (Theorem, by, holds, qed, theorem, (===), (==>))

addMaybe :: Maybe Money -> Maybe Money -> Maybe Money
addMaybe ma mb = case ma, mb of
  Just a, Just b -> Money.add a b
  _, _ -> Nothing

addCommutative :: Money -> Money -> Theorem
addCommutative a b = theorem (Money.add a b === Money.add b a) case a, b of
  Money _, Money _ -> qed

addAssociativeJust :: Money -> Money -> Money -> Money -> Theorem
addAssociativeJust a b c ab =
  theorem
    ( Money.add a b === Just ab
        ==>
          ( Money.add ab c
              === case Money.add b c of
                Nothing -> Nothing
                Just bc -> Money.add a bc
          )
    )
    case a, b, c, ab of
      Money _, Money _, Money _, Money _ -> qed

addOverflowRight :: Money -> Money -> Money -> Money -> Theorem
addOverflowRight a b c bc =
  theorem
    ( Money.add a b === Nothing
        ==> Money.add b c
        === Just bc
        ==> (Money.add a bc === Nothing)
    )
    case a, b, c, bc of
      Money _, Money _, Money _, Money _ -> qed

addZeroLeft :: Money -> Theorem
addZeroLeft m = theorem (holds (isValid m) ==> (Money.add free m === Just (Money (toTetri m + 0)))) case m of
  Money _ -> qed

addZeroRight :: Money -> Theorem
addZeroRight m = theorem (holds (isValid m) ==> (Money.add m free === Just (Money (toTetri m + 0)))) case m of
  Money _ -> qed

addValidResult :: Money -> Money -> Money -> Theorem
addValidResult a b c =
  theorem (Money.add a b === Just c ==> holds (isValid c)) case a, b, c of
    Money _, Money _, Money _ -> qed

addMatchesInt :: Money -> Money -> Money -> Theorem
addMatchesInt a b c =
  theorem (Money.add a b === Just c ==> (toTetri c === toTetri a + toTetri b)) case a, b, c of
    Money _, Money _, Money _ -> qed

multiplyValidResult :: Money -> Int -> Money -> Theorem
multiplyValidResult price qty total =
  theorem (Money.multiply price qty === Just total ==> holds (isValid total)) case price, total of
    Money _, Money _ -> qed

multiplyMatchesInt :: Money -> Int -> Money -> Theorem
multiplyMatchesInt price qty total =
  theorem (Money.multiply price qty === Just total ==> (toTetri total === toTetri price * qty))
    case price, total of
      Money _, Money _ -> qed

sumValidResult :: Array Money -> Money -> Theorem
sumValidResult xs total =
  theorem (Money.sum xs === Just total ==> holds (isValid total)) case Array.uncons xs of
    Nothing -> qed
    Just { head, tail } -> case Money.sum tail of
      Nothing -> qed
      Just rest -> by [ addValidResult head rest total ]

sumSnocFree :: Array Money -> Theorem
sumSnocFree xs =
  theorem (Money.sum (Array.snoc xs free) === Money.sum xs)
    case Array.uncons xs of
      Nothing -> qed
      Just { tail } -> by [ sumSnocFree tail ]

sumAppendNothingRight :: Array Money -> Array Money -> Theorem
sumAppendNothingRight xs ys =
  theorem
    (Money.sum ys === Nothing ==> (Money.sum (xs <> ys) === Nothing))
    case Array.uncons xs of
      Nothing -> qed
      Just { tail } -> by [ sumAppendNothingRight tail ys ]

-- | Helper lemmas for the `parseGel (formatGel m) === Just (Money (toTetri m + 0))` round-trip theorem.

charDigitRoundTrip :: Int -> Theorem
charDigitRoundTrip d =
  theorem (holds (d >= 0 && d < 10) ==> (charDigit (digitChar d) === Just (d + 0))) qed

digitCharNotDot :: Int -> Theorem
digitCharNotDot d =
  theorem (holds (d >= 0 && d < 10) ==> holds (digitChar d /= '.')) qed

noDotIn :: Array Char -> Boolean
noDotIn cs = case Array.uncons cs of
  Nothing -> true
  Just { head, tail } -> head /= '.' && noDotIn tail

noDotAppend :: Array Char -> Array Char -> Theorem
noDotAppend xs ys = theorem (noDotIn (xs <> ys) === (noDotIn xs && noDotIn ys))
  case Array.uncons xs of
    Nothing -> qed
    Just { tail } -> by [ noDotAppend tail ys ]

formatNatCharsNoDot :: Int -> Theorem
formatNatCharsNoDot n =
  theorem (holds (n >= 0) ==> holds (noDotIn (formatNatChars n)))
    case n < 10 of
      true -> by [ digitCharNotDot n ]
      false -> by
        [ formatNatCharsNoDot (n / 10)
        , digitCharNotDot (n `mod` 10)
        , noDotAppend (formatNatChars (n / 10)) [ digitChar (n `mod` 10) ]
        ]

splitDotNone :: Array Char -> Theorem
splitDotNone ys =
  theorem
    (holds (noDotIn ys) ==> (String.split (Pattern ".") (CodeUnits.fromCharArray ys) === [ CodeUnits.fromCharArray ys ]))
    case Array.uncons ys of
      Nothing -> qed
      Just { tail } -> by [ splitDotNone tail ]

splitDotJoined :: Array Char -> Array Char -> Theorem
splitDotJoined xs ys =
  theorem
    ( holds (noDotIn xs)
        ==> holds (noDotIn ys)
        ==> (String.split (Pattern ".") (CodeUnits.fromCharArray (xs <> [ '.' ] <> ys)) === [ CodeUnits.fromCharArray xs, CodeUnits.fromCharArray ys ])
    )
    case Array.uncons xs of
      Nothing -> by [ splitDotNone ys ]
      Just { tail } -> by [ splitDotJoined tail ys ]

parseNatFromAppend :: Array Char -> Array Char -> Int -> Int -> Theorem
parseNatFromAppend xs ys limit acc =
  theorem
    ( parseNatFrom (xs <> ys) limit acc
        === case parseNatFrom xs limit acc of
          Nothing -> Nothing
          Just mid -> parseNatFrom ys limit mid
    )
    case Array.uncons xs of
      Nothing -> qed
      Just { head, tail } -> case charDigit head of
        Nothing -> qed
        Just d -> case acc < 0 || acc > limit of
          true -> qed
          false -> case acc * 10 + d > limit of
            true -> qed
            false -> by [ parseNatFromAppend tail ys limit (acc * 10 + d) ]

parseNatFromSingle :: Int -> Int -> Theorem
parseNatFromSingle acc d =
  theorem
    ( holds (acc >= 0 && acc <= maxLari && d >= 0 && d < 10 && acc * 10 + d <= maxLari)
        ==> (parseNatFrom [ digitChar d ] maxLari acc === Just (acc * 10 + d))
    )
    (by [ charDigitRoundTrip d ])

divModTen :: Int -> Theorem
divModTen n =
  theorem
    (holds (n >= 0 && n <= maxLari) ==> ((n / 10) * 10 + (n `mod` 10) === n + 0))
    qed

divModTenBounds :: Int -> Theorem
divModTenBounds n =
  theorem
    ( holds (n >= 10 && n <= maxLari)
        ==> holds (n / 10 >= 0 && n / 10 <= maxLari && n `mod` 10 >= 0 && n `mod` 10 < 10)
    )
    qed

parseNatAppend :: Array Char -> Array Char -> Int -> Int -> Theorem
parseNatAppend xs ys limit m =
  theorem
    (parseNat limit xs === Just m ==> (parseNat limit (xs <> ys) === parseNatFrom ys limit m))
    case Array.uncons xs of
      Nothing -> qed
      Just { head, tail } -> case charDigit head of
        Nothing -> qed
        Just d -> case d > limit of
          true -> qed
          false -> by [ parseNatFromAppend tail ys limit d ]

mulTenNormalized :: Int -> Theorem
mulTenNormalized x =
  theorem
    (holds (x >= 0 && x <= maxLari) ==> ((x + 0) * 10 === x * 10))
    qed

mulHundredNormalized :: Int -> Theorem
mulHundredNormalized x =
  theorem
    (holds (x >= 0 && x <= maxLari) ==> ((x + 0) * 100 === x * 100))
    qed

addZeroInRange :: Int -> Theorem
addZeroInRange x =
  theorem
    (holds (x >= 0 && x <= maxLari) ==> holds (x + 0 >= 0 && x + 0 <= maxLari))
    qed

fromTetriNormalized :: Int -> Theorem
fromTetriNormalized t =
  theorem
    (holds (t >= 0 && t <= maxTetri) ==> (Money.fromTetri (t + 0) === Just (Money (t + 0))))
    qed

parseNatFormat :: Int -> Theorem
parseNatFormat n =
  theorem
    (holds (n >= 0 && n <= maxLari) ==> (parseNat maxLari (formatNatChars n) === Just (n + 0)))
    case n < 10 of
      true -> by [ charDigitRoundTrip n, addZeroInRange n ]
      false -> by
        [ parseNatFormat (n / 10)
        , divModTen n
        , divModTenBounds n
        , addZeroInRange n
        , addZeroInRange (n / 10)
        , mulTenNormalized (n / 10)
        , parseNatAppend (formatNatChars (n / 10)) [ digitChar (n `mod` 10) ] maxLari (n / 10 + 0)
        , parseNatFromSingle (n / 10 + 0) (n `mod` 10)
        ]

parseTetriTwoDigits :: Int -> Int -> Theorem
parseTetriTwoDigits d1 d2 =
  theorem
    ( holds (d1 >= 0 && d1 < 10 && d2 >= 0 && d2 < 10)
        ==> (parseTetriChars [ digitChar d1, digitChar d2 ] === Just (d1 * 10 + d2))
    )
    case charDigit (digitChar d1) of
      Nothing -> by [ charDigitRoundTrip d1 ]
      Just _ -> case charDigit (digitChar d2) of
        Nothing -> by [ charDigitRoundTrip d2 ]
        Just _ -> by [ charDigitRoundTrip d1, charDigitRoundTrip d2, mulTenNormalized d1 ]

divModHundred :: Int -> Theorem
divModHundred t =
  theorem
    ( holds (t >= 0 && t <= maxTetri)
        ==> ((t / 100) * 100 + (((t `mod` 100) / 10) * 10 + ((t `mod` 100) `mod` 10)) === t + 0)
    )
    qed

divModHundredBounds :: Int -> Theorem
divModHundredBounds t =
  theorem
    ( holds (t >= 0 && t <= maxTetri)
        ==> holds
          ( t / 100 >= 0
              && t / 100 <= maxLari
              && (t `mod` 100) / 10 >= 0
              && (t `mod` 100) / 10 < 10
              && (t `mod` 100) `mod` 10 >= 0
              && (t `mod` 100) `mod` 10 < 10
          )
    )
    qed

-- | Reading a price back from how we print it gives the same price, for every valid `Money`.
formatParseRoundTrip :: Money -> Theorem
formatParseRoundTrip m =
  theorem (holds (isValid m) ==> (parseGel (formatGel m) === Just (Money (toTetri m + 0))))
    case m of
      Money t ->
        let
          lari = t / 100
          tetri = t `mod` 100
          tens = tetri / 10
          ones = tetri `mod` 10
        in
          by
            [ divModHundred t
            , divModHundredBounds t
            , mulHundredNormalized lari
            , fromTetriNormalized t
            , formatNatCharsNoDot lari
            , digitCharNotDot tens
            , digitCharNotDot ones
            , splitDotJoined (formatNatChars lari) [ digitChar tens, digitChar ones ]
            , parseNatFormat lari
            , parseTetriTwoDigits tens ones
            ]

-- | Concrete formatting and parsing sanity checks, including invalid inputs and boundaries.
gelExamples :: Boolean
gelExamples =
  formatGel free == "0.00"
    && formatGel (Money 5) == "0.05"
    && formatGel (Money 50) == "0.50"
    && formatGel (Money 1234) == "12.34"
    && formatGel Money.maxMoney == "1000000.00"
    && parseGel "0" == Just free
    && parseGel "12" == Just (Money 1200)
    && parseGel "12.5" == Just (Money 1250)
    && parseGel "12.34" == Just (Money 1234)
    && parseGel "" == Nothing
    && parseGel "-1.00" == Nothing
    && parseGel "12." == Nothing
    && parseGel ".50" == Nothing
    && parseGel "12.345" == Nothing
    && parseGel "1000000.01" == Nothing

gelExamplesHold :: Theorem
gelExamplesHold = theorem (holds gelExamples) qed
