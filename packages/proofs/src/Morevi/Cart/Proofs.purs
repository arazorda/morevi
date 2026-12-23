module Morevi.Cart.Proofs where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Morevi.Cart (CartLine, lineTotal, linesTotal, orderTotal)
import Morevi.Fulfilment (Fulfilment(..), fulfilmentCost)
import Morevi.Money (Money(..), isValid, toTetri)
import Morevi.Money as Money
import Morevi.Money.Proofs (addAssociativeJust, addMatchesInt, addMaybe, addOverflowRight, addValidResult, addZeroRight, multiplyMatchesInt, sumSnocFree)
import Proof (Theorem, by, holds, qed, theorem, (===), (==>))

-- | Exact integer sum of `unitPrice * quantity` over all lines (reference specification).
rawLinesTotal :: Array CartLine -> Int
rawLinesTotal lines = case Array.uncons lines of
  Nothing -> 0
  Just { head, tail } -> toTetri head.unitPrice * head.quantity + rawLinesTotal tail

-- | Collects individual line totals so we can relate `orderTotal` to `Money.sum`.
mapLineTotals :: Array CartLine -> Maybe (Array Money)
mapLineTotals lines = case Array.uncons lines of
  Nothing -> Just []
  Just { head, tail } -> case lineTotal head of
    Nothing -> Nothing
    Just lt -> case mapLineTotals tail of
      Nothing -> Nothing
      Just rest -> Just (Array.cons lt rest)

linesTotalValid :: Array CartLine -> Money -> Theorem
linesTotalValid lines subtotal =
  theorem (linesTotal lines === Just subtotal ==> holds (isValid subtotal))
    case Array.uncons lines of
      Nothing -> qed
      Just { head, tail } -> case lineTotal head of
        Nothing -> qed
        Just lt -> case linesTotal tail of
          Nothing -> qed
          Just rest -> by [ addValidResult lt rest subtotal ]

orderTotalValid :: Array CartLine -> Fulfilment -> Money -> Theorem
orderTotalValid lines fulfilment total =
  theorem (orderTotal lines fulfilment === Just total ==> holds (isValid total))
    case linesTotal lines of
      Nothing -> qed
      Just subtotal -> by [ addValidResult subtotal (fulfilmentCost fulfilment) total ]

-- | An order's total is the checked sum of its lines and its fulfilment.
orderTotalIsLinesPlusFulfilment :: Array CartLine -> Fulfilment -> Money -> Theorem
orderTotalIsLinesPlusFulfilment lines fulfilment subtotal =
  theorem
    (linesTotal lines === Just subtotal ==> (orderTotal lines fulfilment === Money.add subtotal (fulfilmentCost fulfilment)))
    qed

linesTotalNormalized :: Array CartLine -> Money -> Theorem
linesTotalNormalized lines subtotal =
  theorem (linesTotal lines === Just subtotal ==> (Money (toTetri subtotal + 0) === subtotal))
    case Array.uncons lines of
      Nothing -> qed
      Just { head, tail } -> case lineTotal head of
        Nothing -> qed
        Just lt -> case linesTotal tail of
          Nothing -> qed
          Just rest -> case Money.add lt rest of
            Nothing -> qed
            Just _ -> qed

-- | For pickup, fulfilment costs nothing, so the order total equals the lines total.
orderTotalPickupEqualsLines :: Array CartLine -> Theorem
orderTotalPickupEqualsLines lines =
  theorem (orderTotal lines Pickup === linesTotal lines)
    case linesTotal lines of
      Nothing -> qed
      Just subtotal -> by [ linesTotalValid lines subtotal, linesTotalNormalized lines subtotal, addZeroRight subtotal ]

linesTotalMatchesInt :: Array CartLine -> Money -> Theorem
linesTotalMatchesInt lines subtotal =
  theorem (linesTotal lines === Just subtotal ==> (toTetri subtotal === rawLinesTotal lines))
    case Array.uncons lines of
      Nothing -> qed
      Just { head, tail } -> case lineTotal head of
        Nothing -> qed
        Just lt -> case linesTotal tail of
          Nothing -> qed
          Just rest -> by
            [ linesTotalMatchesInt tail rest
            , multiplyMatchesInt head.unitPrice head.quantity lt
            , addMatchesInt lt rest subtotal
            ]

-- | Whenever `orderTotal` succeeds, it equals the exact integer sum of all lines plus
-- | fulfilment cost with zero 32-bit wraparound.
orderTotalMatchesExactSum :: Array CartLine -> Fulfilment -> Money -> Theorem
orderTotalMatchesExactSum lines fulfilment total =
  theorem
    (orderTotal lines fulfilment === Just total ==> (toTetri total === rawLinesTotal lines + toTetri (fulfilmentCost fulfilment)))
    case linesTotal lines of
      Nothing -> qed
      Just subtotal -> by
        [ linesTotalMatchesInt lines subtotal
        , addMatchesInt subtotal (fulfilmentCost fulfilment) total
        ]

linesTotalMatchesMoneySum :: Array CartLine -> Array Money -> Theorem
linesTotalMatchesMoneySum lines totals =
  theorem (mapLineTotals lines === Just totals ==> (linesTotal lines === Money.sum totals))
    case Array.uncons lines of
      Nothing -> qed
      Just { head, tail } -> case lineTotal head of
        Nothing -> qed
        Just _ -> case mapLineTotals tail of
          Nothing -> qed
          Just restTotals -> by [ linesTotalMatchesMoneySum tail restTotals ]

-- | An order's total equals `Money.sum` of its line totals with its fulfilment cost appended.
orderTotalMatchesMoneySum :: Array CartLine -> Fulfilment -> Array Money -> Theorem
orderTotalMatchesMoneySum lines fulfilment totals =
  theorem
    (mapLineTotals lines === Just totals ==> (orderTotal lines fulfilment === Money.sum (Array.snoc totals (fulfilmentCost fulfilment))))
    case fulfilment of
      Pickup -> by
        [ orderTotalPickupEqualsLines lines
        , linesTotalMatchesMoneySum lines totals
        , sumSnocFree totals
        ]

orderTotalCons :: CartLine -> Array CartLine -> Fulfilment -> Theorem
orderTotalCons line lines fulfilment =
  theorem
    ( orderTotal (Array.cons line lines) fulfilment
        === addMaybe (lineTotal line) (orderTotal lines fulfilment)
    )
    case lineTotal line of
      Nothing -> qed
      Just lt -> case linesTotal lines of
        Nothing -> qed
        Just sub -> case Money.add lt sub of
          Just combined -> by [ addAssociativeJust lt sub (fulfilmentCost fulfilment) combined ]
          Nothing -> case Money.add sub (fulfilmentCost fulfilment) of
            Nothing -> qed
            Just rest -> by [ addOverflowRight lt sub (fulfilmentCost fulfilment) rest ]
