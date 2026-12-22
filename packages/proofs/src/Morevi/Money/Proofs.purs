module Morevi.Money.Proofs where

import Prelude

import Morevi.Money (Money(..), free)
import Proof (Theorem, qed, theorem, (===))

freeAddsNothing :: Money -> Theorem
freeAddsNothing money = theorem (money <> free === money) case money of
  Money _ -> qed

-- | It doesn't matter in which order the lines of an order are added up.
anyOrder :: Money -> Money -> Theorem
anyOrder a b = theorem (a <> b === b <> a) case a, b of
  Money _, Money _ -> qed
