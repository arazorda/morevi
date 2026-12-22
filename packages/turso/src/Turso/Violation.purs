module Turso.Violation (Violation(..), violation) where

import Prelude

import Control.Alt ((<|>))
import Data.Array (last)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains, split)

-- | The constraint that the first failing statement broke, as SQLite calls it: a `CHECK` by the name
-- | after `CONSTRAINT`, and a unique column by its table and name, such as `orders.id`. For a foreign
-- | key it doesn't say which one.
data Violation = Check String | Unique String | ForeignKey

derive instance Eq Violation

instance Show Violation where
  show = case _ of
    Check name -> "(Check " <> show name <> ")"
    Unique name -> "(Unique " <> show name <> ")"
    ForeignKey -> "ForeignKey"

-- | What an error message says. Others, such as for `NOT NULL`, are mistakes in our SQL.
violation :: String -> Maybe Violation
violation message =
  Check <$> after "CHECK constraint failed: "
    <|> Unique <$> after "UNIQUE constraint failed: "
    <|> if contains (Pattern "FOREIGN KEY constraint failed") message then Just ForeignKey else Nothing
  where
  after start
    | contains (Pattern start) message = last (split (Pattern start) message)
    | otherwise = Nothing
