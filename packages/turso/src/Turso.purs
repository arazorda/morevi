-- | SQL for Turso, only in batches: statements that are sent in one request, where all of it happens
-- | or nothing.
module Turso
  ( Batch
  , Database
  , Read
  , Write
  , class IsValue
  , execute
  , executeReturning
  , module Turso.Violation
  , query
  , read
  , toValue
  , Value
  , write
  ) where

import Prelude

import Data.Array (drop, length, take)
import Data.Bifunctor (lmap)
import Data.Either (Either(..), either)
import Data.Maybe (Maybe, maybe)
import Data.Nullable (null)
import Effect.Aff (Aff, message, throwError, try)
import Effect.Exception (error)
import Foreign (Foreign, renderForeignError, unsafeToForeign)
import Turso.Server (Mode(..), send)
import Turso.Violation (Violation(..), violation)
import Yoga.JSON (class ReadForeign, E)
import Yoga.JSON as JSON

-- | The token is empty for a local server.
type Database = { url :: String, authToken :: String }

-- | Something to put in place of a `?`.
newtype Value = Value Foreign

class IsValue a where
  toValue :: a -> Value

instance IsValue Int where
  toValue = Value <<< unsafeToForeign

instance IsValue Number where
  toValue = Value <<< unsafeToForeign

instance IsValue String where
  toValue = Value <<< unsafeToForeign

instance IsValue a => IsValue (Maybe a) where
  toValue = maybe (Value (unsafeToForeign null)) toValue

-- | Whether a batch only reads. Turso doesn't look after that: it also writes if we say that we don't.
data Read

data Write

-- | Statements, one after another. Each sees what those before it did. They are all sent at once, so
-- | nothing in between can look at what came out, and this isn't a `Monad`.
newtype Batch :: Type -> Type -> Type
newtype Batch access a = Batch
  { statements :: Array { sql :: String, args :: Array Foreign }
  -- Gets as many results as there are statements.
  , results :: Array Result -> Either String a
  }

type Result = { rows :: Array Foreign, rowsAffected :: Int }

instance Functor (Batch access) where
  map f (Batch b) = Batch b { results = map f <<< b.results }

instance Apply (Batch access) where
  apply (Batch f) (Batch a) = Batch
    { statements: f.statements <> a.statements
    , results: \all -> f.results (take first all) <*> a.results (drop first all)
    }
    where
    first = length f.statements

instance Applicative (Batch access) where
  pure a = Batch { statements: [], results: \_ -> Right a }

-- | A `SELECT`. The fields of a row are its columns.
query :: forall access row. ReadForeign row => String -> Array Value -> Batch access (Array row)
query sql values = statement sql values \{ rows } -> decoded sql (JSON.read (unsafeToForeign rows))

-- | Any other statement. Says how many rows it touched.
execute :: String -> Array Value -> Batch Write Int
execute sql values = statement sql values (Right <<< _.rowsAffected)

-- | A write statement with `RETURNING` (e.g. `UPDATE ... RETURNING *` or `INSERT ... RETURNING *`).
-- | Typed as `Write` so it cannot be passed to `read`, while decoding the returned rows.
executeReturning :: forall row. ReadForeign row => String -> Array Value -> Batch Write (Array row)
executeReturning sql values = statement sql values \{ rows } -> decoded sql (JSON.read (unsafeToForeign rows))

statement :: forall access a. String -> Array Value -> (Result -> Either String a) -> Batch access a
statement sql values result = Batch
  { statements: [ { sql, args: map (\(Value v) -> v) values } ]
  , results: case _ of
      [ one ] -> result one
      _ -> Left ("no result for: " <> sql)
  }

-- | All of these see the same state.
read :: forall a. Database -> Batch Read a -> Aff a
read database batch = run Read database batch

-- | Nothing happens if a statement breaks a constraint. If this throws because no answer came, it may
-- | have happened or not.
write :: forall a. Database -> Batch Write a -> Aff (Either Violation a)
write database batch = try (run Immediate database batch) >>= case _ of
  Right a -> pure (Right a)
  Left e -> maybe (throwError e) (pure <<< Left) (violation (message e))

run :: forall access a. Mode -> Database -> Batch access a -> Aff a
run mode database (Batch { statements, results }) = do
  answer <- send database mode statements
  either (throwError <<< error) pure (results =<< decoded "a batch" (JSON.read answer))

decoded :: forall a. String -> E a -> Either String a
decoded what = lmap \errors -> what <> " gave something else: " <> show (map renderForeignError errors)
