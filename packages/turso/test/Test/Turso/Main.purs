-- | Runs in the database that `scripts/test` starts, or in any other that the environment names.
module Test.Turso.Main where

import Prelude

import Control.Parallel (parTraverse)
import Data.Array (filter, length, (..))
import Data.Either (Either(..), isLeft)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable (sequence)
import Effect (Effect)
import Effect.Aff (Aff, throwError, try)
import Effect.Exception (error)
import Node.Process (lookupEnv)
import Test.Spec (Spec, before_, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Test.Turso.Import as Import
import Test.Turso.Shop as Shop
import Test.Turso.WpImport as WpImport
import Turso (Batch, Database, Violation(..), Write, execute, query, read, toValue, violation, write)

main :: Effect Unit
main = lookupEnv "TURSO_DATABASE_URL" >>= case _ of
  Nothing -> throwError (error "TURSO_DATABASE_URL is missing")
  Just url -> do
    authToken <- fromMaybe "" <$> lookupEnv "TURSO_AUTH_TOKEN"
    runSpecAndExitProcess [ consoleReporter ] (spec { url, authToken })

spec :: Database -> Spec Unit
spec db = do
  describe "violation" do
    it "ignores other errors" do
      violation "SQLite error: NOT NULL constraint failed: t.n" `shouldEqual` Nothing

  before_ (reset db) $ describe "batches" do
    it "sell the last copy once" do
      bought <- parTraverse (\n -> write db (buy (show n) 1)) (1 .. 20)
      length (filter (_ == Right 1) bought) `shouldEqual` 1
      length (filter (_ == Left (Check "test_in_stock")) bought) `shouldEqual` 19
      left <- read db ({ lines: _, items: _ } <$> lines <*> items)
      map _.stock left.items `shouldEqual` [ 0, 5 ]
      length left.lines `shouldEqual` 1

    it "name the constraint of the first statement that fails" do
      write db (buy "a" 1) >>= shouldEqual (Right 1)
      -- The copy is gone too, but the order comes first.
      write db (buy "a" 1) >>= shouldEqual (Left (Unique "test_line.id"))
      write db (buy "b" 7) >>= shouldEqual (Left ForeignKey)

    it "say how many rows each statement touched" do
      touched <- write db ado
        all <- execute "UPDATE test_item SET stock = stock + 1" []
        none <- execute "UPDATE test_item SET stock = 0 WHERE id = ?" [ toValue 7 ]
        seen <- items
        in { all, none, seen: map _.stock seen }
      touched `shouldEqual` Right { all: 2, none: 0, seen: [ 2, 6 ] }

    it "keep what values are" do
      found <- read db $ query "SELECT typeof(?1) AS kind, ?1 / 2 AS half, ?2 AS text, ?3 AS missing, ?4 AS something"
        [ toValue 3, toValue "ფირფიტა '; --", toValue (Nothing :: Maybe Int), toValue (Just 1) ]
      found `shouldEqual` [ { kind: "integer", half: 1, text: "ფირფიტა '; --", missing: Nothing :: Maybe String, something: Just 1 } ]

    it "keep millisecond timestamps as integers in STRICT tables" do
      let ms = 1766427220000.0
      written <- write db ado
        _ <- execute "INSERT INTO test_time VALUES (?)" [ toValue ms ]
        rows <- query "SELECT typeof(at) AS kind, at FROM test_time" []
        in rows
      written `shouldEqual` Right [ { kind: "integer", at: ms } ]

    it "fail for rows that aren't as expected" do
      wrong <- try (read db (query "SELECT 'one' AS n" [])) :: Aff (Either _ (Array { n :: Int }))
      void wrong `shouldSatisfy` isLeft

    it "throw for mistakes in the SQL" do
      wrong <- try (write db (execute "INSERT INTO test_item VALUES (3, NULL)" []))
      void wrong `shouldSatisfy` isLeft

    it "throw if there is no answer" do
      wrong <- try (write db { url = "http://127.0.0.1:1" } (execute "SELECT 1" []))
      void wrong `shouldSatisfy` isLeft

  Shop.spec db
  Import.spec db
  WpImport.spec db

items :: forall access. Batch access (Array { id :: Int, stock :: Int })
items = query "SELECT id, stock FROM test_item ORDER BY id" []

lines :: forall access. Batch access (Array { id :: String })
lines = query "SELECT id FROM test_line" []

buy :: String -> Int -> Batch Write Int
buy id item = execute "INSERT INTO test_line VALUES (?, ?)" [ toValue id, toValue item ]
  *> execute "UPDATE test_item SET stock = stock - 1 WHERE id = ?" [ toValue item ]

reset :: Database -> Aff Unit
reset db = write db setup >>= case _ of
  Left broken -> throwError (error (show broken))
  Right _ -> pure unit
  where
  setup = sequence $ map (flip execute [])
    [ "DROP TABLE IF EXISTS test_line"
    , "DROP TABLE IF EXISTS test_item"
    , "DROP TABLE IF EXISTS test_time"
    , "CREATE TABLE test_item (id INTEGER PRIMARY KEY, stock INTEGER NOT NULL CONSTRAINT test_in_stock CHECK (stock >= 0)) STRICT"
    , "CREATE TABLE test_line (id TEXT PRIMARY KEY, item INTEGER NOT NULL REFERENCES test_item (id)) STRICT"
    , "CREATE TABLE test_time (at INTEGER NOT NULL) STRICT"
    , "INSERT INTO test_item VALUES (1, 1), (2, 5)"
    ]
