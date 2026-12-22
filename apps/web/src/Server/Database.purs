-- | Server-only Turso queries and Phase 0b verification checks.
-- | Because this module is under `Server.*`, the Vite plugin refuses to bundle it into the browser.
module Server.Database
  ( RecordSummary
  , RecordDetail
  , TursoVerification
  , TursoReadStatus
  , CronRunRow
  , getDatabase
  , ensureSkeletonSchema
  , listRecords
  , findRecordBySlug
  , searchRecordsFts
  , runTursoVerification
  , readTursoStatus
  , recordCronRun
  , listRecentCronRuns
  ) where

import Prelude

import Data.Array (any, head, length)
import Data.Either (Either(..))
import Data.Maybe (Maybe, fromMaybe)
import Data.Traversable (sequence)
import Effect.Aff (Aff, throwError)
import Effect.Exception (error)
import TanStack.Start (ServerM, getServerEnv, requireServerEnv)
import Turso (Database, Violation(..), execute, query, read, toValue, write)

type RecordSummary =
  { slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , priceTetri :: Int
  , stock :: Int
  }

type RecordDetail =
  { slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , priceTetri :: Int
  , stock :: Int
  , descriptionKa :: String
  , descriptionEn :: String
  }

type TursoVerification =
  { foreignKeysPragma :: Int
  , foreignKeyEnforced :: Boolean
  , ftsDiacriticsMatched :: Boolean
  , ftsGeorgianMatched :: Boolean
  , seededCount :: Int
  , ok :: Boolean
  }

type TursoReadStatus =
  { foreignKeysPragma :: Int
  , recordCount :: Int
  , ftsMatchesBjork :: Boolean
  , ftsMatchesGeorgian :: Boolean
  }

type CronRunRow =
  { id :: Int
  , note :: String
  }

getDatabase :: ServerM Database
getDatabase = do
  eUrl <- requireServerEnv "TURSO_DATABASE_URL"
  url <- case eUrl of
    Right u -> pure u
    Left msg -> throwError (error msg)
  authToken <- fromMaybe "" <$> getServerEnv "TURSO_AUTH_TOKEN"
  pure { url, authToken }

-- | Idempotent schema creation and sample catalogue seed for the Phase 0b skeleton.
ensureSkeletonSchema :: Database -> Aff Unit
ensureSkeletonSchema db = do
  res <- write db $ sequence $ map (flip execute [])
    [ """CREATE TABLE IF NOT EXISTS skeleton_records (
        slug TEXT PRIMARY KEY,
        artist TEXT NOT NULL,
        title TEXT NOT NULL,
        label TEXT NOT NULL,
        price_tetri INTEGER NOT NULL CHECK (price_tetri >= 0),
        stock INTEGER NOT NULL CHECK (stock >= 0),
        description_ka TEXT NOT NULL,
        description_en TEXT NOT NULL
      ) STRICT"""
    , """CREATE VIRTUAL TABLE IF NOT EXISTS skeleton_records_fts USING fts5(
        slug UNINDEXED,
        artist,
        title,
        label,
        tokenize='unicode61 remove_diacritics 2'
      )"""
    , """CREATE TABLE IF NOT EXISTS skeleton_cron_runs (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        note TEXT NOT NULL
      ) STRICT"""
    , """INSERT OR IGNORE INTO skeleton_records
        (slug, artist, title, label, price_tetri, stock, description_ka, description_en)
        VALUES
        ('bjork-homogenic', 'Björk', 'Homogenic', 'One Little Indian', 12500, 2,
         '1997 წლის ისლანდიური ელექტრონიკის კლასიკა 180გ ვინილზე.',
         '1997 Icelandic electronic classic on 180g vinyl.'),
        ('georgian-vinyl-demo', 'ანსამბლი ორერა', 'ქართული ფირფიტა', 'მელოდია', 9500, 1,
         'ქართული სტუდიური ჩანაწერი FTS5 და ორენოვანი როუტინგის შესამოწმებლად.',
         'Georgian studio pressing for verifying FTS5 search and bilingual routing.')"""
    , "DELETE FROM skeleton_records_fts"
    , """INSERT INTO skeleton_records_fts (slug, artist, title, label)
        SELECT slug, artist, title, label FROM skeleton_records"""
    ]
  case res of
    Left v -> throwError (error ("Failed to initialize skeleton schema: " <> show v))
    Right _ -> pure unit

listRecords :: Database -> Aff (Array RecordSummary)
listRecords db = read db $ query
  """SELECT slug, artist, title, label, price_tetri AS priceTetri, stock
     FROM skeleton_records
     ORDER BY slug"""
  []

findRecordBySlug :: Database -> String -> Aff (Maybe RecordDetail)
findRecordBySlug db slug = head <$> read db
  ( query
      """SELECT slug, artist, title, label, price_tetri AS priceTetri, stock,
                description_ka AS descriptionKa, description_en AS descriptionEn
         FROM skeleton_records
         WHERE slug = ?"""
      [ toValue slug ]
  )

searchRecordsFts :: Database -> String -> Aff (Array RecordSummary)
searchRecordsFts db term = read db $ query
  """SELECT r.slug, r.artist, r.title, r.label, r.price_tetri AS priceTetri, r.stock
     FROM skeleton_records_fts f
     JOIN skeleton_records r ON r.slug = f.slug
     WHERE skeleton_records_fts MATCH ?
     ORDER BY r.slug"""
  [ toValue term ]

-- | Verifies `PRAGMA foreign_keys` enforcement and FTS5 diacritic/Georgian search against
-- | the configured database (`sqld` locally or Turso Cloud).
runTursoVerification :: Database -> Aff TursoVerification
runTursoVerification db = do
  ensureSkeletonSchema db
  pragmaRows <- read db (query "PRAGMA foreign_keys" [] :: _ (Array { foreign_keys :: Int }))
  let foreignKeysPragma = fromMaybe 0 (_.foreign_keys <$> head pragmaRows)

  -- Create temporary parent/child tables to verify real foreign-key enforcement.
  setupFk <- write db $ sequence $ map (flip execute [])
    [ "DROP TABLE IF EXISTS skeleton_fk_child"
    , "DROP TABLE IF EXISTS skeleton_fk_parent"
    , "CREATE TABLE skeleton_fk_parent (id INTEGER PRIMARY KEY) STRICT"
    , "CREATE TABLE skeleton_fk_child (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES skeleton_fk_parent (id)) STRICT"
    ]
  case setupFk of
    Left v -> throwError (error ("FK test setup failed: " <> show v))
    Right _ -> pure unit

  fkAttempt <- write db (execute "INSERT INTO skeleton_fk_child (id, parent_id) VALUES (1, 999)" [])
  let foreignKeyEnforced = fkAttempt == Left ForeignKey

  void $ write db $ sequence $ map (flip execute [])
    [ "DROP TABLE IF EXISTS skeleton_fk_child"
    , "DROP TABLE IF EXISTS skeleton_fk_parent"
    ]

  diacriticHits <- searchRecordsFts db "bjor*"
  georgianHits <- searchRecordsFts db "ქართული"
  allRows <- listRecords db

  let
    ftsDiacriticsMatched = any (\r -> r.slug == "bjork-homogenic") diacriticHits
    ftsGeorgianMatched = any (\r -> r.slug == "georgian-vinyl-demo") georgianHits
    ok = foreignKeysPragma == 1 && foreignKeyEnforced && ftsDiacriticsMatched && ftsGeorgianMatched
  pure
    { foreignKeysPragma
    , foreignKeyEnforced
    , ftsDiacriticsMatched
    , ftsGeorgianMatched
    , seededCount: length allRows
    , ok
    }

-- | Read-only status check safe for GET requests.
readTursoStatus :: Database -> Aff TursoReadStatus
readTursoStatus db = read db ado
  pragmaRows <- (query "PRAGMA foreign_keys" [] :: _ (Array { foreign_keys :: Int }))
  countRows <- (query "SELECT COUNT(*) AS total FROM skeleton_records" [] :: _ (Array { total :: Int }))
  bjorkRows <- (query "SELECT slug FROM skeleton_records_fts WHERE skeleton_records_fts MATCH ?" [ toValue "bjor*" ] :: _ (Array { slug :: String }))
  kaRows <- (query "SELECT slug FROM skeleton_records_fts WHERE skeleton_records_fts MATCH ?" [ toValue "ქართული" ] :: _ (Array { slug :: String }))
  in
    { foreignKeysPragma: fromMaybe 0 (_.foreign_keys <$> head pragmaRows)
    , recordCount: fromMaybe 0 (_.total <$> head countRows)
    , ftsMatchesBjork: any (\r -> r.slug == "bjork-homogenic") bjorkRows
    , ftsMatchesGeorgian: any (\r -> r.slug == "georgian-vinyl-demo") kaRows
    }

recordCronRun :: Database -> String -> Aff Unit
recordCronRun db note = do
  res <- write db $
    execute
      """CREATE TABLE IF NOT EXISTS skeleton_cron_runs (
          id INTEGER PRIMARY KEY AUTOINCREMENT,
          note TEXT NOT NULL
        ) STRICT"""
      []
      *> execute "INSERT INTO skeleton_cron_runs (note) VALUES (?)" [ toValue note ]
  case res of
    Left v -> throwError (error ("Failed to record cron run: " <> show v))
    Right _ -> pure unit

listRecentCronRuns :: Database -> Aff (Array CronRunRow)
listRecentCronRuns db = read db $ query
  "SELECT id, note FROM skeleton_cron_runs ORDER BY id DESC LIMIT 10"
  []
