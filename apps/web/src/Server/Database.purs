-- | Server-only Turso queries and Phase 0b verification checks.
-- | Because this module is under `Server.*`, the Vite plugin refuses to bundle it into the browser.
module Server.Database
  ( TursoVerification
  , TursoReadStatus
  , CronRunRow
  , getDatabase
  , getPublicDatabase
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

import Catalogue.Types (RecordDetail, RecordSummary)
import Data.Array (any, head, length)
import Data.Either (Either(..))
import Data.Maybe (Maybe, fromMaybe)
import Data.Traversable (sequence)
import Effect.Aff (Aff, throwError)
import Effect.Aff.Class (liftAff)
import Effect.Exception (error)
import TanStack.Start (class MonadServer, PublicServerM, ServerM, getServerEnv, requireServerEnv)
import Turso (Database, Violation(..), execute, query, read, toValue, write)
import Turso.Migrations (migrate)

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

getDatabaseImpl :: forall m. MonadServer m => m Database
getDatabaseImpl = do
  eUrl <- requireServerEnv "TURSO_DATABASE_URL"
  url <- case eUrl of
    Right u -> pure u
    Left msg -> liftAff (throwError (error msg))
  authToken <- fromMaybe "" <$> getServerEnv "TURSO_AUTH_TOKEN"
  pure { url, authToken }

getDatabase :: ServerM Database
getDatabase = getDatabaseImpl

getPublicDatabase :: PublicServerM Database
getPublicDatabase = getDatabaseImpl

-- | Idempotent schema migration and sample catalogue seed on the real `products` + `products_fts` tables.
ensureSkeletonSchema :: Database -> Aff Unit
ensureSkeletonSchema db = do
  migrate db
  res <- write db $ sequence $ map (flip execute [])
    [ """CREATE TABLE IF NOT EXISTS skeleton_cron_runs (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        note TEXT NOT NULL
      ) STRICT"""
    , """INSERT OR IGNORE INTO products
        (id, slug, artist, title, label, price_tetri, stock, description_ka, description_en, status, created_at, updated_at)
        VALUES
        ('bjork-homogenic', 'bjork-homogenic', 'Björk', 'Homogenic', 'One Little Indian', 12500, 2,
         '1997 წლის ისლანდიური ელექტრონიკის კლასიკა 180გ ვინილზე.',
         '1997 Icelandic electronic classic on 180g vinyl.',
         'active',
         CAST(strftime('%s', 'now') AS INTEGER) * 1000,
         CAST(strftime('%s', 'now') AS INTEGER) * 1000),
        ('georgian-vinyl-demo', 'georgian-vinyl-demo', 'ანსამბლი ორერა', 'ქართული ფირფიტა', 'მელოდია', 9500, 1,
         'ქართული სტუდიური ჩანაწერი FTS5 და ორენოვანი როუტინგის შესამოწმებლად.',
         'Georgian studio pressing for verifying FTS5 search and bilingual routing.',
         'active',
         CAST(strftime('%s', 'now') AS INTEGER) * 1000,
         CAST(strftime('%s', 'now') AS INTEGER) * 1000)"""
    ]
  case res of
    Left v -> throwError (error ("Failed to initialize catalogue schema: " <> show v))
    Right _ -> pure unit

listRecords :: Database -> Aff (Array RecordSummary)
listRecords db = read db $ query
  """SELECT id, slug, artist, title, label, price_tetri AS priceTetri, stock
     FROM products
     WHERE status = 'active'
     ORDER BY slug"""
  []

findRecordBySlug :: Database -> String -> Aff (Maybe RecordDetail)
findRecordBySlug db slug = head <$> read db
  ( query
      """SELECT id, slug, artist, title, label, price_tetri AS priceTetri, stock,
                description_ka AS descriptionKa, description_en AS descriptionEn
         FROM products
         WHERE slug = ? AND status = 'active'"""
      [ toValue slug ]
  )

searchRecordsFts :: Database -> String -> Aff (Array RecordSummary)
searchRecordsFts db term = read db $ query
  """SELECT p.id, p.slug, p.artist, p.title, p.label, p.price_tetri AS priceTetri, p.stock
     FROM products_fts f
     JOIN products p ON p.rowid = f.rowid
     WHERE products_fts MATCH ? AND p.status = 'active'
     ORDER BY p.slug"""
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
  countRows <- (query "SELECT COUNT(*) AS total FROM products WHERE status = 'active'" [] :: _ (Array { total :: Int }))
  bjorkRows <- (query "SELECT p.slug FROM products_fts f JOIN products p ON p.rowid = f.rowid WHERE products_fts MATCH ? AND p.status = 'active'" [ toValue "bjor*" ] :: _ (Array { slug :: String }))
  kaRows <- (query "SELECT p.slug FROM products_fts f JOIN products p ON p.rowid = f.rowid WHERE products_fts MATCH ? AND p.status = 'active'" [ toValue "ქართული" ] :: _ (Array { slug :: String }))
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
