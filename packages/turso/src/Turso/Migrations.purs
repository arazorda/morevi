-- | Idempotent, additive SQLite / libSQL schema migrations for Morevi.
-- | All core tables are `STRICT`, every column referenced in a `CHECK` is `NOT NULL` (or uses
-- | null-safe `IS` / `IS NOT NULL`), and `orders` declares `PRIMARY KEY (id)` followed by
-- | `UNIQUE (unpaid_browser_id)` last so SQLite reports `orders.unpaid_browser_id` while unpaid
-- | and `orders.id` after leaving `Unpaid`.
module Turso.Migrations
  ( Migration
  , migrate
  , migrations
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Effect.Aff (Aff, throwError)
import Effect.Exception (error)
import Turso (Database, Violation(..), execute, query, read, toValue, write)

type Migration =
  { version :: Int
  , name :: String
  , statements :: Array String
  }

migrations :: Array Migration
migrations =
  [ { version: 1
    , name: "0001_shop_core"
    , statements: shopCoreStatements
    }
  , { version: 2
    , name: "0002_discogs_import"
    , statements: discogsImportStatements
    }
  , { version: 3
    , name: "0003_wordpress_import"
    , statements: wordpressImportStatements
    }
  ]

-- | Ensures `schema_migrations` exists and applies any pending migrations in version order.
-- | Each migration runs its DDL statements plus its `schema_migrations` record in a single
-- | atomic `Turso.write` batch.
migrate :: Database -> Aff Unit
migrate db = do
  write db (execute createSchemaMigrationsSql []) >>= case _ of
    Right _ -> pure unit
    Left violation -> throwError (error ("migrate schema_migrations failed: " <> show violation))
  appliedRows <- read db (query "SELECT version FROM schema_migrations ORDER BY version ASC" [] :: _ (Array { version :: Int }))
  let appliedVersions = map _.version appliedRows
  for_ migrations \migration ->
    when (not (Array.elem migration.version appliedVersions)) do
      let
        batch =
          traverse_ (\sql -> execute sql []) migration.statements
            *> execute
              "INSERT INTO schema_migrations (version, name, applied_at) VALUES (?1, ?2, CAST(strftime('%s', 'now') AS INTEGER) * 1000)"
              [ toValue migration.version, toValue migration.name ]
      write db batch >>= case _ of
        Right _ -> pure unit
        -- Another concurrent instance already applied this exact migration version.
        Left (Unique "schema_migrations.version") -> pure unit
        Left violation ->
          throwError
            ( error
                ( "migration "
                    <> show migration.version
                    <> " ("
                    <> migration.name
                    <> ") failed: "
                    <> show violation
                )
            )

createSchemaMigrationsSql :: String
createSchemaMigrationsSql =
  """CREATE TABLE IF NOT EXISTS schema_migrations (
  version INTEGER PRIMARY KEY,
  name TEXT NOT NULL,
  applied_at INTEGER NOT NULL
) STRICT"""

shopCoreStatements :: Array String
shopCoreStatements =
  [ """CREATE TABLE IF NOT EXISTS products (
  id TEXT PRIMARY KEY CONSTRAINT product_id_not_empty CHECK (id <> ''),
  slug TEXT NOT NULL UNIQUE CONSTRAINT product_slug_not_empty CHECK (slug <> ''),
  artist TEXT NOT NULL,
  title TEXT NOT NULL,
  label TEXT NOT NULL,
  price_tetri INTEGER NOT NULL CONSTRAINT products_price_bounds CHECK (price_tetri >= 0 AND price_tetri <= 100000000),
  stock INTEGER NOT NULL CONSTRAINT stock_non_negative CHECK (stock >= 0),
  description_ka TEXT NOT NULL,
  description_en TEXT NOT NULL,
  status TEXT NOT NULL DEFAULT 'active' CONSTRAINT product_status_not_empty CHECK (status <> ''),
  created_at INTEGER NOT NULL,
  updated_at INTEGER NOT NULL
) STRICT"""
  , """CREATE VIRTUAL TABLE IF NOT EXISTS products_fts USING fts5(
  artist,
  title,
  label,
  description_ka,
  description_en,
  content='products',
  content_rowid='rowid',
  tokenize='unicode61 remove_diacritics 2'
)"""
  , """CREATE TRIGGER IF NOT EXISTS products_fts_ai AFTER INSERT ON products BEGIN
  INSERT INTO products_fts(rowid, artist, title, label, description_ka, description_en)
  VALUES (new.rowid, new.artist, new.title, new.label, new.description_ka, new.description_en);
END"""
  , """CREATE TRIGGER IF NOT EXISTS products_fts_ad AFTER DELETE ON products BEGIN
  INSERT INTO products_fts(products_fts, rowid, artist, title, label, description_ka, description_en)
  VALUES ('delete', old.rowid, old.artist, old.title, old.label, old.description_ka, old.description_en);
END"""
  , """CREATE TRIGGER IF NOT EXISTS products_fts_au AFTER UPDATE OF artist, title, label, description_ka, description_en ON products BEGIN
  INSERT INTO products_fts(products_fts, rowid, artist, title, label, description_ka, description_en)
  VALUES ('delete', old.rowid, old.artist, old.title, old.label, old.description_ka, old.description_en);
  INSERT INTO products_fts(rowid, artist, title, label, description_ka, description_en)
  VALUES (new.rowid, new.artist, new.title, new.label, new.description_ka, new.description_en);
END"""
  -- Constraint order matters: SQLite checks UNIQUE / PRIMARY KEY constraints in reverse
  -- declaration order. Placing PRIMARY KEY (id) second-to-last and UNIQUE (unpaid_browser_id)
  -- last guarantees retries hit `orders.unpaid_browser_id` while unpaid and `orders.id` once
  -- `unpaid_browser_id` is cleared to NULL after leaving `Unpaid`.
  , """CREATE TABLE IF NOT EXISTS orders (
  id TEXT NOT NULL CONSTRAINT order_id_not_empty CHECK (id <> ''),
  order_number TEXT NOT NULL UNIQUE CONSTRAINT order_number_not_empty CHECK (order_number <> ''),
  access_token TEXT NOT NULL UNIQUE CONSTRAINT order_access_token_not_empty CHECK (access_token <> ''),
  browser_id TEXT NOT NULL CONSTRAINT order_browser_not_empty CHECK (browser_id <> ''),
  customer_email TEXT NOT NULL CONSTRAINT order_email_not_empty CHECK (customer_email <> ''),
  language TEXT NOT NULL CONSTRAINT order_language_valid CHECK (language IN ('ka', 'en')),
  fulfilment TEXT NOT NULL CONSTRAINT order_fulfilment_valid CHECK (fulfilment IN ('pickup')),
  total_tetri INTEGER NOT NULL CONSTRAINT order_total_bounds CHECK (total_tetri >= 0 AND total_tetri <= 100000000),
  bank_idempotency_key TEXT NOT NULL UNIQUE CONSTRAINT order_bank_ikey_not_empty CHECK (bank_idempotency_key <> ''),
  bank_order_id TEXT UNIQUE,
  payment_url TEXT,
  state TEXT NOT NULL CONSTRAINT order_state_valid CHECK (
    state IN ('awaiting_bank_order', 'awaiting_payment', 'paid', 'ready', 'picked_up', 'rejected', 'refund')
  ),
  refund_reason TEXT NOT NULL DEFAULT '' CONSTRAINT order_refund_reason_valid CHECK (
    (state = 'refund' AND refund_reason IN ('late_payment_out_of_stock', 'admin_cancelled_restock', 'admin_cancelled_no_restock'))
    OR (state <> 'refund' AND refund_reason = '')
  ),
  refund_state TEXT NOT NULL DEFAULT '' CONSTRAINT order_refund_state_valid CHECK (
    (state = 'refund' AND refund_state IN ('wanted', 'requested', 'done', 'refused'))
    OR (state <> 'refund' AND refund_state = '')
  ),
  alert_refund_refused INTEGER NOT NULL DEFAULT 0 CONSTRAINT alert_refund_refused_bool CHECK (alert_refund_refused IN (0, 1)),
  alert_email_failed INTEGER NOT NULL DEFAULT 0 CONSTRAINT alert_email_failed_bool CHECK (alert_email_failed IN (0, 1)),
  alert_amount_mismatch INTEGER NOT NULL DEFAULT 0 CONSTRAINT alert_amount_mismatch_bool CHECK (alert_amount_mismatch IN (0, 1)),
  alert_bank_wait_too_long INTEGER NOT NULL DEFAULT 0 CONSTRAINT alert_bank_wait_too_long_bool CHECK (alert_bank_wait_too_long IN (0, 1)),
  created_at INTEGER NOT NULL,
  unpaid_browser_id TEXT,
  CONSTRAINT unpaid_browser_consistent CHECK (
    (state IN ('awaiting_bank_order', 'awaiting_payment') AND unpaid_browser_id IS browser_id)
    OR (state NOT IN ('awaiting_bank_order', 'awaiting_payment') AND unpaid_browser_id IS NULL)
  ),
  CONSTRAINT awaiting_payment_details_consistent CHECK (
    state <> 'awaiting_payment' OR (bank_order_id IS NOT NULL AND payment_url IS NOT NULL)
  ),
  PRIMARY KEY (id),
  UNIQUE (unpaid_browser_id)
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS order_lines (
  order_id TEXT NOT NULL REFERENCES orders (id),
  product_id TEXT NOT NULL REFERENCES products (id),
  unit_price_tetri INTEGER NOT NULL CONSTRAINT order_line_unit_price_bounds CHECK (unit_price_tetri >= 0 AND unit_price_tetri <= 100000000),
  current_price_tetri INTEGER NOT NULL CONSTRAINT price_unchanged CHECK (unit_price_tetri = current_price_tetri),
  product_status TEXT NOT NULL DEFAULT 'active' CONSTRAINT product_active CHECK (product_status = 'active'),
  quantity INTEGER NOT NULL CONSTRAINT quantity_positive CHECK (quantity > 0),
  PRIMARY KEY (order_id, product_id)
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS outbox (
  id TEXT PRIMARY KEY CONSTRAINT outbox_id_not_empty CHECK (id <> ''),
  order_id TEXT NOT NULL REFERENCES orders (id),
  kind TEXT NOT NULL CONSTRAINT outbox_kind_valid CHECK (kind IN ('order_confirmed', 'order_ready', 'order_refunded')),
  state TEXT NOT NULL CONSTRAINT outbox_state_valid CHECK (state IN ('pending', 'claimed', 'sent', 'failed')),
  claimed_until INTEGER,
  attempts INTEGER NOT NULL DEFAULT 0 CONSTRAINT outbox_attempts_non_negative CHECK (attempts >= 0),
  created_at INTEGER NOT NULL,
  UNIQUE (order_id, kind),
  CONSTRAINT outbox_claimed_until_consistent CHECK (
    (state = 'claimed' AND claimed_until IS NOT NULL)
    OR (state <> 'claimed' AND claimed_until IS NULL)
  )
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS shop_alerts (
  order_id TEXT NOT NULL REFERENCES orders (id),
  kind TEXT NOT NULL CONSTRAINT shop_alert_kind_valid CHECK (
    kind IN ('refund_refused', 'email_failed', 'amount_mismatch', 'bank_wait_too_long')
  ),
  send_state TEXT NOT NULL CONSTRAINT shop_alert_send_state_valid CHECK (
    send_state IN ('pending', 'claimed', 'sent')
  ),
  claimed_until INTEGER,
  created_at INTEGER NOT NULL,
  PRIMARY KEY (order_id, kind),
  CONSTRAINT shop_alert_claimed_until_consistent CHECK (
    (send_state = 'claimed' AND claimed_until IS NOT NULL)
    OR (send_state <> 'claimed' AND claimed_until IS NULL)
  )
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS login_codes (
  id TEXT PRIMARY KEY CONSTRAINT login_code_id_not_empty CHECK (id <> ''),
  email TEXT NOT NULL CONSTRAINT login_email_not_empty CHECK (email <> ''),
  code_hash TEXT NOT NULL CONSTRAINT login_code_hash_not_empty CHECK (code_hash <> ''),
  attempts INTEGER NOT NULL DEFAULT 0 CONSTRAINT login_attempts_bounded CHECK (attempts >= 0 AND attempts <= 5),
  used INTEGER NOT NULL DEFAULT 0 CONSTRAINT login_used_bool CHECK (used IN (0, 1)),
  created_at INTEGER NOT NULL,
  expires_at INTEGER NOT NULL,
  recent_count INTEGER NOT NULL CONSTRAINT login_rate_limit CHECK (recent_count < 3)
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS sessions (
  id TEXT PRIMARY KEY CONSTRAINT session_id_not_empty CHECK (id <> ''),
  token_hash TEXT NOT NULL UNIQUE CONSTRAINT session_token_hash_not_empty CHECK (token_hash <> ''),
  email TEXT NOT NULL CONSTRAINT session_email_not_empty CHECK (email <> ''),
  created_at INTEGER NOT NULL,
  expires_at INTEGER NOT NULL
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS admins (
  email TEXT PRIMARY KEY CONSTRAINT admin_email_not_empty CHECK (email <> '')
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS customers (
  email TEXT PRIMARY KEY CONSTRAINT customer_email_not_empty CHECK (email <> ''),
  name TEXT NOT NULL DEFAULT '',
  phone TEXT NOT NULL DEFAULT '',
  legacy_wp_id INTEGER UNIQUE,
  created_at INTEGER NOT NULL
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS legacy_orders (
  id TEXT PRIMARY KEY CONSTRAINT legacy_order_id_not_empty CHECK (id <> ''),
  legacy_wp_id INTEGER UNIQUE,
  order_number TEXT NOT NULL,
  customer_email TEXT NOT NULL,
  status TEXT NOT NULL,
  total_tetri INTEGER NOT NULL CONSTRAINT legacy_order_total_non_negative CHECK (total_tetri >= 0),
  currency TEXT NOT NULL DEFAULT 'GEL',
  items_json TEXT NOT NULL DEFAULT '[]',
  created_at INTEGER NOT NULL
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS url_redirects (
  old_path TEXT PRIMARY KEY CONSTRAINT redirect_old_path_not_empty CHECK (old_path <> ''),
  new_path TEXT NOT NULL CONSTRAINT redirect_new_path_not_empty CHECK (new_path <> ''),
  status_code INTEGER NOT NULL DEFAULT 301 CONSTRAINT redirect_status_valid CHECK (status_code IN (301, 302, 307, 308)),
  created_at INTEGER NOT NULL
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS import_runs (
  id TEXT PRIMARY KEY CONSTRAINT import_run_id_not_empty CHECK (id <> ''),
  source TEXT NOT NULL CONSTRAINT import_run_source_not_empty CHECK (source <> ''),
  state TEXT NOT NULL CONSTRAINT import_run_state_valid CHECK (state IN ('running', 'completed', 'failed')),
  cursor TEXT NOT NULL DEFAULT '',
  processed_count INTEGER NOT NULL DEFAULT 0 CONSTRAINT import_run_processed_non_negative CHECK (processed_count >= 0),
  active_source TEXT UNIQUE,
  started_at INTEGER NOT NULL,
  updated_at INTEGER NOT NULL,
  CONSTRAINT import_run_active_consistent CHECK (
    (state = 'running' AND active_source IS source)
    OR (state <> 'running' AND active_source IS NULL)
  )
) STRICT"""
  , "CREATE INDEX IF NOT EXISTS idx_orders_state ON orders (state)"
  , "CREATE INDEX IF NOT EXISTS idx_orders_customer_email ON orders (customer_email, created_at DESC)"
  , "CREATE INDEX IF NOT EXISTS idx_order_lines_product_id ON order_lines (product_id)"
  , "CREATE INDEX IF NOT EXISTS idx_outbox_state ON outbox (state, claimed_until)"
  , "CREATE INDEX IF NOT EXISTS idx_shop_alerts_send_state ON shop_alerts (send_state, claimed_until)"
  , "CREATE INDEX IF NOT EXISTS idx_login_codes_email_created ON login_codes (email, created_at)"
  , "CREATE INDEX IF NOT EXISTS idx_sessions_expires_at ON sessions (expires_at)"
  , "CREATE INDEX IF NOT EXISTS idx_legacy_orders_email ON legacy_orders (customer_email, created_at DESC)"
  ]

-- | Additive Phase 4 schema: structured vinyl/Discogs metadata columns on `products`,
-- | normalized `categories` / `product_categories`, and chunk lease/progress columns on
-- | `import_runs`. Compatible with all `0001_shop_core` queries for zero-downtime deploys.
discogsImportStatements :: Array String
discogsImportStatements =
  [ "ALTER TABLE products ADD COLUMN catno TEXT NOT NULL DEFAULT ''"
  , "ALTER TABLE products ADD COLUMN year INTEGER"
  , "ALTER TABLE products ADD COLUMN country TEXT NOT NULL DEFAULT ''"
  , "ALTER TABLE products ADD COLUMN format TEXT NOT NULL DEFAULT ''"
  , "ALTER TABLE products ADD COLUMN condition TEXT NOT NULL DEFAULT ''"
  , "ALTER TABLE products ADD COLUMN sleeve_condition TEXT NOT NULL DEFAULT ''"
  , "ALTER TABLE products ADD COLUMN cover_image_url TEXT NOT NULL DEFAULT ''"
  , "ALTER TABLE products ADD COLUMN images_json TEXT NOT NULL DEFAULT '[]'"
  , "ALTER TABLE products ADD COLUMN tracks_json TEXT NOT NULL DEFAULT '[]'"
  , "ALTER TABLE products ADD COLUMN videos_json TEXT NOT NULL DEFAULT '[]'"
  , "ALTER TABLE products ADD COLUMN discogs_notes TEXT NOT NULL DEFAULT ''"
  , "ALTER TABLE products ADD COLUMN discogs_release_id INTEGER"
  , "ALTER TABLE products ADD COLUMN discogs_instance_id INTEGER"
  , "ALTER TABLE products ADD COLUMN discogs_folder_id INTEGER"
  , "CREATE UNIQUE INDEX IF NOT EXISTS idx_products_discogs_instance_id ON products (discogs_instance_id)"
  , "CREATE INDEX IF NOT EXISTS idx_products_discogs_release_id ON products (discogs_release_id)"
  , "CREATE INDEX IF NOT EXISTS idx_products_status_updated ON products (status, updated_at DESC)"
  , "CREATE INDEX IF NOT EXISTS idx_products_label ON products (label)"
  , """CREATE TABLE IF NOT EXISTS categories (
  id TEXT PRIMARY KEY CONSTRAINT category_id_not_empty CHECK (id <> ''),
  slug TEXT NOT NULL UNIQUE CONSTRAINT category_slug_not_empty CHECK (slug <> ''),
  name TEXT NOT NULL CONSTRAINT category_name_not_empty CHECK (name <> '')
) STRICT"""
  , """CREATE TABLE IF NOT EXISTS product_categories (
  product_id TEXT NOT NULL REFERENCES products (id) ON DELETE CASCADE,
  category_id TEXT NOT NULL REFERENCES categories (id) ON DELETE CASCADE,
  PRIMARY KEY (product_id, category_id)
) STRICT"""
  , "CREATE INDEX IF NOT EXISTS idx_product_categories_category ON product_categories (category_id)"
  , "ALTER TABLE import_runs ADD COLUMN username TEXT NOT NULL DEFAULT ''"
  , "ALTER TABLE import_runs ADD COLUMN folder_id INTEGER NOT NULL DEFAULT 0"
  , "ALTER TABLE import_runs ADD COLUMN created_count INTEGER NOT NULL DEFAULT 0"
  , "ALTER TABLE import_runs ADD COLUMN skipped_count INTEGER NOT NULL DEFAULT 0"
  , "ALTER TABLE import_runs ADD COLUMN lease_token TEXT"
  , "ALTER TABLE import_runs ADD COLUMN leased_until INTEGER"
  , "ALTER TABLE import_runs ADD COLUMN last_error TEXT NOT NULL DEFAULT ''"
  ]

-- | Additive Phase 5 schema: `products.legacy_wp_id` unique deduplication index and
-- | `url_redirects(new_path)` lookup index. `customers`, `legacy_orders`, and `url_redirects`
-- | already exist from `0001_shop_core`.
wordpressImportStatements :: Array String
wordpressImportStatements =
  [ "ALTER TABLE products ADD COLUMN legacy_wp_id INTEGER"
  , "CREATE UNIQUE INDEX IF NOT EXISTS idx_products_legacy_wp_id ON products (legacy_wp_id)"
  , "CREATE INDEX IF NOT EXISTS idx_url_redirects_new_path ON url_redirects (new_path)"
  ]
