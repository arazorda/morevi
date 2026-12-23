-- | SQLite / Turso implementations of `Morevi.Shop.WpImport.WpImportDatabaseService`
-- | and `url_redirects` lookup/listing for Phase 5 WordPress migration.
-- | Every write is a single atomic `Turso.write` batch matching `Morevi.Shop.WpImportWorld`
-- | and strictly isolating `legacy_orders` from live `orders` and `products.stock`.
module Turso.WpImport
  ( RedirectRow
  , existingWpProductIds
  , listRedirects
  , lookupRedirect
  , wpImportDatabaseService
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (sum, traverse_)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Traversable (traverse)
import Effect.Aff (Aff, throwError)
import Effect.Exception (error)
import Morevi.Discogs (conditionCode, productStatusCode)
import Morevi.Money (toTetri)
import Morevi.Shop.Import
  ( CommitChunkOutcome(..)
  , ImportRunRecord
  , ImportRunState(..)
  , StartImportError(..)
  )
import Morevi.Shop.WpImport
  ( WpImportDatabaseService
  , WpOrderInsertInput
  , WpProductInsertInput
  )
import Morevi.Time (Timestamp(..), toEpochMs)
import Morevi.WordPress
  ( MappedWpCustomer
  , RedirectEntry
  , isSafeRedirectTarget
  , normalizeRedirectPath
  )
import Turso (Batch, Database, Value, Violation(..), Write, execute, executeReturning, query, read, toValue, write)
import Yoga.JSON as JSON

type RedirectRow =
  { oldPath :: String
  , newPath :: String
  , statusCode :: Int
  }

type RawRedirectRow =
  { old_path :: String
  , new_path :: String
  , status_code :: Int
  }

type ImportRunRow =
  { id :: String
  , source :: String
  , username :: String
  , folder_id :: Int
  , state :: String
  , cursor :: String
  , processed_count :: Int
  , created_count :: Int
  , skipped_count :: Int
  , lease_token :: Maybe String
  , leased_until :: Maybe Number
  , last_error :: String
  , started_at :: Number
  , updated_at :: Number
  }

-- | Looks up a normalized `old_path` in `url_redirects`, verifying `isSafeRedirectTarget`
-- | as defense-in-depth before returning a `301`/`302`/`307`/`308` redirect target.
lookupRedirect :: Database -> String -> Aff (Maybe RedirectRow)
lookupRedirect db rawPath = do
  let normalized = normalizeRedirectPath rawPath
  rows <- read db
    ( query
        """SELECT old_path, new_path, status_code
        FROM url_redirects
        WHERE old_path = ?1
        LIMIT 1"""
        [ toValue normalized ]
        :: _ (Array RawRedirectRow)
    )
  pure case Array.head rows of
    Just r | isSafeRedirectTarget r.new_path ->
      Just { oldPath: r.old_path, newPath: r.new_path, statusCode: r.status_code }
    _ -> Nothing

listRedirects :: Database -> { limit :: Int } -> Aff (Array RedirectRow)
listRedirects db { limit } = do
  let safeLimit = clamp 1 500 limit
  rows <- read db
    ( query
        """SELECT old_path, new_path, status_code
        FROM url_redirects
        ORDER BY old_path ASC
        LIMIT ?1"""
        [ toValue safeLimit ]
        :: _ (Array RawRedirectRow)
    )
  pure $ map (\r -> { oldPath: r.old_path, newPath: r.new_path, statusCode: r.status_code }) rows

-- | Returns the subset of `wpIds` that already exist in `products.legacy_wp_id` so photo
-- | transfer can skip downloading/uploading images for already-imported records on re-imports.
existingWpProductIds :: Database -> Array Int -> Aff (Array Int)
existingWpProductIds db wpIds
  | Array.null wpIds = pure []
  | otherwise = do
      let
        placeholders = String.joinWith ", " (Array.mapWithIndex (\i _ -> "?" <> show (i + 1)) wpIds)
      rows <- read db
        ( query
            ("SELECT legacy_wp_id FROM products WHERE legacy_wp_id IN (" <> placeholders <> ")")
            (map toValue wpIds)
            :: _ (Array { legacy_wp_id :: Int })
        )
      pure (map _.legacy_wp_id rows)

wpImportDatabaseService :: Database -> WpImportDatabaseService
wpImportDatabaseService db =
  { startImportRun: \newRun -> do
      let
        nowMs = toEpochMs newRun.now
        batch =
          executeReturning
            """INSERT INTO import_runs (
              id, source, username, folder_id, state, cursor,
              processed_count, created_count, skipped_count,
              active_source, lease_token, leased_until, last_error,
              started_at, updated_at
            ) VALUES (?1, ?2, ?3, ?4, 'running', ?5, 0, 0, 0, ?2, NULL, NULL, '', ?6, ?6)
            RETURNING id, source, username, folder_id, state, cursor,
                      processed_count, created_count, skipped_count,
                      lease_token, leased_until, last_error, started_at, updated_at"""
            [ toValue newRun.id
            , toValue newRun.source
            , toValue newRun.username
            , toValue newRun.folderId
            , toValue newRun.initialCursor
            , toValue nowMs
            ]
            :: Batch Write (Array ImportRunRow)
      write db batch >>= case _ of
        Left (Unique "import_runs.active_source") -> pure (Left ImportAlreadyRunning)
        Left violation -> throwError (error ("wp.startImportRun unexpected violation: " <> show violation))
        Right rows -> case Array.head rows of
          Nothing -> throwError (error "wp.startImportRun returned no row")
          Just row -> Right <$> decodeRunRow row

  , claimImportChunk: \{ source, leaseToken, now, leasedUntil } -> do
      rows <- mustWrite db ("wp.claimImportChunk " <> source)
        ( executeReturning
            """UPDATE import_runs
            SET lease_token = ?2, leased_until = ?4, updated_at = ?3
            WHERE source = ?1
              AND state = 'running'
              AND (leased_until IS NULL OR leased_until <= ?3)
            RETURNING id, source, username, folder_id, state, cursor,
                      processed_count, created_count, skipped_count,
                      lease_token, leased_until, last_error, started_at, updated_at"""
            [ toValue source
            , toValue leaseToken
            , toValue (toEpochMs now)
            , toValue (toEpochMs leasedUntil)
            ]
            :: Batch Write (Array ImportRunRow)
        )
      case Array.head rows of
        Nothing -> pure Nothing
        Just row -> Just <$> decodeRunRow row

  , commitWpChunk: \input -> do
      let
        chunkTotal = Array.length input.products + Array.length input.customers + Array.length input.orders
        nowMs = toEpochMs input.now
        nextStateStr = importRunStateCode input.nextState
        chunkProductIds = map _.productId input.products
        chunkCustomerWpIds = map _.legacyWpId input.customers
        chunkOrderIds = map _.orderId input.orders
      result <- mustWrite db ("wp.commitWpChunk " <> input.runId) ado
        pResults <- traverse (insertWpProductSql input.runId input.leaseToken nowMs) input.products
        cCounts <- traverse (insertWpCustomerSql input.runId input.leaseToken nowMs) input.customers
        oCounts <- traverse (insertWpOrderSql input.runId input.leaseToken nowMs) input.orders
        staticRedirCounts <- traverse (insertRedirectSql input.runId input.leaseToken nowMs) input.staticRedirects
        updatedRows <- updateWpRunAfterChunkSql
          { runId: input.runId
          , leaseToken: input.leaseToken
          , nextCursor: input.nextCursor
          , nextStateStr
          , lastError: input.lastError
          , nowMs
          , chunkTotal
          , chunkProductIds
          , chunkCustomerWpIds
          , chunkOrderIds
          }
        in { pResults, cCounts, oCounts, staticRedirCounts, updatedRows }
      case Array.head result.updatedRows of
        Nothing ->
          pure
            { outcome: CommitLeaseLost
            , created: 0
            , skipped: 0
            , createdProductIds: []
            , wroteRedirects: false
            }
        Just row -> do
          run <- decodeRunRow row
          let
            createdProducts = Array.mapMaybe (\r -> if r.created > 0 then Just r.productId else Nothing) result.pResults
            createdTotal = sum (map _.created result.pResults) + sum result.cCounts + sum result.oCounts
            wroteRedirects = sum (map _.redirects result.pResults) + sum result.staticRedirCounts > 0
          pure
            { outcome: CommitApplied run
            , created: createdTotal
            , skipped: max 0 (chunkTotal - createdTotal)
            , createdProductIds: createdProducts
            , wroteRedirects
            }

  , cancelImportRun: \{ runId, reason, now } -> do
      rows <- mustWrite db ("wp.cancelImportRun " <> runId)
        ( executeReturning
            """UPDATE import_runs
            SET state = 'failed',
                active_source = NULL,
                lease_token = NULL,
                leased_until = NULL,
                last_error = ?2,
                updated_at = ?3
            WHERE id = ?1 AND state = 'running'
            RETURNING id, source, username, folder_id, state, cursor,
                      processed_count, created_count, skipped_count,
                      lease_token, leased_until, last_error, started_at, updated_at"""
            [ toValue runId, toValue reason, toValue (toEpochMs now) ]
            :: Batch Write (Array ImportRunRow)
        )
      case Array.head rows of
        Nothing -> pure Nothing
        Just row -> Just <$> decodeRunRow row

  , findActiveImportRun: \source -> do
      rows <- read db
        ( query
            """SELECT id, source, username, folder_id, state, cursor,
                      processed_count, created_count, skipped_count,
                      lease_token, leased_until, last_error, started_at, updated_at
            FROM import_runs
            WHERE source = ?1 AND state = 'running'
            LIMIT 1"""
            [ toValue source ]
            :: _ (Array ImportRunRow)
        )
      case Array.head rows of
        Nothing -> pure Nothing
        Just row -> Just <$> decodeRunRow row

  , listImportRuns: \{ source, limit } -> do
      let safeLimit = clamp 1 100 limit
      rows <- read db
        ( query
            """SELECT id, source, username, folder_id, state, cursor,
                      processed_count, created_count, skipped_count,
                      lease_token, leased_until, last_error, started_at, updated_at
            FROM import_runs
            WHERE source = ?1
            ORDER BY started_at DESC, rowid DESC
            LIMIT ?2"""
            [ toValue source, toValue safeLimit ]
            :: _ (Array ImportRunRow)
        )
      traverse decodeRunRow rows
  }

insertWpProductSql
  :: String
  -> String
  -> Number
  -> WpProductInsertInput
  -> Batch Write { productId :: String, created :: Int, redirects :: Int }
insertWpProductSql runId leaseToken nowMs item = ado
  inserted <- execute
    """INSERT INTO products (
      id, slug, artist, title, label, catno, year, country, format,
      condition, sleeve_condition, price_tetri, stock,
      description_ka, description_en,
      cover_image_url, images_json, tracks_json, videos_json,
      discogs_notes, legacy_wp_id, status, created_at, updated_at
    )
    SELECT
      ?1,
      CASE
        WHEN NOT EXISTS (SELECT 1 FROM products WHERE slug = ?2) THEN ?2
        ELSE ?3
      END,
      ?4, ?5, ?6, ?7, ?8, '', '',
      ?9, '', ?10, ?11,
      ?12, ?13,
      ?14, ?15, ?16, '[]',
      '', ?17, ?18, ?19, ?19
    WHERE EXISTS (
      SELECT 1 FROM import_runs
      WHERE id = ?20 AND state = 'running' AND lease_token = ?21
    )
      AND NOT EXISTS (
        SELECT 1 FROM products WHERE legacy_wp_id = ?17
      )"""
    [ toValue item.productId
    , toValue item.product.slugCandidates.primary
    , toValue item.product.slugCandidates.fallbackWp
    , toValue item.product.artist
    , toValue item.product.title
    , toValue item.product.label
    , toValue item.product.catno
    , toValue item.product.year
    , toValue (conditionCode item.product.condition)
    , toValue (toTetri item.product.price)
    , toValue item.product.stock
    , toValue item.product.descriptionKa
    , toValue item.product.descriptionEn
    , toValue item.product.coverImageUrl
    , toValue (JSON.writeJSON item.product.imageUrls)
    , toValue (JSON.writeJSON item.product.tracks)
    , toValue item.product.legacyWpId
    , toValue (productStatusCode item.product.status)
    , toValue nowMs
    , toValue runId
    , toValue leaseToken
    ]
  _ <- traverse_ (insertCategorySql item.productId) item.categoryIds
  kaRedir <- insertProductSlugRedirectSql runId leaseToken nowMs item.product.legacyWpId item.product.oldWpSlug false
  enRedir <- insertProductSlugRedirectSql runId leaseToken nowMs item.product.legacyWpId item.product.oldWpSlug true
  permRedir <- case item.product.permalinkPath of
    Just perm | perm /= "/" ->
      insertPermalinkRedirectSql runId leaseToken nowMs item.product.legacyWpId perm
    _ -> pure 0
  catRedirs <- traverse (insertCategoryRedirectsSql runId leaseToken nowMs) item.product.categories
  in
    { productId: item.productId
    , created: inserted
    , redirects: kaRedir + enRedir + permRedir + sum catRedirs
    }

insertCategorySql :: String -> { slug :: String, id :: String, name :: String } -> Batch Write Unit
insertCategorySql productId cat = ado
  _ <- execute
    """INSERT OR IGNORE INTO categories (id, slug, name)
    SELECT ?1, ?2, ?3
    WHERE EXISTS (SELECT 1 FROM products WHERE id = ?4)"""
    [ toValue cat.id, toValue cat.slug, toValue cat.name, toValue productId ]
  _ <- execute
    """INSERT OR IGNORE INTO product_categories (product_id, category_id)
    SELECT ?1, c.id
    FROM categories c
    WHERE c.slug = ?2
      AND EXISTS (SELECT 1 FROM products WHERE id = ?1)"""
    [ toValue productId, toValue cat.slug ]
  in unit

insertProductSlugRedirectSql :: String -> String -> Number -> Int -> String -> Boolean -> Batch Write Int
insertProductSlugRedirectSql runId leaseToken nowMs wpId oldWpSlug isEn =
  if oldWpSlug == "" then pure 0
  else
    let
      oldPath = normalizeRedirectPath ((if isEn then "/en/product/" else "/product/") <> oldWpSlug)
      targetPrefix = if isEn then "/en/records/" else "/records/"
    in
      execute
        """INSERT OR IGNORE INTO url_redirects (old_path, new_path, status_code, created_at)
        SELECT ?1, ?2 || p.slug, 301, ?3
        FROM products p
        WHERE p.legacy_wp_id = ?4
          AND ?1 <> (?2 || p.slug)
          AND EXISTS (
            SELECT 1 FROM import_runs
            WHERE id = ?5 AND state = 'running' AND lease_token = ?6
          )"""
        [ toValue oldPath
        , toValue targetPrefix
        , toValue nowMs
        , toValue wpId
        , toValue runId
        , toValue leaseToken
        ]

insertPermalinkRedirectSql :: String -> String -> Number -> Int -> String -> Batch Write Int
insertPermalinkRedirectSql runId leaseToken nowMs wpId permalinkPath =
  let
    oldPath = normalizeRedirectPath permalinkPath
  in
    execute
      """INSERT OR IGNORE INTO url_redirects (old_path, new_path, status_code, created_at)
      SELECT ?1, '/records/' || p.slug, 301, ?2
      FROM products p
      WHERE p.legacy_wp_id = ?3
        AND ?1 <> ('/records/' || p.slug)
        AND ?1 <> ('/en/records/' || p.slug)
        AND EXISTS (
          SELECT 1 FROM import_runs
          WHERE id = ?4 AND state = 'running' AND lease_token = ?5
        )"""
      [ toValue oldPath
      , toValue nowMs
      , toValue wpId
      , toValue runId
      , toValue leaseToken
      ]

insertCategoryRedirectsSql :: String -> String -> Number -> { name :: String, slug :: String } -> Batch Write Int
insertCategoryRedirectsSql runId leaseToken nowMs cat =
  if cat.slug == "" then pure 0
  else ado
    r1 <- insertRedirectSql runId leaseToken nowMs
      { oldPath: normalizeRedirectPath ("/product-category/" <> cat.slug)
      , newPath: "/?category=" <> cat.slug
      , statusCode: 301
      }
    r2 <- insertRedirectSql runId leaseToken nowMs
      { oldPath: normalizeRedirectPath ("/en/product-category/" <> cat.slug)
      , newPath: "/en?category=" <> cat.slug
      , statusCode: 301
      }
    in r1 + r2

insertRedirectSql :: String -> String -> Number -> RedirectEntry -> Batch Write Int
insertRedirectSql runId leaseToken nowMs redir =
  if not (isSafeRedirectTarget redir.newPath) || redir.oldPath == redir.newPath then
    pure 0
  else
    execute
      """INSERT OR IGNORE INTO url_redirects (old_path, new_path, status_code, created_at)
      SELECT ?1, ?2, ?3, ?4
      WHERE EXISTS (
        SELECT 1 FROM import_runs
        WHERE id = ?5 AND state = 'running' AND lease_token = ?6
      )"""
      [ toValue (normalizeRedirectPath redir.oldPath)
      , toValue redir.newPath
      , toValue redir.statusCode
      , toValue nowMs
      , toValue runId
      , toValue leaseToken
      ]

insertWpCustomerSql :: String -> String -> Number -> MappedWpCustomer -> Batch Write Int
insertWpCustomerSql runId leaseToken nowMs cust =
  execute
    """INSERT OR IGNORE INTO customers (email, name, phone, legacy_wp_id, created_at)
    SELECT ?1, ?2, ?3, ?4, ?5
    WHERE EXISTS (
      SELECT 1 FROM import_runs
      WHERE id = ?6 AND state = 'running' AND lease_token = ?7
    )
      AND NOT EXISTS (
        SELECT 1 FROM customers WHERE email = ?1 OR legacy_wp_id = ?4
      )"""
    [ toValue cust.email
    , toValue cust.name
    , toValue cust.phone
    , toValue cust.legacyWpId
    , toValue nowMs
    , toValue runId
    , toValue leaseToken
    ]

insertWpOrderSql :: String -> String -> Number -> WpOrderInsertInput -> Batch Write Int
insertWpOrderSql runId leaseToken nowMs item = ado
  inserted <- execute
    """INSERT OR IGNORE INTO legacy_orders (
      id, legacy_wp_id, order_number, customer_email,
      status, total_tetri, currency, items_json, created_at
    )
    SELECT ?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9
    WHERE EXISTS (
      SELECT 1 FROM import_runs
      WHERE id = ?10 AND state = 'running' AND lease_token = ?11
    )
      AND NOT EXISTS (
        SELECT 1 FROM legacy_orders WHERE legacy_wp_id = ?2
      )"""
    [ toValue item.orderId
    , toValue item.order.legacyWpId
    , toValue item.order.orderNumber
    , toValue item.order.customerEmail
    , toValue item.order.status
    , toValue item.order.totalTetri
    , toValue item.order.currency
    , toValue (JSON.writeJSON item.order.items)
    , toValue nowMs
    , toValue runId
    , toValue leaseToken
    ]
  _ <-
    if item.order.customerEmail /= "" then
      execute
        """INSERT OR IGNORE INTO customers (email, name, phone, legacy_wp_id, created_at)
        SELECT ?1, ?2, ?3, NULL, ?4
        WHERE EXISTS (
          SELECT 1 FROM import_runs
          WHERE id = ?5 AND state = 'running' AND lease_token = ?6
        )"""
        [ toValue item.order.customerEmail
        , toValue item.order.customerName
        , toValue item.order.customerPhone
        , toValue nowMs
        , toValue runId
        , toValue leaseToken
        ]
    else
      pure 0
  in inserted

-- | Advances cursor, totals, and lease state atomically inside the same write batch.
-- | Counts newly inserted products, customers, and legacy orders using non-self-referential
-- | subqueries (safe under `PLAN.md` SQL rules).
updateWpRunAfterChunkSql
  :: { runId :: String
     , leaseToken :: String
     , nextCursor :: String
     , nextStateStr :: String
     , lastError :: String
     , nowMs :: Number
     , chunkTotal :: Int
     , chunkProductIds :: Array String
     , chunkCustomerWpIds :: Array Int
     , chunkOrderIds :: Array String
     }
  -> Batch Write (Array ImportRunRow)
updateWpRunAfterChunkSql p =
  let
    baseParams :: Array Value
    baseParams =
      [ toValue p.runId
      , toValue p.leaseToken
      , toValue p.nextCursor
      , toValue p.nextStateStr
      , toValue p.lastError
      , toValue p.nowMs
      , toValue p.chunkTotal
      ]
    start1 = 8
    prodExpr = inCountSql "products" "id" start1 (Array.length p.chunkProductIds)
    start2 = start1 + Array.length p.chunkProductIds
    custExpr =
      if Array.null p.chunkCustomerWpIds then "0"
      else
        let
          ph = String.joinWith ", " (Array.mapWithIndex (\i _ -> "?" <> show (start2 + i)) p.chunkCustomerWpIds)
        in
          "(SELECT COUNT(*) FROM customers WHERE legacy_wp_id IN (" <> ph <> ") AND created_at = ?6)"
    start3 = start2 + Array.length p.chunkCustomerWpIds
    ordExpr = inCountSql "legacy_orders" "id" start3 (Array.length p.chunkOrderIds)
    createdExpr = "(" <> prodExpr <> " + " <> custExpr <> " + " <> ordExpr <> ")"
    allParams =
      baseParams
        <> map toValue p.chunkProductIds
        <> map toValue p.chunkCustomerWpIds
        <> map toValue p.chunkOrderIds
  in
    executeReturning
      ( """UPDATE import_runs
        SET cursor = ?3,
            processed_count = processed_count + ?7,
            created_count = created_count + """ <> createdExpr
          <>
            """,
            skipped_count = skipped_count + MAX(0, ?7 - """
          <> createdExpr
          <>
            """),
            state = ?4,
            active_source = CASE WHEN ?4 = 'running' THEN source ELSE NULL END,
            lease_token = NULL,
            leased_until = NULL,
            last_error = ?5,
            updated_at = ?6
        WHERE id = ?1 AND state = 'running' AND lease_token = ?2
        RETURNING id, source, username, folder_id, state, cursor,
                  processed_count, created_count, skipped_count,
                  lease_token, leased_until, last_error, started_at, updated_at"""
      )
      allParams

inCountSql :: String -> String -> Int -> Int -> String
inCountSql tableName colName startIdx count =
  if count <= 0 then "0"
  else
    let
      placeholders = String.joinWith ", " (map (\i -> "?" <> show (startIdx + i)) (Array.range 0 (count - 1)))
    in
      "(SELECT COUNT(*) FROM " <> tableName <> " WHERE " <> colName <> " IN (" <> placeholders <> "))"

importRunStateCode :: ImportRunState -> String
importRunStateCode = case _ of
  ImportRunning -> "running"
  ImportCompleted -> "completed"
  ImportFailed -> "failed"

decodeRunRow :: ImportRunRow -> Aff ImportRunRecord
decodeRunRow row = do
  state <- case row.state of
    "running" -> pure ImportRunning
    "completed" -> pure ImportCompleted
    "failed" -> pure ImportFailed
    other -> throwError (error ("invalid import_runs.state: " <> other))
  pure
    { id: row.id
    , source: row.source
    , username: row.username
    , folderId: row.folder_id
    , state
    , cursor: row.cursor
    , processedCount: row.processed_count
    , createdCount: row.created_count
    , skippedCount: row.skipped_count
    , leaseToken: row.lease_token
    , leasedUntil: map Timestamp row.leased_until
    , lastError: row.last_error
    , startedAt: Timestamp row.started_at
    , updatedAt: Timestamp row.updated_at
    }

mustWrite :: forall a. Database -> String -> Batch Write a -> Aff a
mustWrite db label action =
  write db action >>= case _ of
    Right a -> pure a
    Left v -> throwError (error ("Turso.WpImport unexpected violation (" <> label <> "): " <> show v))
