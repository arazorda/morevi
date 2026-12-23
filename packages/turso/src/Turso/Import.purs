-- | SQLite / Turso implementations of `Morevi.Shop.Import.ImportDatabaseService` and
-- | `ImportQueries` for Phase 4 Discogs collection imports and draft review/publishing.
-- | Every write is a single atomic `Turso.write` batch matching the proved model in
-- | `Morevi.Shop.ImportWorld`.
module Turso.Import
  ( CategorySummary
  , DraftProductView
  , DraftUpdateError(..)
  , ImportQueries
  , UpdateDraftInput
  , importDatabaseService
  , importQueries
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, sum, traverse_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Traversable (traverse)
import Effect.Aff (Aff, throwError)
import Effect.Exception (error)
import Morevi.Discogs
  ( DraftCategory
  , DraftTrack
  , ProductStatus(..)
  , RawVideoInput
  , canPublishDraft
  , conditionCode
  , isHttpUrl
  , parseCondition
  , parseProductStatus
  , slugify
  , trimAscii
  )
import Morevi.Money (Money(..), fromTetri, toTetri)
import Morevi.Shop.Import
  ( CommitChunkOutcome(..)
  , DraftInsertInput
  , ImportDatabaseService
  , ImportRunRecord
  , ImportRunState(..)
  , PublishDraftError(..)
  , StartImportError(..)
  )
import Morevi.Time (Timestamp(..), toEpochMs)
import Turso (Batch, Database, Value, Violation(..), Write, execute, executeReturning, query, read, toValue, write)
import Yoga.JSON as JSON

type DraftProductView =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , year :: Maybe Int
  , country :: String
  , format :: String
  , condition :: String
  , sleeveCondition :: String
  , priceTetri :: Int
  , stock :: Int
  , descriptionKa :: String
  , descriptionEn :: String
  , coverImageUrl :: String
  , imageUrls :: Array String
  , tracks :: Array DraftTrack
  , videos :: Array RawVideoInput
  , categories :: Array DraftCategory
  , discogsNotes :: String
  , discogsReleaseId :: Maybe Int
  , discogsInstanceId :: Maybe Int
  , discogsFolderId :: Maybe Int
  , existingSameReleaseCount :: Int
  , status :: String
  , createdAt :: Timestamp
  , updatedAt :: Timestamp
  }

type CategorySummary =
  { id :: String
  , slug :: String
  , name :: String
  , activeCount :: Int
  , draftCount :: Int
  }

type UpdateDraftInput =
  { id :: String
  , slug :: Maybe String
  , artist :: Maybe String
  , title :: Maybe String
  , label :: Maybe String
  , catno :: Maybe String
  , year :: Maybe (Maybe Int)
  , country :: Maybe String
  , format :: Maybe String
  , condition :: Maybe String
  , sleeveCondition :: Maybe String
  , priceTetri :: Maybe Int
  , stock :: Maybe Int
  , descriptionKa :: Maybe String
  , descriptionEn :: Maybe String
  , coverImageUrl :: Maybe String
  , imageUrls :: Maybe (Array String)
  , tracks :: Maybe (Array DraftTrack)
  , categories :: Maybe (Array { id :: String, name :: String })
  , now :: Timestamp
  }

data DraftUpdateError
  = DraftNotFound
  | DraftNotEditable String
  | DraftSlugTaken
  | DraftInvalidField String

derive instance Eq DraftUpdateError

instance Show DraftUpdateError where
  show = case _ of
    DraftNotFound -> "DraftNotFound"
    DraftNotEditable st -> "DraftNotEditable " <> show st
    DraftSlugTaken -> "DraftSlugTaken"
    DraftInvalidField msg -> "DraftInvalidField " <> show msg

type ImportQueries =
  { listDrafts :: { limit :: Int, offset :: Int } -> Aff (Array DraftProductView)
  , findDraftById :: String -> Aff (Maybe DraftProductView)
  , updateDraft :: UpdateDraftInput -> Aff (Either DraftUpdateError DraftProductView)
  , listCategories :: Aff (Array CategorySummary)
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

type ProductMetaRow =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , year :: Maybe Int
  , country :: String
  , format :: String
  , condition :: String
  , sleeve_condition :: String
  , price_tetri :: Int
  , stock :: Int
  , description_ka :: String
  , description_en :: String
  , cover_image_url :: String
  , images_json :: String
  , tracks_json :: String
  , videos_json :: String
  , discogs_notes :: String
  , discogs_release_id :: Maybe Int
  , discogs_instance_id :: Maybe Int
  , discogs_folder_id :: Maybe Int
  , same_release_other_count :: Int
  , status :: String
  , created_at :: Number
  , updated_at :: Number
  }

type ProductCategoryJoinRow =
  { product_id :: String
  , slug :: String
  , name :: String
  }

type PublishCheckRow =
  { status :: String
  , title :: String
  , price_tetri :: Int
  }

importDatabaseService :: Database -> ImportDatabaseService
importDatabaseService db =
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
        Left violation -> throwError (error ("startImportRun unexpected violation: " <> show violation))
        Right rows -> case Array.head rows of
          Nothing -> throwError (error "startImportRun returned no row")
          Just row -> Right <$> decodeRunRow row

  , claimImportChunk: \{ source, leaseToken, now, leasedUntil } -> do
      rows <- mustWrite db ("claimImportChunk " <> source)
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

  , commitImportChunk: \input -> do
      let
        chunkTotal = Array.length input.drafts
        nowMs = toEpochMs input.now
        nextStateStr = importRunStateCode input.nextState
        chunkProductIds = map _.productId input.drafts
      result <- mustWrite db ("commitImportChunk " <> input.runId) ado
        insertedCounts <- traverse (insertDraftSql input.runId input.leaseToken nowMs) input.drafts
        updatedRows <- updateRunAfterChunkSql
          { runId: input.runId
          , leaseToken: input.leaseToken
          , nextCursor: input.nextCursor
          , nextStateStr
          , lastError: input.lastError
          , nowMs
          , chunkTotal
          , chunkProductIds
          }
        in { insertedCounts, updatedRows }
      case Array.head result.updatedRows of
        Nothing ->
          pure { outcome: CommitLeaseLost, created: 0, skipped: 0 }
        Just row -> do
          run <- decodeRunRow row
          let created = sum result.insertedCounts
          pure
            { outcome: CommitApplied run
            , created
            , skipped: max 0 (chunkTotal - created)
            }

  , cancelImportRun: \{ runId, reason, now } -> do
      rows <- mustWrite db ("cancelImportRun " <> runId)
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

  , publishDraft: \{ productId, now } -> do
      { beforeRows, updated } <- mustWrite db ("publishDraft " <> productId) ado
        beforeRows <-
          query
            "SELECT status, title, price_tetri FROM products WHERE id = ?1"
            [ toValue productId ]
            :: Batch Write (Array PublishCheckRow)
        updated <-
          execute
            """UPDATE products
            SET status = 'active', updated_at = ?2
            WHERE id = ?1
              AND status = 'draft'
              AND trim(title) <> ''
              AND price_tetri > 0"""
            [ toValue productId, toValue (toEpochMs now) ]
        in { beforeRows, updated }
      pure case Array.head beforeRows of
        Nothing -> Left PublishDraftNotFound
        Just row
          | updated > 0 -> Right unit
          | otherwise ->
              let
                status = fromMaybe ProductArchived (parseProductStatus row.status)
                price = Money row.price_tetri
              in
                case canPublishDraft { status, title: row.title, price } of
                  Left err -> Left (PublishDraftInvalid err)
                  Right unit -> Right unit
  }

-- | Inserts one Discogs draft + its categories in SQL batch order, strictly fenced by the
-- | active `lease_token` and deduplicated by `discogs_instance_id`.
insertDraftSql :: String -> String -> Number -> DraftInsertInput -> Batch Write Int
insertDraftSql runId leaseToken nowMs item = ado
  inserted <- execute
    """INSERT INTO products (
      id, slug, artist, title, label, catno, year, country, format,
      condition, sleeve_condition, price_tetri, stock,
      description_ka, description_en,
      cover_image_url, images_json, tracks_json, videos_json,
      discogs_notes, discogs_release_id, discogs_instance_id, discogs_folder_id,
      status, created_at, updated_at
    )
    SELECT
      ?1,
      CASE
        WHEN NOT EXISTS (SELECT 1 FROM products WHERE slug = ?2) THEN ?2
        WHEN NOT EXISTS (SELECT 1 FROM products WHERE slug = ?3) THEN ?3
        ELSE ?4
      END,
      ?5, ?6, ?7, ?8, ?9, ?10, ?11,
      ?12, ?13, ?14, ?15,
      ?16, ?17,
      ?18, ?19, ?20, ?21,
      ?22, ?23, ?24, ?25,
      'draft', ?26, ?26
    WHERE EXISTS (
      SELECT 1 FROM import_runs
      WHERE id = ?27 AND state = 'running' AND lease_token = ?28
    )
      AND NOT EXISTS (
        SELECT 1 FROM products WHERE discogs_instance_id = ?24
      )"""
    [ toValue item.productId
    , toValue item.draft.slugCandidates.primary
    , toValue item.draft.slugCandidates.fallbackRelease
    , toValue item.draft.slugCandidates.fallbackInstance
    , toValue item.draft.artist
    , toValue item.draft.title
    , toValue item.draft.label
    , toValue item.draft.catno
    , toValue item.draft.year
    , toValue item.draft.country
    , toValue item.draft.format
    , toValue (conditionCode item.draft.condition)
    , toValue (fromMaybe "" (map conditionCode item.draft.sleeveCondition))
    , toValue (toTetri item.draft.price)
    , toValue item.draft.stock
    , toValue item.draft.descriptionKa
    , toValue item.draft.descriptionEn
    , toValue item.draft.coverImageUrl
    , toValue (JSON.writeJSON item.draft.imageUrls)
    , toValue (JSON.writeJSON item.draft.tracks)
    , toValue (JSON.writeJSON item.draft.videos)
    , toValue item.draft.discogsNotes
    , toValue item.draft.discogsReleaseId
    , toValue item.draft.discogsInstanceId
    , toValue item.draft.discogsFolderId
    , toValue nowMs
    , toValue runId
    , toValue leaseToken
    ]
  _ <- traverse_
    ( \cat ->
        execute
          """INSERT OR IGNORE INTO categories (id, slug, name)
          SELECT ?1, ?2, ?3
          WHERE EXISTS (SELECT 1 FROM products WHERE id = ?4)"""
          [ toValue cat.id, toValue cat.slug, toValue cat.name, toValue item.productId ]
          *> execute
            """INSERT OR IGNORE INTO product_categories (product_id, category_id)
            SELECT p.id, c.id
            FROM products p
            JOIN categories c ON c.slug = ?2
            WHERE p.id = ?1"""
            [ toValue item.productId, toValue cat.slug ]
    )
    item.categoryIds
  in inserted

-- | Advances the import run's cursor, counters, state, and clears its lease in the same batch,
-- | counting newly created products via the chunk's freshly minted IDs (subquery reads
-- | `products`, never `import_runs`).
updateRunAfterChunkSql
  :: { runId :: String
     , leaseToken :: String
     , nextCursor :: String
     , nextStateStr :: String
     , lastError :: String
     , nowMs :: Number
     , chunkTotal :: Int
     , chunkProductIds :: Array String
     }
  -> Batch Write (Array ImportRunRow)
updateRunAfterChunkSql args
  | Array.null args.chunkProductIds =
      executeReturning
        """UPDATE import_runs
        SET cursor = ?2,
            state = ?3,
            active_source = CASE WHEN ?3 = 'running' THEN source ELSE NULL END,
            lease_token = NULL,
            leased_until = NULL,
            last_error = ?4,
            updated_at = ?5
        WHERE id = ?1 AND state = 'running' AND lease_token = ?6
        RETURNING id, source, username, folder_id, state, cursor,
                  processed_count, created_count, skipped_count,
                  lease_token, leased_until, last_error, started_at, updated_at"""
        [ toValue args.runId
        , toValue args.nextCursor
        , toValue args.nextStateStr
        , toValue args.lastError
        , toValue args.nowMs
        , toValue args.leaseToken
        ]
  | otherwise =
      let
        idCount = Array.length args.chunkProductIds
        placeholders = String.joinWith ", " (map (\i -> "?" <> show (7 + i)) (Array.range 1 idCount))
        createdSubquery = "(SELECT COUNT(*) FROM products WHERE id IN (" <> placeholders <> "))"
        sql =
          """UPDATE import_runs
          SET cursor = ?2,
              processed_count = processed_count + ?7,
              created_count = created_count + """ <> createdSubquery
            <>
              """,
              skipped_count = skipped_count + (?7 - """
            <> createdSubquery
            <>
              """),
              state = ?3,
              active_source = CASE WHEN ?3 = 'running' THEN source ELSE NULL END,
              lease_token = NULL,
              leased_until = NULL,
              last_error = ?4,
              updated_at = ?5
          WHERE id = ?1 AND state = 'running' AND lease_token = ?6
          RETURNING id, source, username, folder_id, state, cursor,
                    processed_count, created_count, skipped_count,
                    lease_token, leased_until, last_error, started_at, updated_at"""

        params :: Array Value
        params =
          [ toValue args.runId
          , toValue args.nextCursor
          , toValue args.nextStateStr
          , toValue args.lastError
          , toValue args.nowMs
          , toValue args.leaseToken
          , toValue args.chunkTotal
          ]
            <> map toValue args.chunkProductIds
      in
        executeReturning sql params

importQueries :: Database -> ImportQueries
importQueries db =
  { listDrafts: \{ limit, offset } -> do
      let
        safeLimit = clamp 1 100 limit
        safeOffset = max 0 offset
      { productRows, catRows } <- read db ado
        productRows <-
          query
            """SELECT p.id, p.slug, p.artist, p.title, p.label, p.catno, p.year, p.country, p.format,
                      p.condition, p.sleeve_condition, p.price_tetri, p.stock,
                      p.description_ka, p.description_en,
                      p.cover_image_url, p.images_json, p.tracks_json, p.videos_json,
                      p.discogs_notes, p.discogs_release_id, p.discogs_instance_id, p.discogs_folder_id,
                      CASE
                        WHEN p.discogs_release_id IS NULL THEN 0
                        ELSE (SELECT COUNT(*) FROM products o WHERE o.discogs_release_id = p.discogs_release_id AND o.id <> p.id)
                      END AS same_release_other_count,
                      p.status, p.created_at, p.updated_at
            FROM products p
            WHERE p.status = 'draft'
            ORDER BY p.created_at DESC, p.rowid DESC
            LIMIT ?1 OFFSET ?2"""
            [ toValue safeLimit, toValue safeOffset ]
            :: _ (Array ProductMetaRow)
        catRows <-
          query
            """SELECT pc.product_id, c.slug, c.name
            FROM product_categories pc
            JOIN categories c ON c.id = pc.category_id
            WHERE pc.product_id IN (
              SELECT id FROM products
              WHERE status = 'draft'
              ORDER BY created_at DESC, rowid DESC
              LIMIT ?1 OFFSET ?2
            )
            ORDER BY c.name ASC"""
            [ toValue safeLimit, toValue safeOffset ]
            :: _ (Array ProductCategoryJoinRow)
        in { productRows, catRows }
      let catMap = groupCategories catRows
      pure (map (\r -> assembleDraftView r (fromMaybe [] (Map.lookup r.id catMap))) productRows)

  , findDraftById: \productId -> do
      { productRows, catRows } <- read db ado
        productRows <-
          query
            """SELECT p.id, p.slug, p.artist, p.title, p.label, p.catno, p.year, p.country, p.format,
                      p.condition, p.sleeve_condition, p.price_tetri, p.stock,
                      p.description_ka, p.description_en,
                      p.cover_image_url, p.images_json, p.tracks_json, p.videos_json,
                      p.discogs_notes, p.discogs_release_id, p.discogs_instance_id, p.discogs_folder_id,
                      CASE
                        WHEN p.discogs_release_id IS NULL THEN 0
                        ELSE (SELECT COUNT(*) FROM products o WHERE o.discogs_release_id = p.discogs_release_id AND o.id <> p.id)
                      END AS same_release_other_count,
                      p.status, p.created_at, p.updated_at
            FROM products p
            WHERE p.id = ?1
            LIMIT 1"""
            [ toValue productId ]
            :: _ (Array ProductMetaRow)
        catRows <-
          query
            """SELECT pc.product_id, c.slug, c.name
            FROM product_categories pc
            JOIN categories c ON c.id = pc.category_id
            WHERE pc.product_id = ?1
            ORDER BY c.name ASC"""
            [ toValue productId ]
            :: _ (Array ProductCategoryJoinRow)
        in { productRows, catRows }
      let catMap = groupCategories catRows
      pure (map (\r -> assembleDraftView r (fromMaybe [] (Map.lookup r.id catMap))) (Array.head productRows))

  , updateDraft: \input ->
      case validateDraftUpdate input of
        Left err -> pure (Left err)
        Right validated -> do
          let
            nowMs = toEpochMs input.now
            yearProvided = case input.year of
              Nothing -> 0
              Just _ -> 1

            yearValue :: Maybe Int
            yearValue = join input.year
            updateBatch = ado
              existingRows <-
                query
                  "SELECT status FROM products WHERE id = ?1"
                  [ toValue input.id ]
                  :: Batch Write (Array { status :: String })
              updated <-
                execute
                  """UPDATE products
                  SET slug = COALESCE(?2, slug),
                      artist = COALESCE(?3, artist),
                      title = COALESCE(?4, title),
                      label = COALESCE(?5, label),
                      catno = COALESCE(?6, catno),
                      year = CASE WHEN ?7 = 1 THEN ?8 ELSE year END,
                      country = COALESCE(?9, country),
                      format = COALESCE(?10, format),
                      condition = COALESCE(?11, condition),
                      sleeve_condition = COALESCE(?12, sleeve_condition),
                      price_tetri = COALESCE(?13, price_tetri),
                      stock = COALESCE(?14, stock),
                      description_ka = COALESCE(?15, description_ka),
                      description_en = COALESCE(?16, description_en),
                      cover_image_url = COALESCE(?17, cover_image_url),
                      images_json = COALESCE(?18, images_json),
                      tracks_json = COALESCE(?19, tracks_json),
                      updated_at = ?20
                  WHERE id = ?1 AND status = 'draft'"""
                  [ toValue input.id
                  , toValue validated.slug
                  , toValue (map trimAscii input.artist)
                  , toValue (map trimAscii input.title)
                  , toValue (map trimAscii input.label)
                  , toValue (map trimAscii input.catno)
                  , toValue yearProvided
                  , toValue yearValue
                  , toValue (map trimAscii input.country)
                  , toValue (map trimAscii input.format)
                  , toValue validated.condition
                  , toValue validated.sleeveCondition
                  , toValue input.priceTetri
                  , toValue input.stock
                  , toValue input.descriptionKa
                  , toValue input.descriptionEn
                  , toValue (map trimAscii input.coverImageUrl)
                  , toValue (map JSON.writeJSON input.imageUrls)
                  , toValue (map JSON.writeJSON input.tracks)
                  , toValue nowMs
                  ]
              _ <- case validated.categories of
                Nothing -> pure unit
                Just cats ->
                  execute
                    """DELETE FROM product_categories
                    WHERE product_id = ?1
                      AND EXISTS (SELECT 1 FROM products WHERE id = ?1 AND status = 'draft')"""
                    [ toValue input.id ]
                    *> traverse_
                      ( \cat ->
                          execute
                            """INSERT OR IGNORE INTO categories (id, slug, name)
                            SELECT ?1, ?2, ?3
                            WHERE EXISTS (SELECT 1 FROM products WHERE id = ?4 AND status = 'draft')"""
                            [ toValue cat.id, toValue cat.slug, toValue cat.name, toValue input.id ]
                            *> execute
                              """INSERT OR IGNORE INTO product_categories (product_id, category_id)
                              SELECT p.id, c.id
                              FROM products p
                              JOIN categories c ON c.slug = ?2
                              WHERE p.id = ?1 AND p.status = 'draft'"""
                              [ toValue input.id, toValue cat.slug ]
                      )
                      cats
              in { existingRows, updated }
          write db updateBatch >>= case _ of
            Left (Unique "products.slug") -> pure (Left DraftSlugTaken)
            Left (Check "products_price_bounds") -> pure (Left (DraftInvalidField "priceTetri out of bounds"))
            Left (Check "stock_non_negative") -> pure (Left (DraftInvalidField "stock must be non-negative"))
            Left violation -> throwError (error ("updateDraft unexpected violation: " <> show violation))
            Right { existingRows, updated } ->
              case Array.head existingRows of
                Nothing -> pure (Left DraftNotFound)
                Just { status }
                  | updated == 0 && status /= "draft" -> pure (Left (DraftNotEditable status))
                  | otherwise ->
                      (importQueries db).findDraftById input.id <#> case _ of
                        Nothing -> Left DraftNotFound
                        Just view -> Right view

  , listCategories:
      read db
        ( query
            """SELECT c.id, c.slug, c.name,
                      COALESCE(SUM(CASE WHEN p.status = 'active' THEN 1 ELSE 0 END), 0) AS activeCount,
                      COALESCE(SUM(CASE WHEN p.status = 'draft' THEN 1 ELSE 0 END), 0) AS draftCount
            FROM categories c
            LEFT JOIN product_categories pc ON pc.category_id = c.id
            LEFT JOIN products p ON p.id = pc.product_id
            GROUP BY c.id, c.slug, c.name
            ORDER BY activeCount DESC, draftCount DESC, c.name ASC"""
            []
            :: _ (Array CategorySummary)
        )
  }

validateDraftUpdate
  :: UpdateDraftInput
  -> Either DraftUpdateError
       { slug :: Maybe String
       , condition :: Maybe String
       , sleeveCondition :: Maybe String
       , categories :: Maybe (Array { id :: String, slug :: String, name :: String })
       }
validateDraftUpdate input = do
  slug <- case input.slug of
    Nothing -> Right Nothing
    Just raw ->
      let
        s = slugify raw
      in
        if s == "" then Left (DraftInvalidField "slug must not be empty") else Right (Just s)
  condition <- case input.condition of
    Nothing -> Right Nothing
    Just raw ->
      let
        trimmed = trimAscii raw
      in
        if trimmed == "" then Right (Just "")
        else case parseCondition trimmed of
          Nothing -> Left (DraftInvalidField ("invalid condition: " <> raw))
          Just c -> Right (Just (conditionCode c))
  sleeveCondition <- case input.sleeveCondition of
    Nothing -> Right Nothing
    Just raw ->
      let
        trimmed = trimAscii raw
      in
        if trimmed == "" then Right (Just "")
        else case parseCondition trimmed of
          Nothing -> Left (DraftInvalidField ("invalid sleeveCondition: " <> raw))
          Just c -> Right (Just (conditionCode c))
  _ <- case input.title of
    Nothing -> Right unit
    Just raw
      | trimAscii raw == "" -> Left (DraftInvalidField "title must not be empty")
      | otherwise -> Right unit
  _ <- case input.year of
    Just (Just y) | y < 1877 || y > 2100 ->
      Left (DraftInvalidField "year must be between 1877 and 2100")
    _ -> Right unit
  _ <- case input.coverImageUrl of
    Nothing -> Right unit
    Just raw
      | trimAscii raw == "" || isHttpUrl raw -> Right unit
      | otherwise -> Left (DraftInvalidField "coverImageUrl must be an http(s) URL")
  _ <- case input.imageUrls of
    Nothing -> Right unit
    Just urls
      | Array.all isHttpUrl urls -> Right unit
      | otherwise -> Left (DraftInvalidField "imageUrls must contain only http(s) URLs")
  _ <- case input.tracks of
    Nothing -> Right unit
    Just trs
      | Array.all
          ( \t -> case t.youtubeUrl of
              Nothing -> true
              Just u -> trimAscii u == "" || isHttpUrl u
          )
          trs -> Right unit
      | otherwise -> Left (DraftInvalidField "track youtubeUrl must be an http(s) URL")
  _ <- case input.priceTetri of
    Nothing -> Right unit
    Just p -> case fromTetri p of
      Nothing -> Left (DraftInvalidField "priceTetri out of bounds")
      Just _ -> Right unit
  _ <- case input.stock of
    Nothing -> Right unit
    Just st
      | st < 0 -> Left (DraftInvalidField "stock must be non-negative")
      | otherwise -> Right unit
  let
    categories = map dedupBySlug input.categories
  Right { slug, condition, sleeveCondition, categories }
  where
  dedupBySlug =
    foldl
      ( \acc c ->
          let
            cleanName = trimAscii c.name
            s = slugify cleanName
          in
            if cleanName == "" || s == "" || Array.any (\x -> x.slug == s) acc then
              acc
            else
              Array.snoc acc { id: c.id, slug: s, name: cleanName }
      )
      []

groupCategories :: Array ProductCategoryJoinRow -> Map String (Array DraftCategory)
groupCategories =
  foldl
    ( \acc row ->
        Map.alter
          (\existing -> Just (Array.snoc (fromMaybe [] existing) { slug: row.slug, name: row.name }))
          row.product_id
          acc
    )
    Map.empty

assembleDraftView :: ProductMetaRow -> Array DraftCategory -> DraftProductView
assembleDraftView r categories =
  { id: r.id
  , slug: r.slug
  , artist: r.artist
  , title: r.title
  , label: r.label
  , catno: r.catno
  , year: r.year
  , country: r.country
  , format: r.format
  , condition: r.condition
  , sleeveCondition: r.sleeve_condition
  , priceTetri: r.price_tetri
  , stock: r.stock
  , descriptionKa: r.description_ka
  , descriptionEn: r.description_en
  , coverImageUrl: r.cover_image_url
  , imageUrls: decodeJsonDefault [] r.images_json
  , tracks: decodeJsonDefault [] r.tracks_json
  , videos: decodeJsonDefault [] r.videos_json
  , categories
  , discogsNotes: r.discogs_notes
  , discogsReleaseId: r.discogs_release_id
  , discogsInstanceId: r.discogs_instance_id
  , discogsFolderId: r.discogs_folder_id
  , existingSameReleaseCount: r.same_release_other_count
  , status: r.status
  , createdAt: Timestamp r.created_at
  , updatedAt: Timestamp r.updated_at
  }

decodeJsonDefault :: forall a. JSON.ReadForeign a => a -> String -> a
decodeJsonDefault fallback raw = case JSON.readJSON raw of
  Right val -> val
  Left _ -> fallback

importRunStateCode :: ImportRunState -> String
importRunStateCode = case _ of
  ImportRunning -> "running"
  ImportCompleted -> "completed"
  ImportFailed -> "failed"

parseImportRunState :: String -> Either String ImportRunState
parseImportRunState = case _ of
  "running" -> Right ImportRunning
  "completed" -> Right ImportCompleted
  "failed" -> Right ImportFailed
  other -> Left ("unknown import_runs.state: " <> other)

decodeRunRow :: ImportRunRow -> Aff ImportRunRecord
decodeRunRow row = case parseImportRunState row.state of
  Left err -> throwError (error err)
  Right state ->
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
mustWrite db label batch =
  write db batch >>= case _ of
    Right a -> pure a
    Left violation -> throwError (error (label <> " unexpected violation: " <> show violation))
