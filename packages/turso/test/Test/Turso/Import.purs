-- | Phase 4 SQL integration tests against real `sqld` verifying `0002_discogs_import`,
-- | single-runner concurrency, lease fencing, resumable chunking, exact re-import idempotence,
-- | duplicate-release slug fallback, draft editing, publish guard, and draft checkout blocking.
module Test.Turso.Import
  ( spec
  ) where

import Prelude

import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff (Aff, throwError)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref as Ref
import Morevi.Discogs (DiscogsDraftSource, PublishError(..))
import Morevi.Fulfilment (Fulfilment(..))
import Morevi.Language (Language(..))
import Morevi.Money (Money(..))
import Morevi.Shop.Import
  ( CommitChunkOutcome(..)
  , FetchChunkOutcome(..)
  , ImportRunState(..)
  , ImportServices
  , PublishDraftError(..)
  , StartImportError(..)
  , StepImportResult(..)
  , cancelDiscogsImport
  , publishDraftProduct
  , startDiscogsImport
  , stepDiscogsImport
  )
import Morevi.Shop.Types (ReserveBatchError(..))
import Morevi.Time (Timestamp(..))
import Morevi.Time as Time
import Test.Spec (Spec, before_, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Turso (Database, execute, query, read, write)
import Turso.Import (DraftUpdateError(..), importDatabaseService, importQueries)
import Turso.Migrations (migrate)
import Turso.Shop (databaseService)

spec :: Database -> Spec Unit
spec db = before_ (resetImportSchema db) $ describe "Turso.Import (sqld)" do
  it "enforces single active Discogs run under 10 concurrent starts" do
    { services } <- mkSqldImportServices db threeSources 2
    results <- parTraverse
      (\_ -> startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" })
      (Array.range 1 10)
    let
      started = Array.filter
        ( case _ of
            Right _ -> true
            Left _ -> false
        )
        results
      alreadyRunning = Array.filter (_ == Left ImportAlreadyRunning) results
    Array.length started `shouldEqual` 1
    Array.length alreadyRunning `shouldEqual` 9

  it "enforces single chunk lease and fences a stale worker commit after lease takeover" do
    let importDb = importDatabaseService db
    let t0 = Timestamp 1_766_500_000_000.0
    startRes <- importDb.startImportRun
      { id: "run-lease-1"
      , source: "discogs"
      , username: "MoreviTBS"
      , folderId: 7
      , initialCursor: "0"
      , now: t0
      }
    case startRes of
      Left err -> fail ("start failed: " <> show err)
      Right _ -> pure unit

    -- Two concurrent claims at t0 -> only one succeeds!
    claims <- parTraverse
      ( \tok -> importDb.claimImportChunk
          { source: "discogs"
          , leaseToken: tok
          , now: t0
          , leasedUntil: Time.addDuration t0 (Time.minutes 5.0)
          }
      )
      [ "lease-a", "lease-b" ]
    let won = Array.catMaybes claims
    Array.length won `shouldEqual` 1
    let firstToken = fromMaybe "" (Array.head won >>= _.leaseToken)

    -- Advance past 5-minute lease -> a new worker steals the lease with "lease-c".
    let tExpired = Time.addDuration t0 (Time.minutes 6.0)
    secondClaim <- importDb.claimImportChunk
      { source: "discogs"
      , leaseToken: "lease-c"
      , now: tExpired
      , leasedUntil: Time.addDuration tExpired (Time.minutes 5.0)
      }
    (secondClaim >>= _.leaseToken) `shouldEqual` Just "lease-c"

    -- Stale first worker tries to commit -> fenced with CommitLeaseLost, inserts 0 rows!
    staleCommit <- importDb.commitImportChunk
      { runId: "run-lease-1"
      , leaseToken: firstToken
      , drafts: []
      , nextCursor: "99"
      , nextState: ImportCompleted
      , lastError: ""
      , now: tExpired
      }
    staleCommit.outcome `shouldEqual` CommitLeaseLost
    staleCommit.created `shouldEqual` 0

    -- Active run is still running with cursor "0" and lease "lease-c".
    active <- importDb.findActiveImportRun "discogs"
    map _.cursor active `shouldEqual` Just "0"
    (active >>= _.leaseToken) `shouldEqual` Just "lease-c"

  it "imports multi-chunk folder as drafts, keeps images/videos/categories, and re-importing changes nothing" do
    { services } <- mkSqldImportServices db threeSources 2
    let queries = importQueries db
    let shopDb = databaseService db

    startRes <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
    case startRes of
      Left err -> fail ("start1 failed: " <> show err)
      Right _ -> pure unit

    -- Tick 1 imports 2 drafts, pauses with cursor "2"; Tick 2 finishes 3rd draft.
    s1 <- stepDiscogsImport services
    s2 <- stepDiscogsImport services
    case s1, s2 of
      StepProgressed r1, StepProgressed r2 -> do
        r1.chunkCreated `shouldEqual` 2
        r1.chunkSkipped `shouldEqual` 0
        r1.run.state `shouldEqual` ImportRunning
        r2.chunkCreated `shouldEqual` 1
        r2.chunkSkipped `shouldEqual` 0
        r2.run.state `shouldEqual` ImportCompleted
        r2.run.createdCount `shouldEqual` 3
      _, _ -> fail ("unexpected step results: " <> show s1 <> " / " <> show s2)

    drafts <- queries.listDrafts { limit: 20, offset: 0 }
    Array.length drafts `shouldEqual` 3

    -- Verify parsed `.99` prices, stock, cleaned artist/label, cover image, YouTube link, and categories.
    case Array.find (\d -> d.discogsInstanceId == Just 9001) drafts of
      Nothing -> fail "missing instance 9001"
      Just d -> do
        d.artist `shouldEqual` "Björk"
        d.label `shouldEqual` "One Little Indian"
        d.catno `shouldEqual` "TPLP71"
        d.priceTetri `shouldEqual` 7999
        d.stock `shouldEqual` 1
        d.condition `shouldEqual` "Near Mint (NM or M-)"
        d.coverImageUrl `shouldEqual` "https://img.example/101-primary.jpg"
        d.imageUrls `shouldEqual` [ "https://img.example/101-primary.jpg", "https://img.example/101-secondary.jpg" ]
        map _.youtubeUrl d.tracks `shouldEqual` [ Just "https://www.youtube.com/watch?v=hunter123" ]
        map _.slug d.categories `shouldEqual` [ "electronic", "idm" ]

    -- Drafts cannot be checked out (order_lines CHECK product_status = 'active').
    let mDraft9001 = Array.find (\d -> d.discogsInstanceId == Just 9001) drafts
    case mDraft9001 of
      Nothing -> fail "missing draft 9001"
      Just d -> do
        reserveRes <- shopDb.reserveOrder
          { id: "ord-draft-block"
          , orderNumber: "MRV-DRAFT1"
          , accessToken: "tok-draft-1"
          , browserId: "brw-draft-1"
          , customerEmail: "buyer@example.com"
          , language: Ka
          , fulfilment: Pickup
          , lines: [ { productId: d.id, unitPrice: Money 7999, quantity: 1 } ]
          , total: Money 7999
          , bankIdempotencyKey: "ikey-draft-1"
          , createdAt: Timestamp 1_766_500_000_000.0
          }
        reserveRes `shouldEqual` Left ProductMissing

    -- Edit 9001's title & price, publish 9002 to active, archive 9003 in DB.
    case Array.find (\d -> d.discogsInstanceId == Just 9001) drafts of
      Nothing -> fail "missing 9001"
      Just d -> do
        upd <- queries.updateDraft
          { id: d.id
          , slug: Nothing
          , artist: Nothing
          , title: Just "Homogenic (Edited)"
          , label: Nothing
          , catno: Nothing
          , year: Nothing
          , country: Nothing
          , format: Nothing
          , condition: Nothing
          , sleeveCondition: Nothing
          , priceTetri: Just 9500
          , stock: Nothing
          , descriptionKa: Just "განახლებული"
          , descriptionEn: Just "Updated"
          , coverImageUrl: Nothing
          , imageUrls: Nothing
          , tracks: Nothing
          , categories: Just [ { id: "cat-custom", name: "Icelandic" } ]
          , now: Timestamp 1_766_500_050_000.0
          }
        case upd of
          Left err -> fail ("updateDraft failed: " <> show err)
          Right v -> do
            v.title `shouldEqual` "Homogenic (Edited)"
            v.priceTetri `shouldEqual` 9500
            map _.slug v.categories `shouldEqual` [ "icelandic" ]

    case Array.find (\d -> d.discogsInstanceId == Just 9002) drafts of
      Nothing -> fail "missing 9002"
      Just d -> do
        pub <- publishDraftProduct services d.id
        pub `shouldEqual` Right unit

    -- Snapshot full products + categories + product_categories before re-import.
    snapBefore <- snapshotCatalogue db

    -- Re-import the exact same folder -> 0 created, 3 skipped, snapshot completely unchanged!
    start2 <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
    case start2 of
      Left err -> fail ("start2 failed: " <> show err)
      Right _ -> pure unit
    re1 <- stepDiscogsImport services
    re2 <- stepDiscogsImport services
    case re1, re2 of
      StepProgressed r1, StepProgressed r2 -> do
        r1.chunkCreated `shouldEqual` 0
        r1.chunkSkipped `shouldEqual` 2
        r2.chunkCreated `shouldEqual` 0
        r2.chunkSkipped `shouldEqual` 1
        r2.run.state `shouldEqual` ImportCompleted
        r2.run.createdCount `shouldEqual` 0
        r2.run.skippedCount `shouldEqual` 3
      _, _ -> fail ("unexpected re-import results: " <> show re1 <> " / " <> show re2)

    snapAfter <- snapshotCatalogue db
    snapAfter `shouldEqual` snapBefore

  it "handles duplicate release instances with collision-free slugs, publish guards, and admin cancel" do
    let
      twoCopies =
        [ sampleSource 555 8001 "Björk" "Homogenic" "Near Mint (NM or M-)" "100"
        , sampleSource 555 8002 "Björk" "Homogenic" "Very Good Plus (VG+)" ""
        ]
    { services, invalidationsRef } <- mkSqldImportServices db twoCopies 10
    let queries = importQueries db

    _ <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
    _ <- stepDiscogsImport services

    drafts <- queries.listDrafts { limit: 20, offset: 0 }
    Array.length drafts `shouldEqual` 2
    Array.sort (map _.slug drafts) `shouldEqual` [ "bjork-homogenic", "bjork-homogenic-555" ]
    -- Both report existingSameReleaseCount = 1 so admin sees the sibling copy!
    map _.existingSameReleaseCount drafts `shouldEqual` [ 1, 1 ]

    -- Unpriced draft (8002) cannot be published until price > 0.
    case Array.find (\d -> d.discogsInstanceId == Just 8002) drafts of
      Nothing -> fail "missing 8002"
      Just d -> do
        d.priceTetri `shouldEqual` 0
        pubBlocked <- publishDraftProduct services d.id
        pubBlocked `shouldEqual` Left (PublishDraftInvalid PublishPriceRequired)
        -- Trying to collide slug with the other draft returns DraftSlugTaken.
        badSlug <- queries.updateDraft
          { id: d.id
          , slug: Just "bjork-homogenic"
          , artist: Nothing
          , title: Nothing
          , label: Nothing
          , catno: Nothing
          , year: Nothing
          , country: Nothing
          , format: Nothing
          , condition: Nothing
          , sleeveCondition: Nothing
          , priceTetri: Nothing
          , stock: Nothing
          , descriptionKa: Nothing
          , descriptionEn: Nothing
          , coverImageUrl: Nothing
          , imageUrls: Nothing
          , tracks: Nothing
          , categories: Nothing
          , now: Timestamp 1_766_500_060_000.0
          }
        badSlug `shouldEqual` Left DraftSlugTaken
        -- Reject unsafe javascript: URLs and blank title in updateDraft.
        badUrl <- queries.updateDraft
          { id: d.id
          , slug: Nothing
          , artist: Nothing
          , title: Nothing
          , label: Nothing
          , catno: Nothing
          , year: Nothing
          , country: Nothing
          , format: Nothing
          , condition: Nothing
          , sleeveCondition: Nothing
          , priceTetri: Nothing
          , stock: Nothing
          , descriptionKa: Nothing
          , descriptionEn: Nothing
          , coverImageUrl: Just "javascript:alert(1)"
          , imageUrls: Nothing
          , tracks: Nothing
          , categories: Nothing
          , now: Timestamp 1_766_500_065_000.0
          }
        badUrl `shouldEqual` Left (DraftInvalidField "coverImageUrl must be an http(s) URL")
        -- Set valid price -> publish succeeds and invalidates cache tags!
        _ <- queries.updateDraft
          { id: d.id
          , slug: Nothing
          , artist: Nothing
          , title: Nothing
          , label: Nothing
          , catno: Nothing
          , year: Nothing
          , country: Nothing
          , format: Nothing
          , condition: Nothing
          , sleeveCondition: Nothing
          , priceTetri: Just 5999
          , stock: Nothing
          , descriptionKa: Nothing
          , descriptionEn: Nothing
          , coverImageUrl: Nothing
          , imageUrls: Nothing
          , tracks: Nothing
          , categories: Nothing
          , now: Timestamp 1_766_500_070_000.0
          }
        pubOk <- publishDraftProduct services d.id
        pubOk `shouldEqual` Right unit
        invs <- liftEffect (Ref.read invalidationsRef)
        invs `shouldEqual` [ [ d.id ] ]

        -- Editing an already-published product via updateDraft returns DraftNotEditable.
        editActive <- queries.updateDraft
          { id: d.id
          , slug: Nothing
          , artist: Nothing
          , title: Just "No"
          , label: Nothing
          , catno: Nothing
          , year: Nothing
          , country: Nothing
          , format: Nothing
          , condition: Nothing
          , sleeveCondition: Nothing
          , priceTetri: Nothing
          , stock: Nothing
          , descriptionKa: Nothing
          , descriptionEn: Nothing
          , coverImageUrl: Nothing
          , imageUrls: Nothing
          , tracks: Nothing
          , categories: Nothing
          , now: Timestamp 1_766_500_080_000.0
          }
        editActive `shouldEqual` Left (DraftNotEditable "active")

    -- Start & cancel a run releases active_source immediately.
    start3 <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
    case start3 of
      Left err -> fail ("start3 failed: " <> show err)
      Right run -> do
        cancelled <- cancelDiscogsImport services { runId: run.id, reason: "Admin aborted" }
        map _.state cancelled `shouldEqual` Just ImportFailed
        map _.lastError cancelled `shouldEqual` Just "Admin aborted"
        start4 <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
        case start4 of
          Right _ -> pure unit
          Left err -> fail ("expected fresh start after cancel, got: " <> show err)

sampleSource :: Int -> Int -> String -> String -> String -> String -> DiscogsDraftSource
sampleSource releaseId instanceId artist title cond notePrice =
  { releaseId
  , instanceId
  , folderId: 7
  , title
  , year: Just 1997
  , country: Just "UK"
  , artists: [ { name: artist, anv: Nothing, join: Nothing } ]
  , labels: [ { name: "One Little Indian (2)", catno: Just "TPLP71" } ]
  , formats: [ { name: "Vinyl", qty: Just "1", text: Just "180g", descriptions: [ "LP" ] } ]
  , genres: [ "Electronic" ]
  , styles: [ "IDM" ]
  , notes:
      [ { fieldId: 1, value: cond }
      , { fieldId: 3, value: notePrice }
      ]
  , tracklist: [ { position: "A1", title: "Hunter", duration: "4:15", trackType: Just "track" } ]
  , images:
      [ { imageType: "secondary", uri: "https://img.example/" <> show releaseId <> "-secondary.jpg" }
      , { imageType: "primary", uri: "https://img.example/" <> show releaseId <> "-primary.jpg" }
      ]
  , coverImage: Just ("https://img.example/" <> show releaseId <> "-cover.jpg")
  , thumb: Nothing
  , videos: [ { uri: "https://www.youtube.com/watch?v=hunter123", title: artist <> " - HUNTER (Official)" } ]
  }

threeSources :: Array DiscogsDraftSource
threeSources =
  [ sampleSource 101 9001 "Björk (2)" "Homogenic" "Near Mint (NM or M-)" "80"
  , sampleSource 102 9002 "Aphex Twin" "SAW 85-92" "Mint (M)" "120 x2"
  , sampleSource 103 9003 "Boards Of Canada" "Geogaddi" "Very Good Plus (VG+)" ""
  ]

mkSqldImportServices
  :: Database
  -> Array DiscogsDraftSource
  -> Int
  -> Aff { services :: ImportServices, invalidationsRef :: Ref.Ref (Array (Array String)) }
mkSqldImportServices db items chunkSize = do
  seqRef <- liftEffect (Ref.new 0)
  clockRef <- liftEffect (Ref.new (Timestamp 1_766_500_000_000.0))
  invalidationsRef <- liftEffect (Ref.new [])
  let
    nextId prefix = liftEffect do
      n <- Ref.modify (_ + 1) seqRef
      pure (prefix <> "-" <> show n)

    services :: ImportServices
    services =
      { db: importDatabaseService db
      , discogs:
          { fetchChunk: \{ cursor } -> do
              let
                offset = fromMaybe 0 (Int.fromString cursor)
                slice = Array.take chunkSize (Array.drop offset items)
                nextOffset = offset + Array.length slice
                outcome =
                  if nextOffset >= Array.length items then FetchCompleted
                  else FetchPausedRetryable "chunk_budget"
              pure { items: slice, nextCursor: show nextOffset, outcome }
          }
      , clock: { now: liftEffect (Ref.read clockRef) }
      , ids:
          { newRunId: nextId "run"
          , newLeaseToken: nextId "lease"
          , newProductId: nextId "prod"
          , newCategoryId: nextId "cat"
          }
      , cache:
          { invalidateProducts: \pids ->
              liftEffect $ Ref.modify_ (\xs -> Array.snoc xs pids) invalidationsRef
          }
      }
  pure { services, invalidationsRef }

snapshotCatalogue
  :: Database
  -> Aff
       { products :: Array { id :: String, slug :: String, title :: String, price_tetri :: Int, stock :: Int, status :: String }
       , categories :: Array { slug :: String, name :: String }
       , links :: Array { product_id :: String, category_id :: String }
       }
snapshotCatalogue db = read db ado
  products <-
    query
      "SELECT id, slug, title, price_tetri, stock, status FROM products ORDER BY id ASC"
      []
  categories <-
    query
      "SELECT slug, name FROM categories ORDER BY slug ASC"
      []
  links <-
    query
      "SELECT product_id, category_id FROM product_categories ORDER BY product_id ASC, category_id ASC"
      []
  in { products, categories, links }

resetImportSchema :: Database -> Aff Unit
resetImportSchema db = do
  migrate db
  res <- write db $ traverse_ (\sql -> execute sql [])
    [ "DELETE FROM product_categories"
    , "DELETE FROM categories"
    , "DELETE FROM shop_alerts"
    , "DELETE FROM outbox"
    , "DELETE FROM order_lines"
    , "DELETE FROM orders"
    , "DELETE FROM import_runs"
    , "DELETE FROM products"
    ]
  case res of
    Right _ -> pure unit
    Left violation -> throwError (error ("resetImportSchema failed: " <> show violation))
