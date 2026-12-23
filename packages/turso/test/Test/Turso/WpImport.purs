-- | Live `sqld` integration tests for Phase 5 `Turso.WpImport` & `0003_wordpress_import`:
-- | concurrent starts, stale lease fencing, multi-stage products/customers/legacy_orders
-- | migration, strict isolation of `legacy_orders` from `orders`/`products.stock`,
-- | `301` `url_redirects` lookup & safety, and idempotent re-imports.
module Test.Turso.WpImport (spec) where

import Prelude

import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Traversable (sequence)
import Effect.Aff (Aff, throwError)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref as Ref
import Morevi.Shop.Import
  ( CommitChunkOutcome(..)
  , FetchChunkOutcome(..)
  , ImportRunState(..)
  , StartImportError(..)
  , StepImportResult(..)
  , importLeaseDuration
  )
import Morevi.Shop.WpImport
  ( WpImportServices
  , startWordPressImport
  , stepWordPressImport
  , wordpressImportSource
  )
import Morevi.Time (Timestamp(..))
import Morevi.Time as Time
import Morevi.WordPress (WpCustomerSource, WpOrderSource, WpProductSource)
import Test.Spec (Spec, before_, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Turso (Database, execute, query, read, write)
import Turso.Migrations (migrate)
import Turso.WpImport (listRedirects, lookupRedirect, wpImportDatabaseService)

spec :: Database -> Spec Unit
spec db = before_ (resetSchema db) $ describe "Turso.WpImport (sqld)" do
  it "enforces single active WordPress run under 10 concurrent starts without blocking Discogs" do
    let wpDb = wpImportDatabaseService db
    now <- pure (Timestamp 1_766_500_000_000.0)
    results <- parTraverse
      ( \n ->
          wpDb.startImportRun
            { id: "wp-run-" <> show n
            , source: wordpressImportSource
            , username: "https://morevi.ge"
            , folderId: 0
            , initialCursor: "0"
            , now
            }
      )
      (Array.range 1 10)
    let
      okCount = Array.length (Array.filter isRight results)
      conflictCount = Array.length (Array.filter (_ == Left ImportAlreadyRunning) results)
    okCount `shouldEqual` 1
    conflictCount `shouldEqual` 9

    -- Starting a Discogs run at the same time must still succeed (`active_source` is per-source).
    discogsRes <- wpDb.startImportRun
      { id: "discogs-run-1"
      , source: "discogs"
      , username: "MoreviTBS"
      , folderId: 1
      , initialCursor: "0"
      , now
      }
    isRight discogsRes `shouldEqual` true

  it "imports products, customers, legacy_orders, and 301 redirects, leaves stock/orders untouched, and makes re-import a no-op" do
    clockRef <- liftEffect (Ref.new (Timestamp 1_766_500_000_000.0))
    seqRef <- liftEffect (Ref.new 0)
    invalidationsRef <- liftEffect (Ref.new ([] :: Array (Array String)))
    let
      svc = mkTestServices db clockRef seqRef invalidationsRef

    started <- startWordPressImport svc { host: "https://morevi.ge", initialCursor: "products" }
    isRight started `shouldEqual` true

    r1 <- stepWordPressImport svc
    case r1 of
      StepProgressed p -> do
        p.chunkCreated `shouldEqual` 2
        p.run.state `shouldEqual` ImportRunning
      other -> show other `shouldEqual` "StepProgressed products"

    r2 <- stepWordPressImport svc
    case r2 of
      StepProgressed p -> do
        p.chunkCreated `shouldEqual` 1
        p.run.state `shouldEqual` ImportRunning
      other -> show other `shouldEqual` "StepProgressed customers"

    r3 <- stepWordPressImport svc
    case r3 of
      StepProgressed p -> do
        p.chunkCreated `shouldEqual` 1
        p.run.state `shouldEqual` ImportCompleted
      other -> show other `shouldEqual` "StepProgressed orders"

    -- Verify products imported cleanly with parsed Georgian short_description & stock untouched by legacy_orders
    prodRows <- read db
      ( query
          "SELECT slug, artist, title, label, catno, year, condition, price_tetri, stock, status, legacy_wp_id FROM products ORDER BY legacy_wp_id ASC"
          []
          :: _ (Array { slug :: String, artist :: String, title :: String, label :: String, catno :: String, year :: Maybe Int, condition :: String, price_tetri :: Int, stock :: Int, status :: String, legacy_wp_id :: Maybe Int })
      )
    Array.length prodRows `shouldEqual` 2
    case Array.index prodRows 0 of
      Nothing -> "missing prod 0" `shouldEqual` "present"
      Just p0 -> do
        p0.slug `shouldEqual` "bjork-homogenic"
        p0.artist `shouldEqual` "Björk"
        p0.title `shouldEqual` "Homogenic"
        p0.label `shouldEqual` "One Little Indian"
        p0.catno `shouldEqual` "TPLP71"
        p0.year `shouldEqual` Just 1997
        p0.condition `shouldEqual` "Near Mint (NM or M-)"
        p0.price_tetri `shouldEqual` 7999
        p0.stock `shouldEqual` 2
        p0.status `shouldEqual` "active"

    -- Unpriced published product must be demoted to draft
    case Array.index prodRows 1 of
      Nothing -> "missing prod 1" `shouldEqual` "present"
      Just p1 -> do
        p1.status `shouldEqual` "draft"
        p1.price_tetri `shouldEqual` 0

    -- Verify live orders/outbox/shop_alerts are completely empty while legacy_orders has the archived order
    counts <- read db ado
      liveOrders <- query "SELECT COUNT(*) AS n FROM orders" [] :: _ (Array { n :: Int })
      outbox <- query "SELECT COUNT(*) AS n FROM outbox" [] :: _ (Array { n :: Int })
      alerts <- query "SELECT COUNT(*) AS n FROM shop_alerts" [] :: _ (Array { n :: Int })
      legacy <- query "SELECT COUNT(*) AS n FROM legacy_orders" [] :: _ (Array { n :: Int })
      custs <- query "SELECT COUNT(*) AS n FROM customers" [] :: _ (Array { n :: Int })
      in { liveOrders, outbox, alerts, legacy, custs }
    (map _.n counts.liveOrders) `shouldEqual` [ 0 ]
    (map _.n counts.outbox) `shouldEqual` [ 0 ]
    (map _.n counts.alerts) `shouldEqual` [ 0 ]
    (map _.n counts.legacy) `shouldEqual` [ 1 ]
    (map _.n counts.custs) `shouldEqual` [ 1 ]

    -- Verify 301 redirects resolve normalized paths (including trailing slashes and query strings)
    lookupRedirect db "/product/bjork-homogenic/" >>= shouldEqual
      (Just { oldPath: "/product/bjork-homogenic", newPath: "/records/bjork-homogenic", statusCode: 301 })
    lookupRedirect db "https://morevi.ge/en/product/bjork-homogenic/?utm=1" >>= shouldEqual
      (Just { oldPath: "/en/product/bjork-homogenic", newPath: "/en/records/bjork-homogenic", statusCode: 301 })
    lookupRedirect db "/product-category/electronic/" >>= shouldEqual
      (Just { oldPath: "/product-category/electronic", newPath: "/?category=electronic", statusCode: 301 })
    lookupRedirect db "/shop/" >>= shouldEqual
      (Just { oldPath: "/shop", newPath: "/", statusCode: 301 })
    lookupRedirect db "/my-account" >>= shouldEqual
      (Just { oldPath: "/my-account", newPath: "/profile", statusCode: 301 })

    -- Re-importing the exact same WordPress data must create 0 new rows and keep all counts identical.
    redirsBefore <- listRedirects db { limit: 100 }
    started2 <- startWordPressImport svc { host: "https://morevi.ge", initialCursor: "products" }
    isRight started2 `shouldEqual` true
    r2_1 <- stepWordPressImport svc
    r2_2 <- stepWordPressImport svc
    r2_3 <- stepWordPressImport svc
    case r2_1, r2_2, r2_3 of
      StepProgressed a, StepProgressed b, StepProgressed c -> do
        a.chunkCreated `shouldEqual` 0
        b.chunkCreated `shouldEqual` 0
        c.chunkCreated `shouldEqual` 0
        c.run.state `shouldEqual` ImportCompleted
      _, _, _ -> "re-import failed" `shouldEqual` "ok"
    redirsAfter <- listRedirects db { limit: 100 }
    Array.length redirsAfter `shouldEqual` Array.length redirsBefore

  it "fences a stale worker commit after 5-minute lease expiration" do
    let wpDb = wpImportDatabaseService db
    let t0 = Timestamp 1_766_500_000_000.0
    let t1 = Time.addDuration t0 importLeaseDuration
    _ <- wpDb.startImportRun
      { id: "wp-lease-run"
      , source: wordpressImportSource
      , username: "https://morevi.ge"
      , folderId: 0
      , initialCursor: "products"
      , now: t0
      }
    c1 <- wpDb.claimImportChunk
      { source: wordpressImportSource
      , leaseToken: "stale-tok"
      , now: t0
      , leasedUntil: t1
      }
    isJust c1 `shouldEqual` true

    -- Second worker takes over right at lease expiry
    c2 <- wpDb.claimImportChunk
      { source: wordpressImportSource
      , leaseToken: "fresh-tok"
      , now: t1
      , leasedUntil: Time.addDuration t1 importLeaseDuration
      }
    isJust c2 `shouldEqual` true

    -- Stale worker attempts to commit: must be fenced with CommitLeaseLost
    staleCommit <- wpDb.commitWpChunk
      { runId: "wp-lease-run"
      , leaseToken: "stale-tok"
      , products: []
      , customers: []
      , orders: []
      , staticRedirects: []
      , nextCursor: "done"
      , nextState: ImportCompleted
      , lastError: ""
      , now: t1
      }
    staleCommit.outcome `shouldEqual` CommitLeaseLost

mkTestServices :: Database -> Ref.Ref Timestamp -> Ref.Ref Int -> Ref.Ref (Array (Array String)) -> WpImportServices
mkTestServices db clockRef seqRef invalidationsRef =
  let
    nextId prefix = liftEffect do
      n <- Ref.modify (_ + 1) seqRef
      pure (prefix <> "-" <> show n)
  in
    { db: wpImportDatabaseService db
    , wp:
        { fetchChunk: \{ cursor } -> pure $ case cursor of
            "products" ->
              { products: testProducts
              , customers: []
              , orders: []
              , nextCursor: "customers"
              , outcome: FetchPausedRetryable "next_stage"
              }
            "customers" ->
              { products: []
              , customers: testCustomers
              , orders: []
              , nextCursor: "orders"
              , outcome: FetchPausedRetryable "next_stage"
              }
            _ ->
              { products: []
              , customers: []
              , orders: testOrders
              , nextCursor: "done"
              , outcome: FetchCompleted
              }
        }
    , clock: { now: liftEffect (Ref.read clockRef) }
    , ids:
        { newRunId: nextId "wprun"
        , newLeaseToken: nextId "wplease"
        , newProductId: nextId "wpprod"
        , newCategoryId: nextId "wpcat"
        , newLegacyOrderId: nextId "wpleg"
        }
    , cache:
        { invalidateProducts: \pids ->
            liftEffect $ Ref.modify_ (\xs -> Array.snoc xs pids) invalidationsRef
        }
    }

testProducts :: Array WpProductSource
testProducts =
  [ { legacyWpId: 101
    , name: "Björk - Homogenic"
    , slug: "bjork-homogenic"
    , permalink: Just "https://morevi.ge/product/bjork-homogenic/"
    , status: "publish"
    , shortDescription:
        "ლეიბლი - One Little Indian / TPLP71\n"
          <> "წელი - 1997\n"
          <> "<table class=\"playlist\"><tbody><tr class=\"tracklist_track track\"><td class=\"tracklist_track_pos\">A1</td><td class=\"track\"><a href=\"https://www.youtube.com/watch?v=hunter123\">Hunter 4:15</a></td></tr></tbody></table>\n"
          <> "მდგომარეობა <strong><span style=\"color: #339966\">ახალივით (NM)</span></strong>"
    , description: ""
    , price: "79.99"
    , regularPrice: "79.99"
    , manageStock: true
    , stockQuantity: Just 2
    , stockStatus: "instock"
    , imageUrls: [ "https://morevi.ge/wp-content/uploads/homogenic.jpg" ]
    , categories: [ { name: "Electronic", slug: "electronic" } ]
    }
  , { legacyWpId: 102
    , name: "Unpriced Vinyl"
    , slug: "unpriced-vinyl"
    , permalink: Nothing
    , status: "publish"
    , shortDescription: ""
    , description: ""
    , price: "0"
    , regularPrice: ""
    , manageStock: true
    , stockQuantity: Just 1
    , stockStatus: "instock"
    , imageUrls: []
    , categories: []
    }
  ]

testCustomers :: Array WpCustomerSource
testCustomers =
  [ { legacyWpId: 201
    , email: "Nino@Morevi.GE"
    , firstName: "Nino"
    , lastName: "K."
    , phone: "+995555112233"
    }
  ]

testOrders :: Array WpOrderSource
testOrders =
  [ { legacyWpId: 301
    , number: "WP-1042"
    , status: "completed"
    , currency: "GEL"
    , total: "79.99"
    , customerEmail: "nino@morevi.ge"
    , customerName: "Nino K."
    , customerPhone: "+995555112233"
    , items: [ { name: "Björk - Homogenic", quantity: 1, total: "79.99", productId: Just 101, sku: "TPLP71" } ]
    }
  ]

resetSchema :: Database -> Aff Unit
resetSchema db = do
  res <- write db $ sequence $ map (flip execute [])
    [ "DROP TABLE IF EXISTS shop_alerts"
    , "DROP TABLE IF EXISTS outbox"
    , "DROP TABLE IF EXISTS order_lines"
    , "DROP TABLE IF EXISTS orders"
    , "DROP TABLE IF EXISTS product_categories"
    , "DROP TABLE IF EXISTS categories"
    , "DROP TABLE IF EXISTS products_fts"
    , "DROP TABLE IF EXISTS products"
    , "DROP TABLE IF EXISTS login_codes"
    , "DROP TABLE IF EXISTS sessions"
    , "DROP TABLE IF EXISTS admins"
    , "DROP TABLE IF EXISTS customers"
    , "DROP TABLE IF EXISTS legacy_orders"
    , "DROP TABLE IF EXISTS url_redirects"
    , "DROP TABLE IF EXISTS import_runs"
    , "DROP TABLE IF EXISTS schema_migrations"
    ]
  case res of
    Left v -> throwError (error ("resetSchema failed: " <> show v))
    Right _ -> migrate db

isRight :: forall a b. Either a b -> Boolean
isRight = case _ of
  Right _ -> true
  Left _ -> false

isJust :: forall a. Maybe a -> Boolean
isJust = case _ of
  Just _ -> true
  Nothing -> false
