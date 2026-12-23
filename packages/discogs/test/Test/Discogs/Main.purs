-- | Tests for `packages/discogs` using a local mock `node:http` server:
-- | folders, paginated collection traversal + cursor resumption across ticks, release decoding,
-- | rate-limit & 429 handling, timeouts, and verifying zero image requests are ever made.
module Test.Discogs.Main where

import Prelude

import Data.Array (filter, length, snoc)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.Time.Duration (Milliseconds(..))
import Discogs
  ( ChunkStopReason(..)
  , Config
  , DiscogsError(..)
  , decodeImportCursor
  , defaultChunkBudget
  , defaultConfig
  , encodeImportCursor
  , formatArtists
  , getRelease
  , importFolderChunk
  , importFolderChunkWithClock
  , initImportCursor
  , isRetryableError
  , listFolderReleases
  , listFolders
  , newClient
  )
import Effect (Effect)
import Effect.Aff (Aff, bracket, delay, launchAff_, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref as Ref
import Foreign.Object (Object)
import Foreign.Object as Object
import Node.Encoding (Encoding(..))
import Node.EventEmitter (on_, once_)
import Node.HTTP as HTTP
import Node.HTTP.IncomingMessage as IncomingMessage
import Node.HTTP.OutgoingMessage as OutgoingMessage
import Node.HTTP.Server as HTTPServer
import Node.HTTP.ServerResponse as ServerResponse
import Node.Net.Server as NetServer
import Node.Stream as Stream
import Node.Stream.Aff (readableToStringUtf8)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] spec

type RecordedRequest =
  { method :: String
  , url :: String
  , headers :: Object String
  }

type MockResponse =
  { status :: Int
  , headers :: Array { name :: String, value :: String }
  , body :: String
  , delayMs :: Int
  }

type MockServer =
  { baseUrl :: String
  , close :: Aff Unit
  }

withMockServer :: (RecordedRequest -> Aff MockResponse) -> (String -> Aff Unit) -> Aff Unit
withMockServer handler action =
  bracket (startMockServer handler) _.close (\server -> action server.baseUrl)

startMockServer :: (RecordedRequest -> Aff MockResponse) -> Aff MockServer
startMockServer handler = do
  httpServer <- liftEffect HTTP.createServer
  let netServer = HTTPServer.toNetServer httpServer
  liftEffect $ httpServer # on_ HTTPServer.requestH \req res -> launchAff_ do
    _ <- readableToStringUtf8 (IncomingMessage.toReadable req)
    let
      recorded =
        { method: IncomingMessage.method req
        , url: IncomingMessage.url req
        , headers: IncomingMessage.headers req
        }
    reply <- handler recorded
    when (reply.delayMs > 0) do
      delay (Milliseconds (toNumber reply.delayMs))
    liftEffect do
      ServerResponse.setStatusCode reply.status res
      let out = ServerResponse.toOutgoingMessage res
      OutgoingMessage.setHeader "content-type" "application/json" out
      for_ reply.headers \h ->
        OutgoingMessage.setHeader h.name h.value out
      let writable = OutgoingMessage.toWriteable out
      void $ Stream.writeString writable UTF8 reply.body
      Stream.end writable
  port <- makeAff \cb -> do
    netServer # once_ NetServer.listeningH do
      NetServer.addressTcp netServer >>= case _ of
        Nothing -> cb (Left (error "mock server had no TCP address"))
        Just addr -> cb (Right addr.port)
    netServer # once_ NetServer.errorH (cb <<< Left)
    NetServer.listenTcp netServer { host: "127.0.0.1", port: 0 }
    pure nonCanceler
  let
    closeServer = makeAff \cb -> do
      netServer # once_ NetServer.closeH (cb (Right unit))
      HTTPServer.closeAllConnections httpServer
      NetServer.close netServer
      pure nonCanceler
  pure
    { baseUrl: "http://127.0.0.1:" <> show port
    , close: closeServer
    }

testConfig :: String -> Config
testConfig baseUrl =
  (defaultConfig { token: "discogs-pat-xyz", userAgent: "MoreviShop/1.0 +https://morevi.ge" })
    { apiBaseUrl = baseUrl
    , timeoutMs = 2000
    }

rateHeaders :: Int -> Int -> Array { name :: String, value :: String }
rateHeaders limit remaining =
  [ { name: "x-discogs-ratelimit", value: show limit }
  , { name: "x-discogs-ratelimit-remaining", value: show remaining }
  , { name: "x-discogs-ratelimit-used", value: show (limit - remaining) }
  ]

okJson :: Int -> String -> MockResponse
okJson remaining body =
  { status: 200
  , headers: rateHeaders 60 remaining
  , body
  , delayMs: 0
  }

page1Body :: String -> String
page1Body baseUrl =
  """{
    "pagination": { "page": 1, "pages": 2, "per_page": 3, "items": 5 },
    "releases": [
      {
        "id": 101,
        "instance_id": 9001,
        "folder_id": 7,
        "date_added": "2026-01-10T12:00:00Z",
        "basic_information": {
          "id": 101,
          "title": "Homogenic",
          "year": 1997,
          "thumb": """ <> show (baseUrl <> "/images/101-thumb.jpg")
    <>
      """,
          "cover_image": """
    <> show (baseUrl <> "/images/101-cover.jpg")
    <>
      """,
          "artists": [{ "name": "Björk", "anv": "", "join": "" }],
          "labels": [{ "name": "One Little Indian", "catno": "TPLP71" }],
          "formats": [{ "name": "Vinyl", "qty": "1", "descriptions": ["LP", "Album"] }],
          "genres": ["Electronic"],
          "styles": ["Leftfield", "IDM"]
        },
        "notes": [
          { "field_id": 1, "value": "Near Mint (NM or M-)" },
          { "field_id": 3, "value": "price: 120 GEL" }
        ]
      },
      {
        "id": 102,
        "instance_id": 9002,
        "folder_id": 7,
        "date_added": "2026-01-11T12:00:00Z",
        "basic_information": {
          "id": 102,
          "title": "Music Has The Right To Children",
          "year": 1998,
          "thumb": """
    <> show (baseUrl <> "/images/102-thumb.jpg")
    <>
      """,
          "cover_image": """
    <> show (baseUrl <> "/images/102-cover.jpg")
    <>
      """,
          "artists": [{ "name": "Boards Of Canada", "anv": "", "join": "" }],
          "labels": [{ "name": "Warp Records", "catno": "WARPLP55" }],
          "formats": [{ "name": "Vinyl", "qty": "2", "descriptions": ["LP", "Album"] }],
          "genres": ["Electronic"],
          "styles": ["IDM", "Downtempo"]
        }
      },
      {
        "id": 103,
        "instance_id": 9003,
        "folder_id": 7,
        "basic_information": {
          "id": 103,
          "title": "Unknown Year Press",
          "year": 0,
          "thumb": """
    <> show (baseUrl <> "/images/103-thumb.jpg")
    <>
      """,
          "artists": [
            { "name": "Artist One", "anv": "A1", "join": "&" },
            { "name": "Artist Two", "anv": "", "join": "" }
          ],
          "labels": [{ "name": "Indie Press", "catno": "" }],
          "formats": [{ "name": "Vinyl", "qty": "1", "descriptions": ["7\""] }],
          "genres": ["Jazz"],
          "styles": ["Modal"]
        },
        "notes": []
      }
    ]
  }"""

page2Body :: String -> String
page2Body baseUrl =
  """{
    "pagination": { "page": 2, "pages": 2, "per_page": 3, "items": 5 },
    "releases": [
      {
        "id": 104,
        "instance_id": 9004,
        "folder_id": 7,
        "basic_information": {
          "id": 104,
          "title": "Selected Ambient Works 85-92",
          "year": 1992,
          "cover_image": """ <> show (baseUrl <> "/images/104-cover.jpg")
    <>
      """,
          "artists": [{ "name": "Aphex Twin" }],
          "labels": [{ "name": "Apollo", "catno": "AMB 3922" }],
          "formats": [{ "name": "Vinyl", "qty": "2", "descriptions": ["LP"] }],
          "genres": ["Electronic"],
          "styles": ["Ambient", "Techno"]
        },
        "notes": [{ "field_id": 3, "value": "sealed" }]
      },
      {
        "id": 105,
        "instance_id": 9005,
        "folder_id": 7,
        "basic_information": {
          "id": 105,
          "title": "თბილისის ჯაზი",
          "year": 1984,
          "cover_image": """
    <> show (baseUrl <> "/images/105-cover.jpg")
    <>
      """,
          "artists": [{ "name": "ორერა" }],
          "labels": [{ "name": "Мелодия", "catno": "C60-20401" }],
          "formats": [{ "name": "Vinyl", "qty": "1", "descriptions": ["LP"] }],
          "genres": ["Jazz"],
          "styles": ["Soul-Jazz"]
        }
      }
    ]
  }"""

releaseBody :: String -> Int -> String
releaseBody baseUrl rid =
  """{
    "id": """ <> show rid
    <>
      """,
    "title": "Release """
    <> show rid
    <>
      """",
    "year": 1997,
    "country": "UK",
    "released": "1997-09-22",
    "notes": "Pressed on 180g vinyl.",
    "thumb": """
    <> show (baseUrl <> "/images/rel-" <> show rid <> "-thumb.jpg")
    <>
      """,
    "images": [
      { "type": "primary", "uri": """
    <> show (baseUrl <> "/images/rel-" <> show rid <> "-primary.jpg")
    <>
      """, "uri150": """
    <> show (baseUrl <> "/images/rel-" <> show rid <> "-primary-150.jpg")
    <>
      """ },
      { "type": "secondary", "uri": """
    <> show (baseUrl <> "/images/rel-" <> show rid <> "-secondary.jpg")
    <>
      """ }
    ],
    "videos": [
      { "uri": "https://www.youtube.com/watch?v=hunter123", "title": "Björk - Hunter", "duration": 255, "embed": true },
      { "uri": "https://www.youtube.com/watch?v=joga456", "title": "Björk - Jóga (Official)", "duration": 305, "embed": true }
    ],
    "artists": [
      { "name": "Björk", "anv": "", "join": "" }
    ],
    "labels": [
      { "name": "One Little Indian", "catno": "TPLP71" }
    ],
    "formats": [
      { "name": "Vinyl", "qty": "1", "text": "180g", "descriptions": ["LP", "Album", "Stereo"] }
    ],
    "genres": ["Electronic"],
    "styles": ["Leftfield", "IDM", "Trip Hop"],
    "tracklist": [
      { "position": "", "type_": "heading", "title": "Side A", "duration": "" },
      { "position": "A1", "type_": "track", "title": "Hunter", "duration": "4:15" },
      { "position": "A2", "type_": "track", "title": "Jóga", "duration": "5:05" }
    ]
  }"""

spec :: Spec Unit
spec = do
  describe "Discogs endpoints & decoders" do
    it "fetches folders with required User-Agent, Discogs token auth, and rate-limit headers" do
      reqsRef <- liftEffect (Ref.new ([] :: Array RecordedRequest))
      let
        handler req = do
          liftEffect $ Ref.modify_ (_ `snoc` req) reqsRef
          pure $ okJson 58
            """{"folders":[{"id":0,"name":"All","count":5},{"id":7,"name":"Shop Stock","count":5}]}"""
      withMockServer handler \baseUrl -> do
        let client = newClient ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        res <- listFolders client "morevi shop"
        res `shouldEqual` Right
          { value:
              [ { id: 0, name: "All", count: 5 }
              , { id: 7, name: "Shop Stock", count: 5 }
              ]
          , rateLimit:
              { limit: Just 60
              , remaining: Just 58
              , used: Just 2
              , retryAfterSeconds: Nothing
              }
          }
        reqs <- liftEffect (Ref.read reqsRef)
        case reqs of
          [ r ] -> do
            r.method `shouldEqual` "GET"
            r.url `shouldEqual` "/users/morevi%20shop/collection/folders"
            Object.lookup "user-agent" r.headers `shouldEqual` Just "MoreviShop/1.0 +https://morevi.ge"
            Object.lookup "authorization" r.headers `shouldEqual` Just "Discogs token=discogs-pat-xyz"
            Object.lookup "accept" r.headers `shouldEqual` Just "application/vnd.discogs.v2.discogs+json"
          _ -> fail "expected 1 request"

    it "decodes release details, tracklist, artists, labels, formats, genres, styles, and never fetches images" do
      reqsRef <- liftEffect (Ref.new ([] :: Array RecordedRequest))
      baseUrlRef <- liftEffect (Ref.new "")
      let
        handler req = do
          liftEffect $ Ref.modify_ (_ `snoc` req) reqsRef
          baseUrl <- liftEffect (Ref.read baseUrlRef)
          case req.url of
            "/releases/249504" -> pure $ okJson 55 (releaseBody baseUrl 249504)
            _ -> pure { status: 404, headers: [], body: """{"message":"not found"}""", delayMs: 0 }
      withMockServer handler \baseUrl -> do
        liftEffect $ Ref.write baseUrl baseUrlRef
        let client = newClient (testConfig baseUrl)
        res <- getRelease client 249504
        case res of
          Left err -> fail ("unexpected error: " <> show err)
          Right { value: rel, rateLimit } -> do
            rel.id `shouldEqual` 249504
            rel.title `shouldEqual` "Release 249504"
            rel.year `shouldEqual` Just 1997
            rel.country `shouldEqual` Just "UK"
            rel.released `shouldEqual` Just "1997-09-22"
            rel.releaseNotes `shouldEqual` Just "Pressed on 180g vinyl."
            formatArtists rel.artists `shouldEqual` "Björk"
            rel.labels `shouldEqual` [ { name: "One Little Indian", catno: Just "TPLP71" } ]
            rel.formats `shouldEqual` [ { name: "Vinyl", qty: Just "1", text: Just "180g", descriptions: [ "LP", "Album", "Stereo" ] } ]
            rel.genres `shouldEqual` [ "Electronic" ]
            rel.styles `shouldEqual` [ "Leftfield", "IDM", "Trip Hop" ]
            rel.tracklist `shouldEqual`
              [ { position: "", title: "Side A", duration: "", trackType: Just "heading" }
              , { position: "A1", title: "Hunter", duration: "4:15", trackType: Just "track" }
              , { position: "A2", title: "Jóga", duration: "5:05", trackType: Just "track" }
              ]
            rel.images `shouldEqual`
              [ { imageType: "primary"
                , uri: baseUrl <> "/images/rel-249504-primary.jpg"
                , uri150: Just (baseUrl <> "/images/rel-249504-primary-150.jpg")
                }
              , { imageType: "secondary"
                , uri: baseUrl <> "/images/rel-249504-secondary.jpg"
                , uri150: Nothing
                }
              ]
            rel.videos `shouldEqual`
              [ { uri: "https://www.youtube.com/watch?v=hunter123"
                , title: "Björk - Hunter"
                , duration: Just 255
                , embed: Just true
                }
              , { uri: "https://www.youtube.com/watch?v=joga456"
                , title: "Björk - Jóga (Official)"
                , duration: Just 305
                , embed: Just true
                }
              ]
            rateLimit.limit `shouldEqual` Just 60
            rateLimit.remaining `shouldEqual` Just 55

        reqs <- liftEffect (Ref.read reqsRef)
        let imageReqs = filter (\r -> contains (Pattern "/images/") r.url) reqs
        length imageReqs `shouldEqual` 0

    it "formats multi-artist credits using anv and join separators" do
      formatArtists
        [ { name: "Artist One", anv: Just "A1", join: Just "&" }
        , { name: "Artist Two", anv: Nothing, join: Just "," }
        , { name: "Artist Three", anv: Nothing, join: Nothing }
        ]
        `shouldEqual` "A1 & Artist Two, Artist Three"

  describe "Resumable paginated collection import & zero image requests" do
    it "traverses multiple pages across bounded ticks with cursor JSON round-trips and zero image fetches" do
      reqsRef <- liftEffect (Ref.new ([] :: Array RecordedRequest))
      baseUrlRef <- liftEffect (Ref.new "")
      let
        handler req = do
          liftEffect $ Ref.modify_ (_ `snoc` req) reqsRef
          baseUrl <- liftEffect (Ref.read baseUrlRef)
          pure case req.url of
            "/users/morevi/collection/folders/7/releases?page=1&per_page=3&sort=added&sort_order=asc" ->
              okJson 50 (page1Body baseUrl)
            "/users/morevi/collection/folders/7/releases?page=2&per_page=3&sort=added&sort_order=asc" ->
              okJson 45 (page2Body baseUrl)
            "/releases/101" -> okJson 49 (releaseBody baseUrl 101)
            "/releases/102" -> okJson 48 (releaseBody baseUrl 102)
            "/releases/103" -> okJson 47 (releaseBody baseUrl 103)
            "/releases/104" -> okJson 44 (releaseBody baseUrl 104)
            "/releases/105" -> okJson 43 (releaseBody baseUrl 105)
            _ -> { status: 404, headers: [], body: """{"message":"unknown"}""", delayMs: 0 }

      withMockServer handler \baseUrl -> do
        liftEffect $ Ref.write baseUrl baseUrlRef
        let
          client = newClient (testConfig baseUrl)
          budget = defaultChunkBudget { maxRequests = 3, minRemainingRateLimit = 5, fetchReleaseDetails = true }
          cursor0 = initImportCursor { username: "morevi", folderId: 7, perPage: 3 }

        -- Tick 1: 1 page list + 2 release fetches = 3 requests -> stops mid-page with skipInPage = 2
        t1 <- importFolderChunk client budget cursor0
        t1.stopReason `shouldEqual` RequestBudgetReached
        t1.requestsMade `shouldEqual` 3
        map (_.collectionItem >>> _.instanceId) t1.items `shouldEqual` [ 9001, 9002 ]
        t1.nextCursor.nextPage `shouldEqual` 1
        t1.nextCursor.skipInPage `shouldEqual` 2
        t1.nextCursor.done `shouldEqual` false
        t1.nextCursor.totalPages `shouldEqual` Just 2
        t1.nextCursor.totalItems `shouldEqual` Just 5

        -- Verify custom collection notes & basic info on first item
        case t1.items of
          [ first, second ] -> do
            first.collectionItem.notes `shouldEqual`
              [ { fieldId: 1, value: "Near Mint (NM or M-)" }
              , { fieldId: 3, value: "price: 120 GEL" }
              ]
            first.collectionItem.basicInfo.year `shouldEqual` Just 1997
            first.collectionItem.basicInfo.coverImage `shouldEqual` Just (baseUrl <> "/images/101-cover.jpg")
            first.collectionItem.basicInfo.thumb `shouldEqual` Just (baseUrl <> "/images/101-thumb.jpg")
            map _.id first.release `shouldEqual` Just 101
            second.collectionItem.notes `shouldEqual` []
          _ -> fail "expected 2 items in tick 1"

        -- Persist & restore cursor through JSON between ticks
        cursor1 <- case decodeImportCursor (encodeImportCursor t1.nextCursor) of
          Left err -> fail ("cursor decode failed: " <> err) *> pure t1.nextCursor
          Right c -> pure c

        -- Tick 2: page 1 list + release 103 (finishes page 1) + page 2 list (hits maxRequests = 3 before release 104)
        t2 <- importFolderChunk client budget cursor1
        t2.stopReason `shouldEqual` RequestBudgetReached
        t2.requestsMade `shouldEqual` 3
        map (_.collectionItem >>> _.instanceId) t2.items `shouldEqual` [ 9003 ]
        case t2.items of
          [ third ] -> do
            third.collectionItem.basicInfo.year `shouldEqual` Nothing
            formatArtists third.collectionItem.basicInfo.artists `shouldEqual` "A1 & Artist Two"
            third.collectionItem.basicInfo.labels `shouldEqual` [ { name: "Indie Press", catno: Nothing } ]
          _ -> fail "expected 1 item in tick 2"
        t2.nextCursor.nextPage `shouldEqual` 2
        t2.nextCursor.skipInPage `shouldEqual` 0
        t2.nextCursor.done `shouldEqual` false

        -- Tick 3: page 2 list + releases 104 & 105 = 3 requests -> Completed!
        t3 <- importFolderChunk client budget t2.nextCursor
        t3.stopReason `shouldEqual` Completed
        t3.requestsMade `shouldEqual` 3
        map (_.collectionItem >>> _.instanceId) t3.items `shouldEqual` [ 9004, 9005 ]
        t3.nextCursor.done `shouldEqual` true

        -- Tick 4 on completed cursor does 0 network requests
        reqsBeforeTick4 <- liftEffect (length <$> Ref.read reqsRef)
        t4 <- importFolderChunk client budget t3.nextCursor
        t4.stopReason `shouldEqual` Completed
        t4.requestsMade `shouldEqual` 0
        reqsAfterTick4 <- liftEffect (length <$> Ref.read reqsRef)
        reqsAfterTick4 `shouldEqual` reqsBeforeTick4

        -- Verify ZERO image requests were ever sent
        allReqs <- liftEffect (Ref.read reqsRef)
        let imageReqs = filter (\r -> contains (Pattern "/images/") r.url) allReqs
        length imageReqs `shouldEqual` 0

    it "supports fast listing mode (fetchReleaseDetails: false) and empty folders" do
      baseUrlRef <- liftEffect (Ref.new "")
      let
        handler req = do
          baseUrl <- liftEffect (Ref.read baseUrlRef)
          pure case req.url of
            "/users/morevi/collection/folders/7/releases?page=1&per_page=3&sort=added&sort_order=asc" ->
              okJson 59 (page1Body baseUrl)
            "/users/morevi/collection/folders/7/releases?page=2&per_page=3&sort=added&sort_order=asc" ->
              okJson 58 (page2Body baseUrl)
            "/users/morevi/collection/folders/9/releases?page=1&per_page=50&sort=added&sort_order=asc" ->
              okJson 57 """{"pagination":{"page":1,"pages":0,"per_page":50,"items":0},"releases":[]}"""
            _ -> { status: 404, headers: [], body: "{}", delayMs: 0 }
      withMockServer handler \baseUrl -> do
        liftEffect $ Ref.write baseUrl baseUrlRef
        let client = newClient (testConfig baseUrl)
        fastRes <- importFolderChunk
          client
          (defaultChunkBudget { fetchReleaseDetails = false })
          (initImportCursor { username: "morevi", folderId: 7, perPage: 3 })
        fastRes.stopReason `shouldEqual` Completed
        fastRes.requestsMade `shouldEqual` 2
        map (_.collectionItem >>> _.instanceId) fastRes.items `shouldEqual` [ 9001, 9002, 9003, 9004, 9005 ]
        for_ fastRes.items \item ->
          item.release `shouldEqual` Nothing

        emptyRes <- importFolderChunk
          client
          defaultChunkBudget
          (initImportCursor { username: "morevi", folderId: 9, perPage: 50 })
        emptyRes.stopReason `shouldEqual` Completed
        emptyRes.requestsMade `shouldEqual` 1
        length emptyRes.items `shouldEqual` 0
        emptyRes.nextCursor.done `shouldEqual` true

    it "stops cleanly on low X-Discogs-Ratelimit-Remaining headroom and on time budget" do
      baseUrlRef <- liftEffect (Ref.new "")
      let
        handler req = do
          baseUrl <- liftEffect (Ref.read baseUrlRef)
          pure case req.url of
            "/users/morevi/collection/folders/7/releases?page=1&per_page=3&sort=added&sort_order=asc" ->
              okJson 10 (page1Body baseUrl)
            "/releases/101" -> okJson 4 (releaseBody baseUrl 101) -- drops below minRemainingRateLimit=5
            _ -> okJson 50 (releaseBody baseUrl 102)
      withMockServer handler \baseUrl -> do
        liftEffect $ Ref.write baseUrl baseUrlRef
        let
          client = newClient (testConfig baseUrl)
          cursor0 = initImportCursor { username: "morevi", folderId: 7, perPage: 3 }
        res <- importFolderChunk client (defaultChunkBudget { minRemainingRateLimit = 5 }) cursor0
        res.stopReason `shouldEqual` RateLimitHeadroomReached { remaining: 4 }
        map (_.collectionItem >>> _.instanceId) res.items `shouldEqual` [ 9001 ]
        res.nextCursor.nextPage `shouldEqual` 1
        res.nextCursor.skipInPage `shouldEqual` 1

      -- Time budget test with injectable clock
      clockRef <- liftEffect (Ref.new 1000.0)
      let
        clockHandler req = do
          baseUrl <- liftEffect (Ref.read baseUrlRef)
          -- Advance clock by 3000ms on every request
          liftEffect $ Ref.modify_ (_ + 3000.0) clockRef
          pure case req.url of
            "/users/morevi/collection/folders/7/releases?page=1&per_page=3&sort=added&sort_order=asc" ->
              okJson 50 (page1Body baseUrl)
            "/releases/101" -> okJson 49 (releaseBody baseUrl 101)
            _ -> okJson 48 (releaseBody baseUrl 102)
      withMockServer clockHandler \baseUrl -> do
        liftEffect $ Ref.write baseUrl baseUrlRef
        let
          client = newClient (testConfig baseUrl)
          cursor0 = initImportCursor { username: "morevi", folderId: 7, perPage: 3 }
          budget = defaultChunkBudget { maxDurationMs = 5000, maxRequests = 40 }
        res <- importFolderChunkWithClock (Ref.read clockRef) client budget cursor0
        -- Page list (+3000ms) + release 101 (+3000ms = 6000ms >= 5000ms) -> stops before release 102
        res.stopReason `shouldEqual` TimeBudgetReached
        map (_.collectionItem >>> _.instanceId) res.items `shouldEqual` [ 9001 ]
        res.nextCursor.skipInPage `shouldEqual` 1

    it "preserves progress and returns Retry-After when 429 occurs mid-chunk" do
      baseUrlRef <- liftEffect (Ref.new "")
      hit102Ref <- liftEffect (Ref.new 0)
      let
        handler req = do
          baseUrl <- liftEffect (Ref.read baseUrlRef)
          case req.url of
            "/users/morevi/collection/folders/7/releases?page=1&per_page=3&sort=added&sort_order=asc" ->
              pure $ okJson 50 (page1Body baseUrl)
            "/releases/101" ->
              pure $ okJson 49 (releaseBody baseUrl 101)
            "/releases/102" -> do
              n <- liftEffect $ Ref.modify (_ + 1) hit102Ref
              if n == 1 then
                pure
                  { status: 429
                  , headers:
                      rateHeaders 60 0
                        <> [ { name: "retry-after", value: "45" } ]
                  , body: """{"message":"You are making requests too quickly."}"""
                  , delayMs: 0
                  }
              else
                pure $ okJson 58 (releaseBody baseUrl 102)
            "/releases/103" -> pure $ okJson 57 (releaseBody baseUrl 103)
            "/users/morevi/collection/folders/7/releases?page=2&per_page=3&sort=added&sort_order=asc" ->
              pure $ okJson 56 (page2Body baseUrl)
            "/releases/104" -> pure $ okJson 55 (releaseBody baseUrl 104)
            "/releases/105" -> pure $ okJson 54 (releaseBody baseUrl 105)
            _ -> pure { status: 404, headers: [], body: "{}", delayMs: 0 }
      withMockServer handler \baseUrl -> do
        liftEffect $ Ref.write baseUrl baseUrlRef
        let
          client = newClient (testConfig baseUrl)
          cursor0 = initImportCursor { username: "morevi", folderId: 7, perPage: 3 }
        t1 <- importFolderChunk client defaultChunkBudget cursor0
        t1.stopReason `shouldEqual` RateLimitedStop { retryAfterSeconds: Just 45 }
        map (_.collectionItem >>> _.instanceId) t1.items `shouldEqual` [ 9001 ]
        t1.nextCursor.nextPage `shouldEqual` 1
        t1.nextCursor.skipInPage `shouldEqual` 1
        (t1.lastRateLimit >>= _.remaining) `shouldEqual` Just 0
        (t1.lastRateLimit >>= _.retryAfterSeconds) `shouldEqual` Just 45

        -- Resume after Retry-After -> finishes remaining 4 items cleanly!
        t2 <- importFolderChunk client defaultChunkBudget t1.nextCursor
        t2.stopReason `shouldEqual` Completed
        map (_.collectionItem >>> _.instanceId) t2.items `shouldEqual` [ 9002, 9003, 9004, 9005 ]
        t2.nextCursor.done `shouldEqual` true

  describe "Discogs error handling and abortable timeouts" do
    it "classifies 429, 401/403, 404, 5xx, invalid JSON, local validation, timeouts, and network errors" do
      let
        handler req = pure case req.url of
          "/releases/429" ->
            { status: 429
            , headers: rateHeaders 60 0 <> [ { name: "retry-after", value: "30" } ]
            , body: """{"message":"rate limited"}"""
            , delayMs: 0
            }
          "/releases/401" ->
            { status: 401, headers: [], body: """{"message":"invalid token"}""", delayMs: 0 }
          "/releases/404" ->
            { status: 404, headers: [], body: """{"message":"release not found"}""", delayMs: 0 }
          "/releases/503" ->
            { status: 503, headers: [], body: """{"message":"unavailable"}""", delayMs: 0 }
          "/releases/999" ->
            okJson 50 """{"broken":true}"""
          "/releases/777" ->
            { status: 200, headers: [], body: "{}", delayMs: 250 }
          _ ->
            { status: 400, headers: [], body: """{"message":"bad"}""", delayMs: 0 }
      withMockServer handler \baseUrl -> do
        let client = newClient (testConfig baseUrl)

        r429 <- getRelease client 429
        case r429 of
          Left err@(RateLimited { retryAfterSeconds: Just 30 }) ->
            isRetryableError err `shouldEqual` true
          other -> fail ("expected RateLimited 30s, got: " <> show other)

        r401 <- getRelease client 401
        case r401 of
          Left err@(Unauthorized { status: 401 }) ->
            isRetryableError err `shouldEqual` false
          other -> fail ("expected Unauthorized 401, got: " <> show other)

        r404 <- getRelease client 404
        case r404 of
          Left err@(NotFound _) ->
            isRetryableError err `shouldEqual` false
          other -> fail ("expected NotFound, got: " <> show other)

        r503 <- getRelease client 503
        case r503 of
          Left err@(HttpError { status: 503, retryable: true }) ->
            isRetryableError err `shouldEqual` true
          other -> fail ("expected retryable HttpError 503, got: " <> show other)

        rBadJson <- getRelease client 999
        case rBadJson of
          Left err@(DecodeError _) ->
            isRetryableError err `shouldEqual` false
          other -> fail ("expected DecodeError, got: " <> show other)

        -- Local validation rejects missing User-Agent or bad perPage without network call
        let badClient = newClient ((testConfig baseUrl) { userAgent = "   " })
        rInvalid <- listFolderReleases badClient { username: "morevi", folderId: 0, page: 1, perPage: 50 }
        case rInvalid of
          Left (InvalidConfig _) -> pure unit
          other -> fail ("expected InvalidConfig, got: " <> show other)

        -- Abortable timeout
        let fastTimeoutClient = newClient ((testConfig baseUrl) { timeoutMs = 40 })
        rTimeout <- getRelease fastTimeoutClient 777
        case rTimeout of
          Left err@Timeout -> isRetryableError err `shouldEqual` true
          other -> fail ("expected Timeout, got: " <> show other)

      -- Network error
      let downClient = newClient ((testConfig "http://127.0.0.1:1") { timeoutMs = 1000 })
      rNet <- getRelease downClient 1
      case rNet of
        Left err@(NetworkError _) -> isRetryableError err `shouldEqual` true
        other -> fail ("expected NetworkError, got: " <> show other)
