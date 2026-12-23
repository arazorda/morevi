-- | Mock-HTTP test suite for `packages/wordpress`: Basic Auth headers, WooCommerce v3
-- | JSON decoding, multi-stage resumable pagination (`products` -> `customers` -> `orders`),
-- | cursor round-trips, error classification, and abortable timeouts.
module Test.WordPress.Main (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, bracket, delay, launchAff_, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign.Object as Object
import Node.Buffer.Immutable (fromString, toString)
import Node.Encoding (Encoding(..))
import Node.EventEmitter (on_, once_)
import Node.HTTP as HTTP
import Node.HTTP.IncomingMessage as IncomingMessage
import Node.HTTP.OutgoingMessage as OutgoingMessage
import Node.HTTP.Server as HTTPServer
import Node.HTTP.ServerResponse as ServerResponse
import Node.Net.Server as NetServer
import Node.Stream as Stream
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import WordPress
  ( WpChunkStopReason(..)
  , WpError(..)
  , WpImportStage(..)
  , decodeImportCursor
  , defaultConfig
  , encodeImportCursor
  , fetchImportChunk
  , fetchProductsPage
  , initImportCursor
  , isRetryableError
  )

type MockResponse =
  { status :: Int
  , headers :: Array (Tuple String String)
  , body :: String
  , delayMs :: Int
  }

type RecordedReq =
  { url :: String
  , auth :: Maybe String
  }

withMockServer
  :: (String -> Maybe String -> Effect MockResponse)
  -> ({ baseUrl :: String, requestsRef :: Ref (Array RecordedReq) } -> Aff Unit)
  -> Aff Unit
withMockServer handler action =
  bracket acquire release (\s -> action { baseUrl: s.baseUrl, requestsRef: s.requestsRef })
  where
  acquire = do
    requestsRef <- liftEffect (Ref.new [])
    httpServer <- liftEffect HTTP.createServer
    let netServer = HTTPServer.toNetServer httpServer
    liftEffect $ httpServer # on_ HTTPServer.requestH \req res -> launchAff_ do
      let
        url = IncomingMessage.url req
        hdrs = IncomingMessage.headers req
        auth = Object.lookup "authorization" hdrs
      liftEffect $ Ref.modify_ (\xs -> Array.snoc xs { url, auth }) requestsRef
      reply <- liftEffect (handler url auth)
      when (reply.delayMs > 0) do
        delay (Milliseconds (toNumber reply.delayMs))
      liftEffect do
        ServerResponse.setStatusCode reply.status res
        let out = ServerResponse.toOutgoingMessage res
        OutgoingMessage.setHeader "content-type" "application/json; charset=utf-8" out
        for_ reply.headers \(Tuple k v) ->
          OutgoingMessage.setHeader k v out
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
    pure { httpServer, netServer, baseUrl: "http://127.0.0.1:" <> show port, requestsRef }

  release { httpServer, netServer } =
    makeAff \cb -> do
      netServer # once_ NetServer.closeH (cb (Right unit))
      HTTPServer.closeAllConnections httpServer
      NetServer.close netServer
      pure nonCanceler

okResp :: Array (Tuple String String) -> String -> MockResponse
okResp headers body = { status: 200, headers, body, delayMs: 0 }

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  describe "WordPress.Types cursor & config validation" do
    it "round-trips WpImportCursor JSON across stages and rejects invalid cursors" do
      let
        c0 = initImportCursor { perPage: 50 }
        enc = encodeImportCursor c0
      decodeImportCursor enc `shouldEqual` Right c0
      decodeImportCursor "{\"stage\":\"bogus\",\"nextPage\":1,\"perPage\":50}" `shouldSatisfy` case _ of
        Left _ -> true
        Right _ -> false

    it "rejects invalid host/credentials before calling the network" do
      let cfg = defaultConfig { host: "morevi.ge", consumerKey: "ck", consumerSecret: "cs" }
      res <- fetchProductsPage cfg { page: 1, perPage: 10 }
      res `shouldSatisfy` case _ of
        Left (WpInvalidConfig _) -> true
        _ -> false

  describe "WordPress multi-stage resumable import" do
    it "sends Basic Auth + stable ascending ID sort and walks products -> customers -> orders -> done across bounded ticks" do
      let expectedBasic = "Basic " <> toString Base64 (fromString "ck_test:cs_secret" UTF8)
      withMockServer
        ( \url _ -> pure $ case url of
            "/wp-json/wc/v3/products?page=1&per_page=1&orderby=id&order=asc&status=any" ->
              okResp [ Tuple "X-WP-TotalPages" "2", Tuple "X-WP-Total" "2" ]
                """[{"id":101,"name":"Björk - Homogenic","slug":"bjork-homogenic","permalink":"https://morevi.ge/product/bjork-homogenic/","status":"publish","short_description":"ლეიბლი - One Little Indian / TPLP71\nწელი - 1997","price":"79.99","regular_price":"79.99","manage_stock":true,"stock_quantity":2,"stock_status":"instock","images":[{"src":"https://morevi.ge/wp-content/uploads/homogenic.jpg","alt":"Homogenic"}],"categories":[{"id":5,"name":"Electronic","slug":"electronic"}],"date_created_gmt":"2024-05-01T10:00:00"}]"""
            "/wp-json/wc/v3/products?page=2&per_page=1&orderby=id&order=asc&status=any" ->
              okResp [ Tuple "X-WP-TotalPages" "2", Tuple "X-WP-Total" "2" ]
                """[{"id":102,"name":"Aphex Twin - SAW 85-92","slug":"aphex-twin-saw","permalink":"https://morevi.ge/product/aphex-twin-saw/","status":"draft","short_description":"","price":"","regular_price":"","manage_stock":false,"stock_quantity":null,"stock_status":"instock","images":[],"categories":[]}]"""
            "/wp-json/wc/v3/customers?page=1&per_page=1&orderby=id&order=asc&role=all" ->
              okResp [ Tuple "X-WP-TotalPages" "1", Tuple "X-WP-Total" "1" ]
                """[{"id":201,"email":"nino@morevi.ge","first_name":"Nino","last_name":"K.","billing":{"phone":"+995555112233"},"date_created_gmt":"2024-02-01T08:00:00"}]"""
            "/wp-json/wc/v3/orders?page=1&per_page=1&orderby=id&order=asc&status=any" ->
              okResp [ Tuple "X-WP-TotalPages" "1", Tuple "X-WP-Total" "1" ]
                """[{"id":301,"number":"1042","status":"completed","currency":"GEL","total":"79.99","billing":{"email":"nino@morevi.ge","first_name":"Nino","last_name":"K.","phone":"+995555112233"},"line_items":[{"name":"Björk - Homogenic","quantity":1,"total":"79.99","product_id":101,"sku":"TPLP71"}],"date_created_gmt":"2024-06-15T12:30:00"}]"""
            _ ->
              { status: 404, headers: [], body: "{\"message\":\"not found\"}", delayMs: 0 }
        )
        \{ baseUrl, requestsRef } -> do
          let
            cfg = defaultConfig { host: baseUrl, consumerKey: "ck_test", consumerSecret: "cs_secret" }
            budget = { maxPages: 2, maxDurationMs: 10000 }
            cur0 = initImportCursor { perPage: 1 }

          chunk1 <- fetchImportChunk cfg budget cur0
          chunk1.stopReason `shouldEqual` WpChunkPageBudgetReached
          Array.length chunk1.products `shouldEqual` 2
          chunk1.nextCursor.stage `shouldEqual` WpStageCustomers
          chunk1.nextCursor.nextPage `shouldEqual` 1
          (map _.id chunk1.products) `shouldEqual` [ 101, 102 ]

          cur1 <- case decodeImportCursor (encodeImportCursor chunk1.nextCursor) of
            Right c -> pure c
            Left e -> pure (cur0 { nextPage = -1 }) <* (e `shouldEqual` "")

          chunk2 <- fetchImportChunk cfg budget cur1
          chunk2.stopReason `shouldEqual` WpChunkCompleted
          chunk2.nextCursor.stage `shouldEqual` WpStageDone
          Array.length chunk2.customers `shouldEqual` 1
          Array.length chunk2.orders `shouldEqual` 1
          (fromMaybe "" (map _.phone (Array.head chunk2.customers))) `shouldEqual` "+995555112233"
          (fromMaybe "" (map _.number (Array.head chunk2.orders))) `shouldEqual` "1042"

          reqs <- liftEffect (Ref.read requestsRef)
          Array.length reqs `shouldEqual` 4
          (Array.all (\r -> r.auth == Just expectedBasic) reqs) `shouldEqual` true

    it "classifies 401/403 as non-retryable, 429/503 as retryable, and aborts on timeout" do
      withMockServer
        ( \url _ -> pure $ case url of
            "/wp-json/wc/v3/products?page=1&per_page=10&orderby=id&order=asc&status=any" ->
              { status: 429, headers: [ Tuple "Retry-After" "7" ], body: "slow down", delayMs: 0 }
            "/wp-json/wc/v3/products?page=2&per_page=10&orderby=id&order=asc&status=any" ->
              { status: 401, headers: [], body: "bad creds", delayMs: 0 }
            "/wp-json/wc/v3/products?page=3&per_page=10&orderby=id&order=asc&status=any" ->
              { status: 503, headers: [], body: "down", delayMs: 0 }
            _ ->
              { status: 200, headers: [], body: "[]", delayMs: 400 }
        )
        \{ baseUrl } -> do
          let cfg = (defaultConfig { host: baseUrl, consumerKey: "ck", consumerSecret: "cs" }) { timeoutMs = 100 }
          r429 <- fetchProductsPage cfg { page: 1, perPage: 10 }
          case r429 of
            Left err@(WpRateLimited r) -> do
              isRetryableError err `shouldEqual` true
              r.retryAfterSeconds `shouldEqual` Just 7
            other -> (show other) `shouldEqual` "WpRateLimited"

          r401 <- fetchProductsPage cfg { page: 2, perPage: 10 }
          case r401 of
            Left err@(WpUnauthorized _) -> isRetryableError err `shouldEqual` false
            other -> (show other) `shouldEqual` "WpUnauthorized"

          r503 <- fetchProductsPage cfg { page: 3, perPage: 10 }
          case r503 of
            Left err@(WpHttpError r) -> do
              r.status `shouldEqual` 503
              isRetryableError err `shouldEqual` true
            other -> (show other) `shouldEqual` "WpHttpError 503"

          rTimeout <- fetchProductsPage cfg { page: 4, perPage: 10 }
          rTimeout `shouldEqual` Left WpTimeout
