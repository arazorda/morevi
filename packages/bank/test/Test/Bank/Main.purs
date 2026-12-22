-- | Tests for `packages/bank` using a local mock `node:http` server and real RSA-SHA256 keys.
module Test.Bank.Main where

import Prelude

import Bank
  ( CallbackError(..)
  , Config
  , CreateOrderFailure(..)
  , CreateOrderRequest
  , Language(..)
  , OrderStatus(..)
  , ReceiptError(..)
  , RefundError(..)
  , Tetri(..)
  , TransientReason(..)
  , createOrder
  , defaultConfig
  , encodeCreateOrderRequest
  , formatLari
  , getReceipt
  , newClientWithClock
  , parseLari
  , refund
  , verifyCallback
  , verifyCallbackBytes
  )
import Control.Parallel (parTraverse)
import Crypto.Subtle.Constants.RSA as RSA
import Crypto.Subtle.Hash as Hash
import Crypto.Subtle.Key.Generate as KeyGen
import Crypto.Subtle.Key.Types (CryptoKeyPair(..))
import Crypto.Subtle.Key.Types as KeyTypes
import Crypto.Subtle.Sign as SubtleSign
import Data.Array (length, snoc, (..))
import Data.ArrayBuffer.Typed as Typed
import Data.ArrayBuffer.Types (Uint8Array)
import Data.Either (Either(..), isLeft)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for_)
import Effect (Effect)
import Effect.Aff (Aff, bracket, delay, launchAff_, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref as Ref
import Foreign.Object (Object)
import Foreign.Object as Object
import Node.Buffer.Immutable (fromArrayBuffer, fromString, size, toArrayBuffer, toString)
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
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] spec

type RecordedRequest =
  { method :: String
  , url :: String
  , headers :: Object String
  , body :: String
  }

type MockResponse =
  { status :: Int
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
    body <- readableToStringUtf8 (IncomingMessage.toReadable req)
    let
      recorded =
        { method: IncomingMessage.method req
        , url: IncomingMessage.url req
        , headers: IncomingMessage.headers req
        , body
        }
    reply <- handler recorded
    when (reply.delayMs > 0) do
      delay (Milliseconds (toNumber reply.delayMs))
    liftEffect do
      ServerResponse.setStatusCode reply.status res
      let out = ServerResponse.toOutgoingMessage res
      OutgoingMessage.setHeader "content-type" "application/json" out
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
  (defaultConfig { clientId: "morevi-client", clientSecret: "secret-42" })
    { authUrl = baseUrl <> "/oauth/token"
    , apiBaseUrl = baseUrl
    , timeoutMs = 2000
    , tokenExpiryBufferMs = 30000
    }

sampleOrderRequest :: CreateOrderRequest
sampleOrderRequest =
  { idempotencyKey: "idem-order-001"
  , language: Ka
  , externalOrderId: "MV-2026-0001"
  , ttlMinutes: 15
  , callbackUrl: "https://morevi.ge/api/bank/callback"
  , redirectUrls:
      { success: "https://morevi.ge/order/MV-2026-0001?ok=1"
      , fail: "https://morevi.ge/order/MV-2026-0001?fail=1"
      }
  , totalAmount: Tetri 1999
  , basket:
      [ { productId: "lp-bjork-homogenic"
        , quantity: 1
        , unitPrice: Tetri 1999
        , description: Just "Björk — Homogenic (LP)"
        }
      ]
  }

jsonOk :: String -> MockResponse
jsonOk body = { status: 200, body, delayMs: 0 }

jsonStatus :: Int -> String -> MockResponse
jsonStatus status body = { status, body, delayMs: 0 }

spec :: Spec Unit
spec = do
  describe "Bank.Money" do
    it "formats integer tetri to exact GEL decimals without floating-point arithmetic" do
      formatLari (Tetri 0) `shouldEqual` "0.00"
      formatLari (Tetri 1) `shouldEqual` "0.01"
      formatLari (Tetri 9) `shouldEqual` "0.09"
      formatLari (Tetri 10) `shouldEqual` "0.10"
      formatLari (Tetri 99) `shouldEqual` "0.99"
      formatLari (Tetri 100) `shouldEqual` "1.00"
      formatLari (Tetri 1234) `shouldEqual` "12.34"
      formatLari (Tetri 1999) `shouldEqual` "19.99"
      formatLari (Tetri 10500) `shouldEqual` "105.00"
      formatLari (Tetri 2147483647) `shouldEqual` "21474836.47"
      formatLari (Tetri (-5)) `shouldEqual` "-0.05"
      formatLari (Tetri bottom) `shouldEqual` "-21474836.48"

    it "parses exact GEL decimal strings into integer tetri" do
      parseLari "0" `shouldEqual` Right (Tetri 0)
      parseLari "0.00" `shouldEqual` Right (Tetri 0)
      parseLari "0.05" `shouldEqual` Right (Tetri 5)
      parseLari "10" `shouldEqual` Right (Tetri 1000)
      parseLari "10.5" `shouldEqual` Right (Tetri 1050)
      parseLari "10.50" `shouldEqual` Right (Tetri 1050)
      parseLari "19.99" `shouldEqual` Right (Tetri 1999)
      parseLari "21474836.47" `shouldEqual` Right (Tetri 2147483647)

    it "rejects malformed, negative, high-precision, or overflowing amounts" do
      for_ [ "", "-1.00", "10.", ".50", "10.123", "1.2.3", "abc", "21474836.48", "9999999999.00" ] \bad ->
        parseLari bad `shouldSatisfy` isLeft

    it "round-trips formatted amounts cleanly" do
      for_ [ 0, 1, 5, 33, 99, 100, 1999, 19990, 100007, 2147483647 ] \n ->
        parseLari (formatLari (Tetri n)) `shouldEqual` Right (Tetri n)

  describe "OAuth2 token caching and 401 refresh" do
    it "acquires token with Basic auth, caches across calls, and refreshes within expiry buffer" do
      authCountRef <- liftEffect (Ref.new 0)
      authHeadersRef <- liftEffect (Ref.new ([] :: Array RecordedRequest))
      clockRef <- liftEffect (Ref.new 1000000.0)
      let
        handler req = case req.url of
          "/oauth/token" -> do
            n <- liftEffect do
              Ref.modify_ (_ `snoc` req) authHeadersRef
              Ref.modify (_ + 1) authCountRef
            pure $ jsonOk ("""{"access_token":"tok-""" <> show n <> """","expires_in":300,"token_type":"Bearer"}""")
          "/payments/v1/receipt/ord-1" ->
            pure $ jsonOk """{"order_id":"ord-1","order_status":{"key":"created"},"purchase_units":{"request_amount":"10.00","currency_code":"GEL"}}"""
          _ -> pure $ jsonStatus 404 """{"message":"not found"}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (Ref.read clockRef) (testConfig baseUrl)
        r1 <- getReceipt client "ord-1"
        r2 <- getReceipt client "ord-1"
        (map _.orderId r1) `shouldEqual` Right "ord-1"
        (map _.orderId r2) `shouldEqual` Right "ord-1"
        liftEffect (Ref.read authCountRef) >>= shouldEqual 1
        -- Advance 269s (still outside 30s buffer before 300s expiry) -> still cached.
        liftEffect $ Ref.write (1000000.0 + 269000.0) clockRef
        void $ getReceipt client "ord-1"
        liftEffect (Ref.read authCountRef) >>= shouldEqual 1
        -- Advance to 271s (within 30s expiry buffer) -> refreshes token.
        liftEffect $ Ref.write (1000000.0 + 271000.0) clockRef
        void $ getReceipt client "ord-1"
        liftEffect (Ref.read authCountRef) >>= shouldEqual 2
        authReqs <- liftEffect (Ref.read authHeadersRef)
        case authReqs of
          [ first, _ ] -> do
            first.method `shouldEqual` "POST"
            first.body `shouldEqual` "grant_type=client_credentials"
            let expectedBasic = "Basic " <> toString Base64 (fromString "morevi-client:secret-42" UTF8)
            Object.lookup "authorization" first.headers `shouldEqual` Just expectedBasic
            Object.lookup "content-type" first.headers `shouldEqual` Just "application/x-www-form-urlencoded"
          _ -> fail "expected 2 OAuth requests"

    it "coalesces concurrent cold-cache token requests behind the refresh lock" do
      authCountRef <- liftEffect (Ref.new 0)
      let
        handler req = case req.url of
          "/oauth/token" -> do
            void $ liftEffect $ Ref.modify (_ + 1) authCountRef
            pure { status: 200, body: """{"access_token":"shared-tok","expires_in":300}""", delayMs: 25 }
          _ ->
            pure $ jsonOk """{"order_id":"ord-c","order_status":{"key":"processing"},"purchase_units":{"request_amount":"5.00","currency_code":"GEL"}}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        results <- parTraverse (\_ -> getReceipt client "ord-c") (1 .. 6)
        length results `shouldEqual` 6
        liftEffect (Ref.read authCountRef) >>= shouldEqual 1

    it "refreshes token and retries once on 401 while preserving Idempotency-Key" do
      authCountRef <- liftEffect (Ref.new 0)
      orderReqsRef <- liftEffect (Ref.new ([] :: Array RecordedRequest))
      let
        handler req = case req.url of
          "/oauth/token" -> do
            n <- liftEffect $ Ref.modify (_ + 1) authCountRef
            pure $ jsonOk ("""{"access_token":"tok-""" <> show n <> """","expires_in":300}""")
          "/payments/v1/ecommerce/orders" -> do
            liftEffect $ Ref.modify_ (_ `snoc` req) orderReqsRef
            case Object.lookup "authorization" req.headers of
              Just "Bearer tok-1" -> pure $ jsonStatus 401 """{"message":"token revoked"}"""
              Just "Bearer tok-2" -> pure $ jsonOk """{"id":"bog-ord-42","_links":{"redirect":{"href":"https://pay.bog.ge/42"}}}"""
              _ -> pure $ jsonStatus 500 """{"message":"unexpected token"}"""
          _ -> pure $ jsonStatus 404 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        res <- createOrder client sampleOrderRequest
        res `shouldEqual` Right
          { orderId: "bog-ord-42"
          , redirectUrl: "https://pay.bog.ge/42"
          , detailsUrl: Nothing
          }
        liftEffect (Ref.read authCountRef) >>= shouldEqual 2
        orderReqs <- liftEffect (Ref.read orderReqsRef)
        length orderReqs `shouldEqual` 2
        for_ orderReqs \r ->
          Object.lookup "idempotency-key" r.headers `shouldEqual` Just "idem-order-001"

    it "does not loop on persistent 401 and classifies it as TransientOrInFlight" do
      authCountRef <- liftEffect (Ref.new 0)
      orderCountRef <- liftEffect (Ref.new 0)
      let
        handler req = case req.url of
          "/oauth/token" -> do
            n <- liftEffect $ Ref.modify (_ + 1) authCountRef
            pure $ jsonOk ("""{"access_token":"tok-""" <> show n <> """","expires_in":300}""")
          "/payments/v1/ecommerce/orders" -> do
            void $ liftEffect $ Ref.modify (_ + 1) orderCountRef
            pure $ jsonStatus 401 """{"message":"still unauthorized"}"""
          _ -> pure $ jsonStatus 404 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        res <- createOrder client sampleOrderRequest
        liftEffect (Ref.read authCountRef) >>= shouldEqual 2
        liftEffect (Ref.read orderCountRef) >>= shouldEqual 2
        case res of
          Left (TransientOrInFlight { reason: HttpStatus 401 _ }) -> pure unit
          other -> fail ("expected TransientOrInFlight 401, got: " <> show other)

    it "classifies OAuth token endpoint failure during createOrder as TransientOrInFlight" do
      let
        handler _ = pure $ jsonStatus 503 """{"error":"oauth_down"}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) (testConfig baseUrl)
        res <- createOrder client sampleOrderRequest
        case res of
          Left (TransientOrInFlight { reason: AuthError _ }) -> pure unit
          other -> fail ("expected TransientOrInFlight AuthError, got: " <> show other)

  describe "createOrder" do
    it "sends exact headers, Georgian/English Accept-Language, and exact GEL decimal JSON" do
      seenRef <- liftEffect (Ref.new ([] :: Array RecordedRequest))
      let
        handler req = case req.url of
          "/oauth/token" -> pure $ jsonOk """{"access_token":"tok-1","expires_in":300}"""
          "/payments/v1/ecommerce/orders" -> do
            liftEffect $ Ref.modify_ (_ `snoc` req) seenRef
            pure $ jsonStatus 201 """{"id":"bog-123","_links":{"redirect":{"href":"https://pay.bog.ge/123"},"details":{"href":"https://api.bog.ge/payments/v1/receipt/bog-123"}}}"""
          _ -> pure $ jsonStatus 404 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        rKa <- createOrder client sampleOrderRequest
        rKa `shouldEqual` Right
          { orderId: "bog-123"
          , redirectUrl: "https://pay.bog.ge/123"
          , detailsUrl: Just "https://api.bog.ge/payments/v1/receipt/bog-123"
          }
        void $ createOrder client (sampleOrderRequest { language = En, externalOrderId = "1234567890123456789012345" })
        seen <- liftEffect (Ref.read seenRef)
        case seen of
          [ kaReq, enReq ] -> do
            Object.lookup "accept-language" kaReq.headers `shouldEqual` Just "ka"
            Object.lookup "accept-language" enReq.headers `shouldEqual` Just "en"
            Object.lookup "idempotency-key" kaReq.headers `shouldEqual` Just "idem-order-001"
            kaReq.body `shouldEqual` encodeCreateOrderRequest sampleOrderRequest
            kaReq.body `shouldSatisfy` contains (Pattern "\"total_amount\":19.99")
            kaReq.body `shouldSatisfy` contains (Pattern "\"unit_price\":19.99")
            kaReq.body `shouldSatisfy` contains (Pattern "\"currency\":\"GEL\"")
            kaReq.body `shouldSatisfy` contains (Pattern "\"ttl\":15")
            kaReq.body `shouldSatisfy` contains (Pattern "\"external_order_id\":\"MV-2026-0001\"")
          _ -> fail "expected 2 createOrder requests"

    it "rejects invalid local requests as DefinitiveRefusal before hitting the network" do
      hitRef <- liftEffect (Ref.new false)
      let
        handler _ = do
          liftEffect $ Ref.write true hitRef
          pure $ jsonOk "{}"
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        let
          badRequests =
            [ sampleOrderRequest { externalOrderId = "12345678901234567890123456" } -- 26 chars
            , sampleOrderRequest { externalOrderId = "" }
            , sampleOrderRequest { ttlMinutes = 1 }
            , sampleOrderRequest { ttlMinutes = 1441 }
            , sampleOrderRequest { totalAmount = Tetri 0 }
            , sampleOrderRequest { basket = [] }
            , sampleOrderRequest { idempotencyKey = "" }
            ]
        for_ badRequests \badReq -> do
          res <- createOrder client badReq
          case res of
            Left (DefinitiveRefusal { status: Nothing }) -> pure unit
            other -> fail ("expected local DefinitiveRefusal, got: " <> show other)
        liftEffect (Ref.read hitRef) >>= shouldEqual false

    it "classifies 403, 408, 409, 429, and 5xx as TransientOrInFlight (never release stock)" do
      statusRef <- liftEffect (Ref.new 500)
      let
        handler req = case req.url of
          "/oauth/token" -> pure $ jsonOk """{"access_token":"tok-1","expires_in":300}"""
          "/payments/v1/ecommerce/orders" -> do
            code <- liftEffect (Ref.read statusRef)
            pure $ jsonStatus code """{"error":"temporary"}"""
          _ -> pure $ jsonStatus 404 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        for_ [ 403, 408, 409, 429, 500, 502, 503, 504 ] \code -> do
          liftEffect $ Ref.write code statusRef
          res <- createOrder client sampleOrderRequest
          case res of
            Left (TransientOrInFlight { reason: HttpStatus c _ }) | c == code -> pure unit
            other -> fail ("expected TransientOrInFlight " <> show code <> ", got: " <> show other)

    it "classifies definitive 4xx creation refusals (400, 404, 422) as DefinitiveRefusal" do
      statusRef <- liftEffect (Ref.new 400)
      let
        handler req = case req.url of
          "/oauth/token" -> pure $ jsonOk """{"access_token":"tok-1","expires_in":300}"""
          "/payments/v1/ecommerce/orders" -> do
            code <- liftEffect (Ref.read statusRef)
            pure $ jsonStatus code """{"error":"invalid payload"}"""
          _ -> pure $ jsonStatus 404 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        for_ [ 400, 404, 422 ] \code -> do
          liftEffect $ Ref.write code statusRef
          res <- createOrder client sampleOrderRequest
          case res of
            Left (DefinitiveRefusal { status: Just c }) | c == code -> pure unit
            other -> fail ("expected DefinitiveRefusal " <> show code <> ", got: " <> show other)

    it "classifies malformed 200 JSON, timeouts, and network errors as TransientOrInFlight" do
      let
        handler req = case req.url of
          "/oauth/token" -> pure $ jsonOk """{"access_token":"tok-1","expires_in":300}"""
          "/payments/v1/ecommerce/orders" -> pure $ jsonOk """{"unexpected":true}"""
          _ -> pure $ jsonStatus 404 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        res <- createOrder client sampleOrderRequest
        case res of
          Left (TransientOrInFlight { reason: InvalidResponse _ }) -> pure unit
          other -> fail ("expected TransientOrInFlight InvalidResponse, got: " <> show other)

      -- Timeout test
      let
        slowHandler req = case req.url of
          "/oauth/token" -> pure $ jsonOk """{"access_token":"tok-1","expires_in":300}"""
          _ -> pure { status: 200, body: "{}", delayMs: 250 }
      withMockServer slowHandler \baseUrl -> do
        let cfg = (testConfig baseUrl) { timeoutMs = 40 }
        client <- liftEffect $ newClientWithClock (pure 1000.0) cfg
        res <- createOrder client sampleOrderRequest
        case res of
          Left (TransientOrInFlight { reason: Timeout }) -> pure unit
          other -> fail ("expected TransientOrInFlight Timeout, got: " <> show other)

      -- Network error test (closed local port)
      let badCfg = (testConfig "http://127.0.0.1:1") { timeoutMs = 1000 }
      badClient <- liftEffect $ newClientWithClock (pure 1000.0) badCfg
      netRes <- createOrder badClient sampleOrderRequest
      case netRes of
        Left (TransientOrInFlight { reason: NetworkError }) -> pure unit
        other -> fail ("expected TransientOrInFlight NetworkError, got: " <> show other)

  describe "getReceipt" do
    it "decodes all BOG statuses (including unknown), exact tetri amounts, and currency" do
      let
        cases =
          [ { key: "created", expected: Created }
          , { key: "processing", expected: Processing }
          , { key: "completed", expected: Completed }
          , { key: "rejected", expected: Rejected }
          , { key: "refund_requested", expected: RefundRequested }
          , { key: "refunded", expected: Refunded }
          , { key: "refunded_partially", expected: RefundedPartially }
          , { key: "refund_refused", expected: OrderRefundRefused }
          , { key: "chargeback_pending", expected: UnknownStatus "chargeback_pending" }
          ]
      statusKeyRef <- liftEffect (Ref.new "completed")
      let
        handler req = case req.url of
          "/oauth/token" -> pure $ jsonOk """{"access_token":"tok-1","expires_in":300}"""
          "/payments/v1/receipt/bog-ord-99" -> do
            key <- liftEffect (Ref.read statusKeyRef)
            pure $ jsonOk
              ( """{"order_id":"bog-ord-99","external_order_id":"MV-99","order_status":{"key":""""
                  <> key
                  <> """","value":"Label"},"purchase_units":{"request_amount":"125.05","transfer_amount":"125.05","refund_amount":"0.00","currency_code":"GEL"}}"""
              )
          "/payments/v1/receipt/unpaid-ord" ->
            pure $ jsonOk
              """{"id":"unpaid-ord","external_order_id":null,"order_status":{"key":"rejected"},"purchase_units":{"request_amount":45.5,"transfer_amount":null,"currency_code":"GEL"}}"""
          "/payments/v1/receipt/missing-ord" ->
            pure $ jsonStatus 404 """{"message":"order not found"}"""
          _ -> pure $ jsonStatus 500 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        for_ cases \c -> do
          liftEffect $ Ref.write c.key statusKeyRef
          res <- getReceipt client "bog-ord-99"
          res `shouldEqual` Right
            { orderId: "bog-ord-99"
            , externalOrderId: Just "MV-99"
            , status: c.expected
            , requestAmount: Tetri 12505
            , transferAmount: Just (Tetri 12505)
            , refundAmount: Just (Tetri 0)
            , currency: "GEL"
            }
        unpaid <- getReceipt client "unpaid-ord"
        unpaid `shouldEqual` Right
          { orderId: "unpaid-ord"
          , externalOrderId: Nothing
          , status: Rejected
          , requestAmount: Tetri 4550
          , transferAmount: Nothing
          , refundAmount: Nothing
          , currency: "GEL"
          }
        missing <- getReceipt client "missing-ord"
        case missing of
          Left (ReceiptNotFound { status: 404 }) -> pure unit
          other -> fail ("expected ReceiptNotFound 404, got: " <> show other)

    it "handles 401 token refresh, 503 transient errors, and malformed JSON in getReceipt" do
      authCountRef <- liftEffect (Ref.new 0)
      let
        handler req = case req.url of
          "/oauth/token" -> do
            n <- liftEffect $ Ref.modify (_ + 1) authCountRef
            pure $ jsonOk ("""{"access_token":"rcpt-tok-""" <> show n <> """","expires_in":300}""")
          "/payments/v1/receipt/refresh-ord" ->
            case Object.lookup "authorization" req.headers of
              Just "Bearer rcpt-tok-1" -> pure $ jsonStatus 401 """{"message":"expired"}"""
              Just "Bearer rcpt-tok-2" -> pure $ jsonOk """{"order_id":"refresh-ord","order_status":{"key":"completed"},"purchase_units":{"request_amount":"25.00","transfer_amount":"25.00","currency_code":"GEL"}}"""
              _ -> pure $ jsonStatus 500 """{}"""
          "/payments/v1/receipt/down-ord" ->
            pure $ jsonStatus 503 """{"message":"unavailable"}"""
          "/payments/v1/receipt/bad-json" ->
            pure $ jsonOk """{"order_id":"bad-json","order_status":{"key":"completed"},"purchase_units":{"request_amount":"not-a-price","currency_code":"GEL"}}"""
          _ -> pure $ jsonStatus 404 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) (testConfig baseUrl)
        refreshed <- getReceipt client "refresh-ord"
        (map _.transferAmount refreshed) `shouldEqual` Right (Just (Tetri 2500))
        liftEffect (Ref.read authCountRef) >>= shouldEqual 2
        down <- getReceipt client "down-ord"
        case down of
          Left (ReceiptTransient { reason: HttpStatus 503 _ }) -> pure unit
          other -> fail ("expected ReceiptTransient 503, got: " <> show other)
        badJson <- getReceipt client "bad-json"
        case badJson of
          Left (ReceiptDecodeError _) -> pure unit
          other -> fail ("expected ReceiptDecodeError, got: " <> show other)

  describe "refund" do
    it "sends Idempotency-Key for full refund and handles request_received, refusal, and transient errors" do
      modeRef <- liftEffect (Ref.new "ok")
      reqRef <- liftEffect (Ref.new ([] :: Array RecordedRequest))
      let
        handler req = case req.url of
          "/oauth/token" -> pure $ jsonOk """{"access_token":"tok-1","expires_in":300}"""
          "/payments/v1/payment/refund/bog-ord-77" -> do
            liftEffect $ Ref.modify_ (_ `snoc` req) reqRef
            mode <- liftEffect (Ref.read modeRef)
            pure case mode of
              "ok" -> jsonStatus 202 """{"key":"request_received","message":"Refund request received","action_id":"act-uuid-1"}"""
              "refused-key" -> jsonOk """{"key":"already_refunded","message":"Order already refunded"}"""
              "refused-400" -> jsonStatus 400 """{"message":"Cannot refund rejected order"}"""
              "transient-409" -> jsonStatus 409 """{"message":"Idempotency conflict in progress"}"""
              _ -> jsonStatus 503 """{"message":"Service unavailable"}"""
          _ -> pure $ jsonStatus 404 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) ((testConfig baseUrl) { apiBaseUrl = baseUrl <> "/" })
        let rreq = { orderId: "bog-ord-77", idempotencyKey: "refund-idem-77" }
        okRes <- refund client rreq
        okRes `shouldEqual` Right { actionId: "act-uuid-1", message: Just "Refund request received" }

        reqs <- liftEffect (Ref.read reqRef)
        case reqs of
          [ first ] -> do
            first.method `shouldEqual` "POST"
            first.body `shouldEqual` "{}"
            Object.lookup "idempotency-key" first.headers `shouldEqual` Just "refund-idem-77"
          _ -> fail "expected 1 refund request"

        liftEffect $ Ref.write "refused-key" modeRef
        refusedKey <- refund client rreq
        case refusedKey of
          Left (RefundRefused { key: Just "already_refunded" }) -> pure unit
          other -> fail ("expected RefundRefused already_refunded, got: " <> show other)

        liftEffect $ Ref.write "refused-400" modeRef
        refused400 <- refund client rreq
        case refused400 of
          Left (RefundRefused { status: Just 400 }) -> pure unit
          other -> fail ("expected RefundRefused 400, got: " <> show other)

        liftEffect $ Ref.write "transient-409" modeRef
        transient409 <- refund client rreq
        case transient409 of
          Left (RefundTransient { reason: HttpStatus 409 _ }) -> pure unit
          other -> fail ("expected RefundTransient 409, got: " <> show other)

    it "refreshes token on 401 during refund while preserving Idempotency-Key" do
      authCountRef <- liftEffect (Ref.new 0)
      seenKeysRef <- liftEffect (Ref.new ([] :: Array (Maybe String)))
      let
        handler req = case req.url of
          "/oauth/token" -> do
            n <- liftEffect $ Ref.modify (_ + 1) authCountRef
            pure $ jsonOk ("""{"access_token":"ref-tok-""" <> show n <> """","expires_in":300}""")
          "/payments/v1/payment/refund/bog-ord-88" -> do
            liftEffect $ Ref.modify_ (_ `snoc` Object.lookup "idempotency-key" req.headers) seenKeysRef
            case Object.lookup "authorization" req.headers of
              Just "Bearer ref-tok-1" -> pure $ jsonStatus 401 """{"message":"expired"}"""
              Just "Bearer ref-tok-2" -> pure $ jsonStatus 202 """{"key":"request_received","action_id":"act-88"}"""
              _ -> pure $ jsonStatus 500 """{}"""
          _ -> pure $ jsonStatus 404 """{}"""
      withMockServer handler \baseUrl -> do
        client <- liftEffect $ newClientWithClock (pure 1000.0) (testConfig baseUrl)
        res <- refund client { orderId: "bog-ord-88", idempotencyKey: "refund-idem-88" }
        res `shouldEqual` Right { actionId: "act-88", message: Nothing }
        liftEffect (Ref.read authCountRef) >>= shouldEqual 2
        liftEffect (Ref.read seenKeysRef) >>= shouldEqual [ Just "refund-idem-88", Just "refund-idem-88" ]

  describe "verifyCallback (SHA256withRSA)" do
    it "verifies valid signatures and rejects tampered body, wrong key, missing/malformed base64, and invalid JSON" do
      CryptoKeyPair { privateKey: priv1, publicKey: pub1 } <-
        KeyGen.generateKeyPair
          (KeyGen.rsa RSA.rsaPKCS1 2048 KeyGen.exp65537 Hash.sha256)
          true
          [ KeyTypes.sign, KeyTypes.verify ]
      CryptoKeyPair { publicKey: pub2 } <-
        KeyGen.generateKeyPair
          (KeyGen.rsa RSA.rsaPKCS1 2048 KeyGen.exp65537 Hash.sha256)
          true
          [ KeyTypes.sign, KeyTypes.verify ]
      pem1 <- exportPublicKeyPem pub1
      pem2 <- exportPublicKeyPem pub2

      let
        rawBody =
          """{"event":"order_payment","zoned_request_time":"2026-12-23T12:30:45.123456Z","body":{"order_id":"bog-cb-1","external_order_id":"MV-ფირფიტა-1","order_status":{"key":"completed","value":"Completed"},"purchase_units":{"request_amount":"89.50","transfer_amount":"89.50","refund_amount":"0.00","currency_code":"GEL"}}}"""
      sigB64 <- signUtf8Base64 priv1 rawBody

      -- 1. Valid signature
      valid <- verifyCallback { publicKeyPem: pem1, signature: Just sigB64, rawBody }
      valid `shouldEqual` Right
        { event: "order_payment"
        , zonedRequestTime: Just "2026-12-23T12:30:45.123456Z"
        , orderId: "bog-cb-1"
        , externalOrderId: Just "MV-ფირფიტა-1"
        , status: Completed
        , requestAmount: Just (Tetri 8950)
        , transferAmount: Just (Tetri 8950)
        , refundAmount: Just (Tetri 0)
        , currency: Just "GEL"
        }

      -- 1b. Valid signature with CRLF-wrapped PEM public key and surrounding whitespace
      let crlfPem = "  \r\n" <> pem1 <> "\r\n  "
      validCrlf <- verifyCallback { publicKeyPem: crlfPem, signature: Just (" " <> sigB64 <> "\n"), rawBody }
      (map _.orderId validCrlf) `shouldEqual` Right "bog-cb-1"

      -- 2. Tampered body (even trailing space or changed amount)
      tampered <- verifyCallback { publicKeyPem: pem1, signature: Just sigB64, rawBody: rawBody <> " " }
      tampered `shouldEqual` Left InvalidSignature

      -- 3. Wrong public key
      wrongKey <- verifyCallback { publicKeyPem: pem2, signature: Just sigB64, rawBody }
      wrongKey `shouldEqual` Left InvalidSignature

      -- 4. Missing signature
      verifyCallback { publicKeyPem: pem1, signature: Nothing, rawBody } >>= shouldEqual (Left MissingSignature)
      verifyCallback { publicKeyPem: pem1, signature: Just "   ", rawBody } >>= shouldEqual (Left MissingSignature)

      -- 5. Malformed base64 signatures
      for_ [ "not-base64!!!", "abc", "====", "ab=c" ] \badSig -> do
        badRes <- verifyCallback { publicKeyPem: pem1, signature: Just badSig, rawBody }
        case badRes of
          Left (MalformedSignature _) -> pure unit
          other -> fail ("expected MalformedSignature for " <> show badSig <> ", got: " <> show other)

      -- 6. Invalid PEM public key
      badPem <- verifyCallback { publicKeyPem: "not a pem key", signature: Just sigB64, rawBody }
      case badPem of
        Left (InvalidPublicKey _) -> pure unit
        other -> fail ("expected InvalidPublicKey, got: " <> show other)

      -- 7. Signature checked BEFORE JSON parsing (tampered invalid JSON -> InvalidSignature, not InvalidPayload)
      tamperedInvalidJson <- verifyCallback { publicKeyPem: pem1, signature: Just sigB64, rawBody: "{not valid json" }
      tamperedInvalidJson `shouldEqual` Left InvalidSignature

      -- 8. Valid signature over invalid JSON -> InvalidPayload
      badPayloadSig <- signUtf8Base64 priv1 "{not valid json"
      invalidPayload <- verifyCallback { publicKeyPem: pem1, signature: Just badPayloadSig, rawBody: "{not valid json" }
      case invalidPayload of
        Left (InvalidPayload _) -> pure unit
        other -> fail ("expected InvalidPayload, got: " <> show other)

      -- 9. Exact raw-byte verification via verifyCallbackBytes (including non-zero byteOffset slice)
      let
        prefix = "GARBAGE"
        suffix = "TRAILING"
        paddedAb = toArrayBuffer (fromString (prefix <> rawBody <> suffix) UTF8)
        rawByteLen = size (fromString rawBody UTF8)
        prefixByteLen = size (fromString prefix UTF8)
      slicedBytes :: Uint8Array <- liftEffect (Typed.part paddedAb prefixByteLen rawByteLen)
      validBytes <- verifyCallbackBytes { publicKeyPem: pem1, signature: Just sigB64, rawBody: slicedBytes }
      (map _.orderId validBytes) `shouldEqual` Right "bog-cb-1"

      wrongSlice :: Uint8Array <- liftEffect (Typed.part paddedAb 0 rawByteLen)
      badBytes <- verifyCallbackBytes { publicKeyPem: pem1, signature: Just sigB64, rawBody: wrongSlice }
      badBytes `shouldEqual` Left InvalidSignature

exportPublicKeyPem :: KeyTypes.CryptoKey -> Aff String
exportPublicKeyPem pubKey = do
  spkiBuf <- KeyTypes.exportKey KeyTypes.spki pubKey
  let b64 = toString Base64 (fromArrayBuffer spkiBuf)
  pure ("-----BEGIN PUBLIC KEY-----\n" <> b64 <> "\n-----END PUBLIC KEY-----\n")

signUtf8Base64 :: KeyTypes.CryptoKey -> String -> Aff String
signUtf8Base64 privKey payload = do
  let bodyBuf = toArrayBuffer (fromString payload UTF8)
  sigBuf <- SubtleSign.sign SubtleSign.rsaPKCS1 privKey bodyBuf
  pure (toString Base64 (fromArrayBuffer sigBuf))
