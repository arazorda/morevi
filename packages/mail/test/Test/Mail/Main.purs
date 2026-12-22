-- | Tests for `packages/mail` covering bilingual templates, HTML escaping, GEL formatting,
-- | Resend HTTP client behavior, Idempotency-Key forwarding, error classification, and timeouts.
module Test.Mail.Main where

import Prelude

import Data.Array (length, snoc)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, bracket, delay, launchAff_, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref as Ref
import Foreign.Object (Object)
import Foreign.Object as Object
import Mail
  ( Config
  , EmailTemplate(..)
  , MailError(..)
  , RetryReason(..)
  , defaultConfig
  , escapeHtml
  , isRetryable
  , newClient
  , renderEmail
  , renderLoginCode
  , renderOrderConfirmed
  , renderOrderReady
  , renderOrderRefunded
  , renderShopAlert
  , safeHref
  , sendEmail
  , sendLoginCode
  , sendTemplate
  )
import Morevi.Language (Language(..))
import Morevi.Money (Money(..))
import Morevi.Order (AlertKind(..))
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
import Yoga.JSON (readJSON)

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
  (defaultConfig { apiKey: "re_test_secret_123", from: "Morevi <no-reply@morevi.ge>" })
    { apiBaseUrl = baseUrl
    , timeoutMs = 2000
    }

jsonReply :: Int -> String -> MockResponse
jsonReply status body = { status, headers: [], body, delayMs: 0 }

type DecodedMailPayload =
  { from :: String
  , to :: Array String
  , subject :: String
  , html :: String
  , text :: String
  , reply_to :: Maybe String
  }

spec :: Spec Unit
spec = do
  describe "Mail.Templates" do
    it "escapes HTML special characters while preserving Georgian UTF-8" do
      escapeHtml """<script>alert("მორევი & 'vinyl'")</script>"""
        `shouldEqual` "&lt;script&gt;alert(&quot;მორევი &amp; &#39;vinyl&#39;&quot;)&lt;/script&gt;"
      safeHref "https://morevi.ge/order/tok?a=1&b=2"
        `shouldEqual` "https://morevi.ge/order/tok?a=1&amp;b=2"
      safeHref "javascript:alert(1)" `shouldEqual` "#"

    it "renders Login OTP code in Georgian and English with 10-minute validity" do
      let
        ka = renderLoginCode { language: Ka, code: "482913" }
        en = renderLoginCode { language: En, code: "482913" }
      ka.subject `shouldSatisfy` contains (Pattern "შესვლის კოდი")
      ka.html `shouldSatisfy` contains (Pattern "lang=\"ka\"")
      ka.html `shouldSatisfy` contains (Pattern "482913")
      ka.html `shouldSatisfy` contains (Pattern "10 წუთის")
      ka.text `shouldSatisfy` contains (Pattern "482913")
      ka.text `shouldSatisfy` contains (Pattern "10 წუთის")

      en.subject `shouldSatisfy` contains (Pattern "login code")
      en.html `shouldSatisfy` contains (Pattern "lang=\"en\"")
      en.html `shouldSatisfy` contains (Pattern "482913")
      en.html `shouldSatisfy` contains (Pattern "10 minutes")
      en.text `shouldSatisfy` contains (Pattern "482913")
      en.text `shouldSatisfy` contains (Pattern "10 minutes")

    it "renders Order Confirmed in Ka and En with GEL totals, pickup note, tokenised link, and HTML escaping" do
      let
        orderData lang =
          { language: lang
          , orderNumber: "MV-2026-0042"
          , items:
              [ { title: """Björk — "Homogenic" <1st Press> & OBI"""
                , quantity: 1
                , unitPrice: Money 12550
                , lineTotal: Money 12550
                }
              , { title: "თბილისის ჯაზ-კვარტეტი (LP)"
                , quantity: 2
                , unitPrice: Money 4500
                , lineTotal: Money 9000
                }
              ]
          , total: Money 21550
          , orderUrl: "https://morevi.ge/orders/MV-2026-0042?token=secret&lang=ka"
          , pickupNote: Nothing
          }
        ka = renderOrderConfirmed (orderData Ka)
        en = renderOrderConfirmed (orderData En)

      ka.subject `shouldSatisfy` contains (Pattern "MV-2026-0042")
      ka.subject `shouldSatisfy` contains (Pattern "დადასტურებულია")
      ka.html `shouldSatisfy` contains (Pattern "215.50 GEL")
      ka.html `shouldSatisfy` contains (Pattern "125.50 GEL")
      ka.html `shouldSatisfy` contains (Pattern "90.00 GEL")
      ka.html `shouldSatisfy` contains (Pattern "თბილისის ჯაზ-კვარტეტი (LP)")
      ka.html `shouldSatisfy` contains (Pattern "Björk — &quot;Homogenic&quot; &lt;1st Press&gt; &amp; OBI")
      ka.html `shouldSatisfy` (not <<< contains (Pattern "<1st Press>"))
      ka.html `shouldSatisfy` contains (Pattern "href=\"https://morevi.ge/orders/MV-2026-0042?token=secret&amp;lang=ka\"")
      ka.html `shouldSatisfy` contains (Pattern "მაღაზიაში")
      ka.text `shouldSatisfy` contains (Pattern "215.50 GEL")
      ka.text `shouldSatisfy` contains (Pattern "https://morevi.ge/orders/MV-2026-0042?token=secret&lang=ka")

      en.subject `shouldSatisfy` contains (Pattern "Order confirmed")
      en.html `shouldSatisfy` contains (Pattern "215.50 GEL")
      en.html `shouldSatisfy` contains (Pattern "Shop pickup")
      en.text `shouldSatisfy` contains (Pattern "Total: 215.50 GEL")

    it "renders Order Ready and Order Refunded in Ka and En" do
      let
        readyKa = renderOrderReady
          { language: Ka
          , orderNumber: "MV-100"
          , orderUrl: "https://morevi.ge/orders/MV-100?token=t1"
          , pickupNote: Just { ka: "პუშკინის ქ. 10, 12:00-20:00", en: "10 Pushkin St, 12:00-20:00" }
          }
        readyEn = renderOrderReady
          { language: En
          , orderNumber: "MV-100"
          , orderUrl: "https://morevi.ge/en/orders/MV-100?token=t1"
          , pickupNote: Just { ka: "პუშკინის ქ. 10, 12:00-20:00", en: "10 Pushkin St, 12:00-20:00" }
          }
        refundedKa = renderOrderRefunded
          { language: Ka
          , orderNumber: "MV-101"
          , amount: Money 8905
          , orderUrl: "https://morevi.ge/orders/MV-101?token=t2"
          }
        refundedEn = renderOrderRefunded
          { language: En
          , orderNumber: "MV-101"
          , amount: Money 8905
          , orderUrl: "https://morevi.ge/en/orders/MV-101?token=t2"
          }
      readyKa.subject `shouldSatisfy` contains (Pattern "მზადაა")
      readyKa.html `shouldSatisfy` contains (Pattern "პუშკინის ქ. 10")
      readyEn.subject `shouldSatisfy` contains (Pattern "ready for pickup")
      readyEn.text `shouldSatisfy` contains (Pattern "10 Pushkin St")

      refundedKa.subject `shouldSatisfy` contains (Pattern "დაბრუნებულია")
      refundedKa.html `shouldSatisfy` contains (Pattern "89.05 GEL")
      refundedEn.subject `shouldSatisfy` contains (Pattern "Order refunded")
      refundedEn.text `shouldSatisfy` contains (Pattern "89.05 GEL")

    it "renders all Shop Ops Alert kinds in Ka and En with HTML escaping" do
      let
        allKinds =
          [ RefundRefusedAlert
          , EmailFailedAlert
          , AmountMismatchAlert
          , BankWaitTooLongAlert
          ]
      for_ allKinds \kind -> do
        let
          ka = renderShopAlert
            { language: Ka
            , kind
            , orderNumber: Just "MV-ALERT-9"
            , detail: "Expected 50.00 GEL <actual 40.00 GEL>"
            }
          en = renderEmail
            ( ShopAlert
                { language: En
                , kind
                , orderNumber: Just "MV-ALERT-9"
                , detail: "Expected 50.00 GEL <actual 40.00 GEL>"
                }
            )
        ka.subject `shouldSatisfy` contains (Pattern "[Morevi გაფრთხილება]")
        ka.subject `shouldSatisfy` contains (Pattern "MV-ALERT-9")
        ka.html `shouldSatisfy` contains (Pattern "&lt;actual 40.00 GEL&gt;")
        ka.html `shouldSatisfy` (not <<< contains (Pattern "<actual"))

        en.subject `shouldSatisfy` contains (Pattern "[Morevi Alert]")
        en.subject `shouldSatisfy` contains (Pattern "MV-ALERT-9")
        en.text `shouldSatisfy` contains (Pattern "Expected 50.00 GEL <actual 40.00 GEL>")

      let
        noOrderAlert = renderShopAlert
          { language: En
          , kind: EmailFailedAlert
          , orderNumber: Nothing
          , detail: "Outbox exhausted retries"
          }
      noOrderAlert.subject `shouldSatisfy` contains (Pattern "[Morevi Alert]")
      noOrderAlert.subject `shouldSatisfy` (not <<< contains (Pattern "—"))
      noOrderAlert.text `shouldSatisfy` contains (Pattern "Outbox exhausted retries")

  describe "Mail HTTP client (Resend-compatible)" do
    it "sends POST /emails with Bearer auth, Georgian UTF-8 JSON, reply_to, and Idempotency-Key forwarding" do
      reqsRef <- liftEffect (Ref.new ([] :: Array RecordedRequest))
      let
        handler req = do
          liftEffect $ Ref.modify_ (_ `snoc` req) reqsRef
          pure $ jsonReply 200 """{"id":"em_01JABC123"}"""
      withMockServer handler \baseUrl -> do
        let
          client = newClient
            ( (testConfig baseUrl)
                { apiBaseUrl = baseUrl <> "/"
                , replyTo = Just "shop@morevi.ge"
                }
            )
        res1 <- sendTemplate client
          { to: "buyer@example.com"
          , replyTo: Nothing
          , idempotencyKey: Just "outbox-email-42"
          , template: OrderConfirmed
              { language: Ka
              , orderNumber: "MV-42"
              , items:
                  [ { title: "თბილისი — ფირფიტა", quantity: 1, unitPrice: Money 7500, lineTotal: Money 7500 } ]
              , total: Money 7500
              , orderUrl: "https://morevi.ge/orders/MV-42?token=abc"
              , pickupNote: Nothing
              }
          }
        res1 `shouldEqual` Right { id: "em_01JABC123" }

        -- Direct OTP email must omit Idempotency-Key
        res2 <- sendLoginCode client
          { to: "buyer@example.com"
          , language: Ka
          , code: "123456"
          }
        res2 `shouldEqual` Right { id: "em_01JABC123" }

        reqs <- liftEffect (Ref.read reqsRef)
        case reqs of
          [ outboxReq, otpReq ] -> do
            outboxReq.method `shouldEqual` "POST"
            outboxReq.url `shouldEqual` "/emails"
            Object.lookup "authorization" outboxReq.headers `shouldEqual` Just "Bearer re_test_secret_123"
            Object.lookup "idempotency-key" outboxReq.headers `shouldEqual` Just "outbox-email-42"
            case readJSON outboxReq.body of
              Left err -> fail ("could not decode outgoing mail JSON: " <> show err)
              Right (payload :: DecodedMailPayload) -> do
                payload.from `shouldEqual` "Morevi <no-reply@morevi.ge>"
                payload.to `shouldEqual` [ "buyer@example.com" ]
                payload.reply_to `shouldEqual` Just "shop@morevi.ge"
                payload.subject `shouldSatisfy` contains (Pattern "შეკვეთა დადასტურებულია")
                payload.html `shouldSatisfy` contains (Pattern "თბილისი — ფირფიტა")
                payload.text `shouldSatisfy` contains (Pattern "75.00 GEL")

            otpReq.method `shouldEqual` "POST"
            otpReq.url `shouldEqual` "/emails"
            Object.lookup "idempotency-key" otpReq.headers `shouldEqual` Nothing
          _ -> fail ("expected 2 mail requests, got " <> show (length reqs))

    it "classifies permanent 4xx rejections (400, 401, 403, 422) as PermanentRejection" do
      statusRef <- liftEffect (Ref.new 422)
      let
        handler _ = do
          code <- liftEffect (Ref.read statusRef)
          pure $ jsonReply code """{"statusCode":422,"name":"validation_error","message":"Invalid `to` email address"}"""
      withMockServer handler \baseUrl -> do
        let client = newClient (testConfig baseUrl)
        for_ [ 400, 401, 403, 404, 422 ] \code -> do
          liftEffect $ Ref.write code statusRef
          res <- sendEmail client
            { to: "bad-address"
            , subject: "Test"
            , html: "<p>Hi</p>"
            , text: "Hi"
            , replyTo: Nothing
            , idempotencyKey: Just "outbox-perm-1"
            }
          case res of
            Left err@(PermanentRejection { status: Just s, errorName: Just "validation_error", message }) | s == code -> do
              isRetryable err `shouldEqual` false
              message `shouldEqual` "Invalid `to` email address"
            other -> fail ("expected PermanentRejection " <> show code <> ", got: " <> show other)

    it "classifies 408, 409 (concurrent idempotency), 429 (with Retry-After), and 5xx as RetryableFailure" do
      modeRef <- liftEffect (Ref.new { status: 429, retryAfter: Just "12", name: "rate_limit_exceeded" })
      let
        handler _ = do
          m <- liftEffect (Ref.read modeRef)
          let
            headers = case m.retryAfter of
              Just val -> [ { name: "retry-after", value: val } ]
              Nothing -> []
          pure
            { status: m.status
            , headers
            , body: """{"name":"""" <> m.name <> """","message":"Retryable error"}"""
            , delayMs: 0
            }
      withMockServer handler \baseUrl -> do
        let client = newClient (testConfig baseUrl)
        for_
          [ { status: 408, retryAfter: Nothing, expectedRetryAfter: Nothing, name: "timeout" }
          , { status: 409, retryAfter: Nothing, expectedRetryAfter: Nothing, name: "concurrent_idempotent_requests" }
          , { status: 429, retryAfter: Just "12", expectedRetryAfter: Just 12, name: "rate_limit_exceeded" }
          , { status: 500, retryAfter: Nothing, expectedRetryAfter: Nothing, name: "internal_server_error" }
          , { status: 502, retryAfter: Nothing, expectedRetryAfter: Nothing, name: "bad_gateway" }
          , { status: 503, retryAfter: Just "5", expectedRetryAfter: Just 5, name: "service_unavailable" }
          , { status: 504, retryAfter: Nothing, expectedRetryAfter: Nothing, name: "gateway_timeout" }
          ]
          \c -> do
            liftEffect $ Ref.write { status: c.status, retryAfter: c.retryAfter, name: c.name } modeRef
            res <- sendEmail client
              { to: "buyer@example.com"
              , subject: "Test"
              , html: "<p>Hi</p>"
              , text: "Hi"
              , replyTo: Nothing
              , idempotencyKey: Just "outbox-retry-1"
              }
            case res of
              Left err@(RetryableFailure { reason: HttpStatus s _, retryAfterSeconds }) | s == c.status -> do
                isRetryable err `shouldEqual` true
                retryAfterSeconds `shouldEqual` c.expectedRetryAfter
              other -> fail ("expected RetryableFailure " <> show c.status <> ", got: " <> show other)

        -- Mismatched idempotency payload on 409 stays a PermanentRejection
        liftEffect $ Ref.write { status: 409, retryAfter: Nothing, name: "invalid_idempotent_request" } modeRef
        perm409 <- sendEmail client
          { to: "buyer@example.com"
          , subject: "Test"
          , html: "<p>Hi</p>"
          , text: "Hi"
          , replyTo: Nothing
          , idempotencyKey: Just "outbox-retry-1"
          }
        case perm409 of
          Left err@(PermanentRejection { status: Just 409, errorName: Just "invalid_idempotent_request" }) ->
            isRetryable err `shouldEqual` false
          other -> fail ("expected PermanentRejection 409, got: " <> show other)

    it "rejects locally invalid requests as PermanentRejection without calling the network" do
      hitRef <- liftEffect (Ref.new false)
      let
        handler _ = do
          liftEffect $ Ref.write true hitRef
          pure $ jsonReply 200 """{"id":"em_never"}"""
      withMockServer handler \baseUrl -> do
        let client = newClient (testConfig baseUrl)
        res <- sendEmail client
          { to: "   "
          , subject: "Hello"
          , html: "<p>Hi</p>"
          , text: "Hi"
          , replyTo: Nothing
          , idempotencyKey: Nothing
          }
        case res of
          Left err@(PermanentRejection { status: Nothing }) -> isRetryable err `shouldEqual` false
          other -> fail ("expected local PermanentRejection, got: " <> show other)
        liftEffect (Ref.read hitRef) >>= shouldEqual false

    it "handles timeouts, malformed 2xx bodies, and network failures as RetryableFailure" do
      let
        slowHandler _ = pure { status: 200, headers: [], body: """{"id":"em_slow"}""", delayMs: 250 }
      withMockServer slowHandler \baseUrl -> do
        let client = newClient ((testConfig baseUrl) { timeoutMs = 40 })
        res <- sendEmail client
          { to: "buyer@example.com"
          , subject: "Slow"
          , html: "<p>Slow</p>"
          , text: "Slow"
          , replyTo: Nothing
          , idempotencyKey: Just "outbox-timeout-1"
          }
        case res of
          Left err@(RetryableFailure { reason: Timeout }) -> isRetryable err `shouldEqual` true
          other -> fail ("expected RetryableFailure Timeout, got: " <> show other)

      let
        badBodyHandler _ = pure $ jsonReply 200 """{"unexpected":true}"""
      withMockServer badBodyHandler \baseUrl -> do
        let client = newClient (testConfig baseUrl)
        res <- sendEmail client
          { to: "buyer@example.com"
          , subject: "Bad200"
          , html: "<p>Hi</p>"
          , text: "Hi"
          , replyTo: Nothing
          , idempotencyKey: Nothing
          }
        case res of
          Left (RetryableFailure { reason: InvalidResponse _ }) -> pure unit
          other -> fail ("expected RetryableFailure InvalidResponse, got: " <> show other)

      let downClient = newClient ((testConfig "http://127.0.0.1:1") { timeoutMs = 1000 })
      netRes <- sendEmail downClient
        { to: "buyer@example.com"
        , subject: "Down"
        , html: "<p>Hi</p>"
        , text: "Hi"
        , replyTo: Nothing
        , idempotencyKey: Nothing
        }
      case netRes of
        Left (RetryableFailure { reason: NetworkError _ }) -> pure unit
        other -> fail ("expected RetryableFailure NetworkError, got: " <> show other)
