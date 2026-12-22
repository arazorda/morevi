-- | Bank of Georgia E-Commerce Payments API client and callback verifier.
module Bank
  ( BankClient
  , createOrder
  , getReceipt
  , module Bank.Money
  , module Bank.Types
  , newClient
  , newClientWithClock
  , refund
  , verifyCallback
  , verifyCallbackBytes
  ) where

import Prelude

import Bank.Money (Tetri(..), formatLari, parseLari)
import Bank.Server (HttpOutcome(..))
import Bank.Server as Server
import Bank.Types
  ( BasketItem
  , CallbackError(..)
  , CallbackPayload
  , Config
  , CreateOrderFailure(..)
  , CreateOrderRequest
  , CreatedOrder
  , Language(..)
  , OrderStatus(..)
  , Receipt
  , ReceiptError(..)
  , RedirectUrls
  , RefundAccepted
  , RefundError(..)
  , RefundRequest
  , TokenResponse
  , TransientReason(..)
  , classifyCreateOrderStatus
  , classifyRefundStatus
  , decodeCallbackPayload
  , decodeCreatedOrder
  , decodeReceipt
  , decodeRefundResponse
  , decodeTokenResponse
  , defaultApiBaseUrl
  , defaultAuthUrl
  , defaultConfig
  , encodeCreateOrderRequest
  , extractSpkiBase64
  , isTransientStatus
  , languageHeader
  , parseOrderStatus
  , validateBase64
  , validateCreateOrderRequest
  )
import Data.ArrayBuffer.Types (Uint8Array)
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String as String
import Effect (Effect)
import Effect.AVar as EffectAVar
import Effect.Aff (Aff, bracket)
import Effect.Aff.AVar (AVar)
import Effect.Aff.AVar as AVar
import Effect.Class (liftEffect)
import Effect.Now (now)
import Effect.Ref (Ref)
import Effect.Ref as Ref

type CachedToken =
  { accessToken :: String
  , expiresAtMs :: Number
  }

newtype BankClient = BankClient
  { config :: Config
  , tokenCache :: Ref (Maybe CachedToken)
  , refreshLock :: AVar Unit
  , nowMs :: Effect Number
  }

-- | Creates a client backed by an in-memory OAuth2 token cache using the system clock.
newClient :: Config -> Effect BankClient
newClient = newClientWithClock systemClockMs

-- | Creates a client with an injectable millisecond clock (useful for deterministic expiry tests).
newClientWithClock :: Effect Number -> Config -> Effect BankClient
newClientWithClock clockMs config = do
  tokenCache <- Ref.new Nothing
  refreshLock <- EffectAVar.new unit
  pure (BankClient { config, tokenCache, refreshLock, nowMs: clockMs })

systemClockMs :: Effect Number
systemClockMs = unwrap <<< unInstant <$> now

-- | Creates a BOG E-Commerce order (`POST /payments/v1/ecommerce/orders`).
-- |
-- | Returns `Left (DefinitiveRefusal _)` ONLY for local validation errors or definitive non-retryable
-- | `4xx` creation refusals. Auth/rate-limit/conflict/timeout/5xx/network/unparseable-2xx errors are
-- | returned as `Left (TransientOrInFlight _)` so callers never release stock prematurely.
createOrder :: BankClient -> CreateOrderRequest -> Aff (Either CreateOrderFailure CreatedOrder)
createOrder client@(BankClient { config }) req = case validateCreateOrderRequest req of
  Left refusal -> pure (Left refusal)
  Right _ -> do
    let encodedBody = encodeCreateOrderRequest req
    outcome <- withBearer client \bearerToken ->
      Server.postOrder
        { apiBaseUrl: config.apiBaseUrl
        , bearerToken
        , idempotencyKey: req.idempotencyKey
        , acceptLanguage: languageHeader req.language
        , body: encodedBody
        , timeoutMs: config.timeoutMs
        }
    pure case outcome of
      Left reason ->
        Left
          ( TransientOrInFlight
              { reason
              , message: transientMessage "createOrder" reason
              }
          )
      Right { status, body }
        | status >= 200 && status < 300 ->
            case decodeCreatedOrder body of
              Right created -> Right created
              Left err ->
                Left
                  ( TransientOrInFlight
                      { reason: InvalidResponse err
                      , message: "BOG createOrder returned undecodable 2xx response: " <> err
                      }
                  )
        | otherwise -> Left (classifyCreateOrderStatus status body)

-- | Fetches authoritative payment status, amounts (in tetri), and currency (`GET /payments/v1/receipt/:order_id`).
getReceipt :: BankClient -> String -> Aff (Either ReceiptError Receipt)
getReceipt client@(BankClient { config }) orderId
  | String.length orderId == 0 = pure (Left (ReceiptDecodeError "orderId must not be empty"))
  | otherwise = do
      outcome <- withBearer client \bearerToken ->
        Server.getReceipt
          { apiBaseUrl: config.apiBaseUrl
          , bearerToken
          , orderId
          , timeoutMs: config.timeoutMs
          }
      pure case outcome of
        Left reason ->
          Left
            ( ReceiptTransient
                { reason
                , message: transientMessage "getReceipt" reason
                }
            )
        Right { status, body }
          | status >= 200 && status < 300 ->
              case decodeReceipt body of
                Right receipt -> Right receipt
                Left err -> Left (ReceiptDecodeError err)
          | status == 404 ->
              Left (ReceiptNotFound { status, body })
          | otherwise ->
              Left
                ( ReceiptTransient
                    { reason: HttpStatus status body
                    , message: "BOG getReceipt failed with HTTP " <> show status
                    }
                )

-- | Requests a full refund (`POST /payments/v1/payment/refund/:order_id`) with an `Idempotency-Key`.
-- | BOG processes refunds asynchronously and confirms receipt with `key: "request_received"`.
refund :: BankClient -> RefundRequest -> Aff (Either RefundError RefundAccepted)
refund client@(BankClient { config }) req
  | String.length req.orderId == 0 =
      pure (Left (RefundRefused { status: Nothing, key: Nothing, message: "orderId must not be empty", body: "" }))
  | String.length req.idempotencyKey == 0 =
      pure (Left (RefundRefused { status: Nothing, key: Nothing, message: "idempotencyKey must not be empty", body: "" }))
  | otherwise = do
      outcome <- withBearer client \bearerToken ->
        Server.postRefund
          { apiBaseUrl: config.apiBaseUrl
          , bearerToken
          , orderId: req.orderId
          , idempotencyKey: req.idempotencyKey
          , timeoutMs: config.timeoutMs
          }
      pure case outcome of
        Left reason ->
          Left
            ( RefundTransient
                { reason
                , message: transientMessage "refund" reason
                }
            )
        Right { status, body }
          | status >= 200 && status < 300 -> decodeRefundResponse status body
          | otherwise -> Left (classifyRefundStatus status body)

-- | Verifies BOG's `Callback-Signature` (`SHA256withRSA`, Base64) directly over the exact raw wire
-- | bytes BEFORE decoding UTF-8 and JSON. Prefer this in HTTP webhook handlers.
verifyCallbackBytes
  :: { publicKeyPem :: String
     , signature :: Maybe String
     , rawBody :: Uint8Array
     }
  -> Aff (Either CallbackError CallbackPayload)
verifyCallbackBytes { publicKeyPem, signature, rawBody } = case signature of
  Nothing -> pure (Left MissingSignature)
  Just signatureBase64 -> do
    verified <- Server.verifyRsaSha256Bytes { publicKeyPem, signatureBase64, rawBody }
    pure case verified of
      Left err -> Left err
      Right _ -> case decodeCallbackPayload (Server.decodeUtf8Bytes rawBody) of
        Left err -> Left (InvalidPayload err)
        Right payload -> Right payload

-- | Convenience wrapper for `verifyCallbackBytes` when the raw body is already a UTF-8 `String`.
verifyCallback
  :: { publicKeyPem :: String
     , signature :: Maybe String
     , rawBody :: String
     }
  -> Aff (Either CallbackError CallbackPayload)
verifyCallback { publicKeyPem, signature, rawBody } = case signature of
  Nothing -> pure (Left MissingSignature)
  Just signatureBase64 -> do
    verified <- Server.verifyRsaSha256 { publicKeyPem, signatureBase64, rawBody }
    pure case verified of
      Left err -> Left err
      Right _ -> case decodeCallbackPayload rawBody of
        Left err -> Left (InvalidPayload err)
        Right payload -> Right payload

-- | Executes an authenticated BOG API call, refreshing the cached OAuth2 token and retrying ONCE
-- | if BOG responds with HTTP `401`.
withBearer
  :: BankClient
  -> (String -> Aff HttpOutcome)
  -> Aff (Either TransientReason { status :: Int, body :: String })
withBearer client send = do
  token1Result <- acquireToken client Nothing
  case token1Result of
    Left err -> pure (Left err)
    Right token1 -> do
      firstAttempt <- send token1
      case firstAttempt of
        HttpTimeout -> pure (Left Timeout)
        HttpNetworkError _ -> pure (Left NetworkError)
        HttpResponse res
          | res.status == 401 -> do
              token2Result <- acquireToken client (Just token1)
              case token2Result of
                Left err -> pure (Left err)
                Right token2 -> do
                  secondAttempt <- send token2
                  pure case secondAttempt of
                    HttpTimeout -> Left Timeout
                    HttpNetworkError _ -> Left NetworkError
                    HttpResponse res2 -> Right res2
          | otherwise -> pure (Right res)

acquireToken :: BankClient -> Maybe String -> Aff (Either TransientReason String)
acquireToken client@(BankClient { config, tokenCache, refreshLock, nowMs }) invalidatedToken = do
  fastToken <- case invalidatedToken of
    Just _ -> pure Nothing
    Nothing -> liftEffect (readFreshToken client)
  case fastToken of
    Just token -> pure (Right token)
    Nothing ->
      bracket (AVar.take refreshLock) (\_ -> AVar.put unit refreshLock) \_ -> do
        -- Double-check cache under lock in case another fiber just refreshed it.
        rechecked <- liftEffect do
          cached <- Ref.read tokenCache
          currentMs <- nowMs
          pure case cached of
            Just entry
              | isFresh config currentMs entry && invalidatedToken /= Just entry.accessToken ->
                  Just entry.accessToken
            _ -> Nothing
        case rechecked of
          Just token -> pure (Right token)
          Nothing -> do
            liftEffect (Ref.write Nothing tokenCache)
            requestedAtMs <- liftEffect nowMs
            tokenOutcome <- Server.requestToken
              { authUrl: config.authUrl
              , clientId: config.clientId
              , clientSecret: config.clientSecret
              , timeoutMs: config.timeoutMs
              }
            case tokenOutcome of
              HttpTimeout -> pure (Left Timeout)
              HttpNetworkError _ -> pure (Left NetworkError)
              HttpResponse { status, body }
                | status >= 200 && status < 300 ->
                    case decodeTokenResponse body of
                      Left err -> pure (Left (AuthError err))
                      Right { accessToken, expiresInSeconds } -> do
                        let
                          entry =
                            { accessToken
                            , expiresAtMs: requestedAtMs + toNumber expiresInSeconds * 1000.0
                            }
                        liftEffect (Ref.write (Just entry) tokenCache)
                        pure (Right accessToken)
                | otherwise ->
                    pure (Left (AuthError ("OAuth token endpoint returned HTTP " <> show status <> ": " <> body)))

readFreshToken :: BankClient -> Effect (Maybe String)
readFreshToken (BankClient { config, tokenCache, nowMs }) = do
  cached <- Ref.read tokenCache
  currentMs <- nowMs
  pure case cached of
    Just entry | isFresh config currentMs entry -> Just entry.accessToken
    _ -> Nothing

isFresh :: Config -> Number -> CachedToken -> Boolean
isFresh config currentMs entry =
  currentMs + toNumber (max 0 config.tokenExpiryBufferMs) < entry.expiresAtMs

transientMessage :: String -> TransientReason -> String
transientMessage op = case _ of
  HttpStatus status _ -> "BOG " <> op <> " transient/in-flight HTTP " <> show status
  NetworkError -> "BOG " <> op <> " network error"
  Timeout -> "BOG " <> op <> " request timed out"
  InvalidResponse err -> "BOG " <> op <> " invalid response: " <> err
  AuthError err -> "BOG " <> op <> " authentication failed: " <> err
