-- | Server-only HTTP transport and RSA-SHA256 verification boundary.
-- | Keeping server I/O in `*.Server` ensures the Vite plugin never bundles it into browser files.
module Bank.Server
  ( HttpOutcome(..)
  , decodeUtf8Bytes
  , getReceipt
  , postOrder
  , postRefund
  , requestToken
  , verifyRsaSha256
  , verifyRsaSha256Bytes
  ) where

import Prelude

import Bank.Types (CallbackError(..), extractSpkiBase64, validateBase64)
import Control.Parallel (parOneOf)
import Crypto.Subtle.Constants.RSA as RSA
import Crypto.Subtle.Hash as Hash
import Crypto.Subtle.Key.Import as KeyImport
import Crypto.Subtle.Key.Types as KeyTypes
import Crypto.Subtle.Sign as SubtleSign
import Data.ArrayBuffer.ArrayBuffer (slice)
import Data.ArrayBuffer.Typed (buffer, byteLength, byteOffset)
import Data.ArrayBuffer.Types (ArrayBuffer, Uint8Array)
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (trim)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Time.Duration (Milliseconds(..))
import Effect.Aff (Aff, delay, message, try)
import Fetch (fetch)
import JSURI (encodeURIComponent)
import Node.Buffer.Immutable (fromArrayBuffer, fromString, toArrayBuffer, toString)
import Node.Encoding (Encoding(..))

data HttpOutcome
  = HttpResponse { status :: Int, body :: String }
  | HttpTimeout
  | HttpNetworkError String

requestToken
  :: { authUrl :: String
     , clientId :: String
     , clientSecret :: String
     , timeoutMs :: Int
     }
  -> Aff HttpOutcome
requestToken { authUrl, clientId, clientSecret, timeoutMs } =
  let
    basic = toString Base64 (fromString (clientId <> ":" <> clientSecret) UTF8)
  in
    withTimeout timeoutMs do
      res <- fetch authUrl
        { method: POST
        , headers:
            { "Authorization": "Basic " <> basic
            , "Content-Type": "application/x-www-form-urlencoded"
            , "Accept": "application/json"
            }
        , body: "grant_type=client_credentials"
        }
      body <- res.text
      pure { status: res.status, body }

postOrder
  :: { apiBaseUrl :: String
     , bearerToken :: String
     , idempotencyKey :: String
     , acceptLanguage :: String
     , body :: String
     , timeoutMs :: Int
     }
  -> Aff HttpOutcome
postOrder { apiBaseUrl, bearerToken, idempotencyKey, acceptLanguage, body, timeoutMs } =
  withTimeout timeoutMs do
    res <- fetch (stripTrailingSlash apiBaseUrl <> "/payments/v1/ecommerce/orders")
      { method: POST
      , headers:
          { "Authorization": "Bearer " <> bearerToken
          , "Content-Type": "application/json"
          , "Accept": "application/json"
          , "Idempotency-Key": idempotencyKey
          , "Accept-Language": acceptLanguage
          }
      , body
      }
    responseBody <- res.text
    pure { status: res.status, body: responseBody }

getReceipt
  :: { apiBaseUrl :: String
     , bearerToken :: String
     , orderId :: String
     , timeoutMs :: Int
     }
  -> Aff HttpOutcome
getReceipt { apiBaseUrl, bearerToken, orderId, timeoutMs } =
  let
    encodedId = fromMaybe orderId (encodeURIComponent orderId)
  in
    withTimeout timeoutMs do
      res <- fetch (stripTrailingSlash apiBaseUrl <> "/payments/v1/receipt/" <> encodedId)
        { method: GET
        , headers:
            { "Authorization": "Bearer " <> bearerToken
            , "Accept": "application/json"
            }
        }
      responseBody <- res.text
      pure { status: res.status, body: responseBody }

postRefund
  :: { apiBaseUrl :: String
     , bearerToken :: String
     , orderId :: String
     , idempotencyKey :: String
     , timeoutMs :: Int
     }
  -> Aff HttpOutcome
postRefund { apiBaseUrl, bearerToken, orderId, idempotencyKey, timeoutMs } =
  let
    encodedId = fromMaybe orderId (encodeURIComponent orderId)
  in
    withTimeout timeoutMs do
      res <- fetch (stripTrailingSlash apiBaseUrl <> "/payments/v1/payment/refund/" <> encodedId)
        { method: POST
        , headers:
            { "Authorization": "Bearer " <> bearerToken
            , "Content-Type": "application/json"
            , "Accept": "application/json"
            , "Idempotency-Key": idempotencyKey
            }
        , body: "{}"
        }
      responseBody <- res.text
      pure { status: res.status, body: responseBody }

-- | Extracts the exact backing `ArrayBuffer` slice of a `Uint8Array` (respecting offset/length).
toExactArrayBuffer :: Uint8Array -> ArrayBuffer
toExactArrayBuffer bytes =
  let
    off = byteOffset bytes
    len = byteLength bytes
  in
    slice off (off + len) (buffer bytes)

-- | Decodes exact raw wire bytes as UTF-8 text (called only after signature verification succeeds).
decodeUtf8Bytes :: Uint8Array -> String
decodeUtf8Bytes bytes = toString UTF8 (fromArrayBuffer (toExactArrayBuffer bytes))

-- | Verifies a Base64-encoded `SHA256withRSA` (`RSASSA-PKCS1-v1_5` with `SHA-256`) signature over
-- | exact raw wire bytes using an X.509 SPKI PEM public key.
verifyRsaSha256Bytes
  :: { publicKeyPem :: String
     , signatureBase64 :: String
     , rawBody :: Uint8Array
     }
  -> Aff (Either CallbackError Unit)
verifyRsaSha256Bytes { publicKeyPem, signatureBase64, rawBody } =
  verifyRsaSha256Buffer { publicKeyPem, signatureBase64, bodyBuffer: toExactArrayBuffer rawBody }

-- | Verifies a Base64-encoded `SHA256withRSA` (`RSASSA-PKCS1-v1_5` with `SHA-256`) signature over
-- | the UTF-8 encoding of `rawBody` using an X.509 SPKI PEM public key.
verifyRsaSha256
  :: { publicKeyPem :: String
     , signatureBase64 :: String
     , rawBody :: String
     }
  -> Aff (Either CallbackError Unit)
verifyRsaSha256 { publicKeyPem, signatureBase64, rawBody } =
  verifyRsaSha256Buffer
    { publicKeyPem
    , signatureBase64
    , bodyBuffer: toArrayBuffer (fromString rawBody UTF8)
    }

verifyRsaSha256Buffer
  :: { publicKeyPem :: String
     , signatureBase64 :: String
     , bodyBuffer :: ArrayBuffer
     }
  -> Aff (Either CallbackError Unit)
verifyRsaSha256Buffer { publicKeyPem, signatureBase64, bodyBuffer }
  | String.length (trim signatureBase64) == 0 = pure (Left MissingSignature)
  | otherwise = case validateBase64 signatureBase64 of
      Left err -> pure (Left (MalformedSignature err))
      Right cleanSig -> case extractSpkiBase64 publicKeyPem of
        Left err -> pure (Left (InvalidPublicKey err))
        Right cleanKey -> do
          let spkiBuffer = toArrayBuffer (fromString cleanKey Base64)
          imported <- try $
            KeyImport.importKey
              KeyTypes.spki
              spkiBuffer
              (KeyImport.rsa RSA.rsaPKCS1 Hash.sha256)
              false
              [ KeyTypes.verify ]
          case imported of
            Left err -> pure (Left (InvalidPublicKey (message err)))
            Right publicKey -> do
              let sigBuffer = toArrayBuffer (fromString cleanSig Base64)
              verified <- try (SubtleSign.verify SubtleSign.rsaPKCS1 publicKey sigBuffer bodyBuffer)
              pure case verified of
                Right true -> Right unit
                Right false -> Left InvalidSignature
                Left _ -> Left InvalidSignature

withTimeout :: Int -> Aff { status :: Int, body :: String } -> Aff HttpOutcome
withTimeout timeoutMs action =
  parOneOf
    [ Just <$> try action
    , Nothing <$ delay (Milliseconds (toNumber (max 1 timeoutMs)))
    ]
    <#> case _ of
      Nothing -> HttpTimeout
      Just (Left err) -> HttpNetworkError (message err)
      Just (Right res) -> HttpResponse res

stripTrailingSlash :: String -> String
stripTrailingSlash url =
  let
    len = CodeUnits.length url
  in
    if len > 0 && CodeUnits.drop (len - 1) url == "/" then
      stripTrailingSlash (CodeUnits.take (len - 1) url)
    else
      url
