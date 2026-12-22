-- | Domain types, Resend-compatible JSON codecs, and retryable vs permanent error classification.
module Mail.Types
  ( Config
  , MailError(..)
  , RetryReason(..)
  , SendRequest
  , SendResult
  , classifySendStatus
  , decodeSendResult
  , defaultApiBaseUrl
  , defaultConfig
  , encodeSendRequest
  , isRetryable
  , isRetryableStatus
  , parseRetryAfterSeconds
  , validateSendRequest
  ) where

import Prelude

import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith, trim)
import Data.String as String
import Foreign (renderForeignError)
import Yoga.JSON (class ReadForeign, readJSON, writeJSON)

defaultApiBaseUrl :: String
defaultApiBaseUrl = "https://api.resend.com"

type Config =
  { apiKey :: String
  , from :: String
  , replyTo :: Maybe String
  , apiBaseUrl :: String
  , timeoutMs :: Int
  }

defaultConfig :: { apiKey :: String, from :: String } -> Config
defaultConfig { apiKey, from } =
  { apiKey
  , from
  , replyTo: Nothing
  , apiBaseUrl: defaultApiBaseUrl
  , timeoutMs: 10000
  }

type SendRequest =
  { to :: String
  , subject :: String
  , html :: String
  , text :: String
  , replyTo :: Maybe String
  , idempotencyKey :: Maybe String
  }

type SendResult =
  { id :: String
  }

data RetryReason
  = HttpStatus Int String
  | Timeout
  | NetworkError String
  | InvalidResponse String

derive instance Eq RetryReason

instance Show RetryReason where
  show = case _ of
    HttpStatus status body -> "(HttpStatus " <> show status <> " " <> show body <> ")"
    Timeout -> "Timeout"
    NetworkError msg -> "(NetworkError " <> show msg <> ")"
    InvalidResponse msg -> "(InvalidResponse " <> show msg <> ")"

-- | Outbox callers retry `RetryableFailure` and stop immediately on `PermanentRejection`.
data MailError
  = RetryableFailure
      { reason :: RetryReason
      , retryAfterSeconds :: Maybe Int
      , message :: String
      }
  | PermanentRejection
      { status :: Maybe Int
      , errorName :: Maybe String
      , message :: String
      , body :: String
      }

derive instance Eq MailError

instance Show MailError where
  show = case _ of
    RetryableFailure r -> "(RetryableFailure " <> show r <> ")"
    PermanentRejection r -> "(PermanentRejection " <> show r <> ")"

isRetryable :: MailError -> Boolean
isRetryable = case _ of
  RetryableFailure _ -> true
  PermanentRejection _ -> false

-- | HTTP statuses that should be retried by the email outbox: `408`, `409` (concurrent
-- | idempotent request in flight), `429`, and `5xx`.
isRetryableStatus :: Int -> Boolean
isRetryableStatus status =
  status == 408
    || status == 409
    || status == 429
    || (status >= 500 && status <= 599)

type RawErrorResponse =
  { name :: Maybe String
  , message :: Maybe String
  }

decodeErrorDetails :: String -> Maybe RawErrorResponse
decodeErrorDetails body = case readJSON body of
  Right (raw :: RawErrorResponse) -> Just raw
  Left _ -> Nothing

classifySendStatus :: Int -> Maybe String -> String -> MailError
classifySendStatus status retryAfterHeader body =
  let
    parsedErr = decodeErrorDetails body
    errorName = parsedErr >>= _.name
    detailMsg = parsedErr >>= _.message
    retryAfterSeconds = retryAfterHeader >>= parseRetryAfterSeconds
    isPermanentIdempotency409 =
      status == 409
        && (errorName == Just "invalid_idempotency_key" || errorName == Just "invalid_idempotent_request")
  in
    if not isPermanentIdempotency409 && isRetryableStatus status then
      RetryableFailure
        { reason: HttpStatus status body
        , retryAfterSeconds
        , message: fromMaybe ("Mail provider retryable HTTP " <> show status) detailMsg
        }
    else if status >= 400 && status <= 499 then
      PermanentRejection
        { status: Just status
        , errorName
        , message: fromMaybe ("Mail provider rejected request with HTTP " <> show status) detailMsg
        , body
        }
    else
      RetryableFailure
        { reason: HttpStatus status body
        , retryAfterSeconds
        , message: fromMaybe ("Mail provider returned unexpected HTTP " <> show status) detailMsg
        }

validateSendRequest :: Config -> SendRequest -> Either MailError Unit
validateSendRequest config req = case unit of
  _
    | isBlank config.apiKey ->
        permanent "apiKey must not be empty"
    | isBlank config.from ->
        permanent "from address must not be empty"
    | isBlank req.to ->
        permanent "recipient address must not be empty"
    | isBlank req.subject ->
        permanent "email subject must not be empty"
    | isBlank req.html && isBlank req.text ->
        permanent "email must include non-empty html or text content"
    | maybe false isBlank req.idempotencyKey ->
        permanent "idempotencyKey must not be empty when provided"
    | otherwise -> Right unit
  where
  isBlank s = String.length (trim s) == 0
  permanent msg =
    Left
      ( PermanentRejection
          { status: Nothing
          , errorName: Just "validation_error"
          , message: msg
          , body: ""
          }
      )

encodeSendRequest :: { from :: String, replyTo :: Maybe String } -> SendRequest -> String
encodeSendRequest defaults req =
  let
    effectiveReplyTo = case req.replyTo of
      Just r -> Just r
      Nothing -> defaults.replyTo
    baseFields =
      [ field "from" (writeJSON defaults.from)
      , field "to" ("[" <> writeJSON req.to <> "]")
      , field "subject" (writeJSON req.subject)
      , field "html" (writeJSON req.html)
      , field "text" (writeJSON req.text)
      ]
    replyFields = maybe [] (\r -> [ field "reply_to" (writeJSON r) ]) effectiveReplyTo
  in
    "{" <> joinWith "," (baseFields <> replyFields) <> "}"
  where
  field k v = writeJSON k <> ":" <> v

type RawSendResponse =
  { id :: String
  }

decodeSendResult :: String -> Either String SendResult
decodeSendResult body = do
  raw :: RawSendResponse <- decodeJson "mail send response" body
  if String.length (trim raw.id) == 0 then
    Left "mail send response contained empty id"
  else
    Right { id: raw.id }

decodeJson :: forall a. ReadForeign a => String -> String -> Either String a
decodeJson label raw =
  lmap (\errs -> label <> " decode error: " <> show (map renderForeignError errs)) (readJSON raw)

-- | Parses a non-negative integer `Retry-After` header value in seconds.
parseRetryAfterSeconds :: String -> Maybe Int
parseRetryAfterSeconds raw = case Int.fromString (trim raw) of
  Just n | n >= 0 -> Just n
  _ -> Nothing
