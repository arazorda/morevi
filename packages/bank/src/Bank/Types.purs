-- | Domain types, JSON codecs, HTTP error classification, and Base64/PEM validation for BOG Payments.
module Bank.Types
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
  ) where

import Prelude

import Bank.Money (Tetri(..), formatLari, parseLari)
import Control.Alt ((<|>))
import Control.Monad.Except (throwError)
import Data.Array (all, any, length, null)
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Enum (fromEnum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (isFinite)
import Data.String (Pattern(..), joinWith, split, trim)
import Data.String as String
import Data.String.CodeUnits (drop, indexOf, take, toCharArray)
import Data.String.CodeUnits as CodeUnits
import Foreign (ForeignError(..), readNumber, readString, renderForeignError)
import Yoga.JSON (class ReadForeign, readJSON, writeJSON)

defaultAuthUrl :: String
defaultAuthUrl = "https://oauth2.bog.ge/auth/realms/bog/protocol/openid-connect/token"

defaultApiBaseUrl :: String
defaultApiBaseUrl = "https://api.bog.ge"

type Config =
  { clientId :: String
  , clientSecret :: String
  , authUrl :: String
  , apiBaseUrl :: String
  , timeoutMs :: Int
  , tokenExpiryBufferMs :: Int
  }

defaultConfig :: { clientId :: String, clientSecret :: String } -> Config
defaultConfig { clientId, clientSecret } =
  { clientId
  , clientSecret
  , authUrl: defaultAuthUrl
  , apiBaseUrl: defaultApiBaseUrl
  , timeoutMs: 10000
  , tokenExpiryBufferMs: 30000
  }

data Language = Ka | En

derive instance Eq Language

instance Show Language where
  show = case _ of
    Ka -> "Ka"
    En -> "En"

languageHeader :: Language -> String
languageHeader = case _ of
  Ka -> "ka"
  En -> "en"

data OrderStatus
  = Created
  | Processing
  | Completed
  | Rejected
  | RefundRequested
  | Refunded
  | RefundedPartially
  | OrderRefundRefused
  | UnknownStatus String

derive instance Eq OrderStatus

instance Show OrderStatus where
  show = case _ of
    Created -> "Created"
    Processing -> "Processing"
    Completed -> "Completed"
    Rejected -> "Rejected"
    RefundRequested -> "RefundRequested"
    Refunded -> "Refunded"
    RefundedPartially -> "RefundedPartially"
    OrderRefundRefused -> "OrderRefundRefused"
    UnknownStatus s -> "(UnknownStatus " <> show s <> ")"

parseOrderStatus :: String -> OrderStatus
parseOrderStatus = case _ of
  "created" -> Created
  "processing" -> Processing
  "completed" -> Completed
  "rejected" -> Rejected
  "refund_requested" -> RefundRequested
  "refunded" -> Refunded
  "refunded_partially" -> RefundedPartially
  "refund_refused" -> OrderRefundRefused
  other -> UnknownStatus other

type RedirectUrls =
  { success :: String
  , fail :: String
  }

type BasketItem =
  { productId :: String
  , quantity :: Int
  , unitPrice :: Tetri
  , description :: Maybe String
  }

type CreateOrderRequest =
  { idempotencyKey :: String
  , language :: Language
  , externalOrderId :: String
  , ttlMinutes :: Int
  , callbackUrl :: String
  , redirectUrls :: RedirectUrls
  , totalAmount :: Tetri
  , basket :: Array BasketItem
  }

type CreatedOrder =
  { orderId :: String
  , redirectUrl :: String
  , detailsUrl :: Maybe String
  }

data TransientReason
  = HttpStatus Int String
  | NetworkError
  | Timeout
  | InvalidResponse String
  | AuthError String

derive instance Eq TransientReason

instance Show TransientReason where
  show = case _ of
    HttpStatus code body -> "(HttpStatus " <> show code <> " " <> show body <> ")"
    NetworkError -> "NetworkError"
    Timeout -> "Timeout"
    InvalidResponse detail -> "(InvalidResponse " <> show detail <> ")"
    AuthError detail -> "(AuthError " <> show detail <> ")"

-- | Callers may release stock immediately ONLY on `DefinitiveRefusal`, never on
-- | `TransientOrInFlight`.
data CreateOrderFailure
  = DefinitiveRefusal
      { status :: Maybe Int
      , message :: String
      , body :: String
      }
  | TransientOrInFlight
      { reason :: TransientReason
      , message :: String
      }

derive instance Eq CreateOrderFailure

instance Show CreateOrderFailure where
  show = case _ of
    DefinitiveRefusal r -> "(DefinitiveRefusal " <> show r <> ")"
    TransientOrInFlight r -> "(TransientOrInFlight " <> show r <> ")"

type Receipt =
  { orderId :: String
  , externalOrderId :: Maybe String
  , status :: OrderStatus
  , requestAmount :: Tetri
  , transferAmount :: Maybe Tetri
  , refundAmount :: Maybe Tetri
  , currency :: String
  }

data ReceiptError
  = ReceiptNotFound
      { status :: Int
      , body :: String
      }
  | ReceiptTransient
      { reason :: TransientReason
      , message :: String
      }
  | ReceiptDecodeError String

derive instance Eq ReceiptError

instance Show ReceiptError where
  show = case _ of
    ReceiptNotFound r -> "(ReceiptNotFound " <> show r <> ")"
    ReceiptTransient r -> "(ReceiptTransient " <> show r <> ")"
    ReceiptDecodeError msg -> "(ReceiptDecodeError " <> show msg <> ")"

type RefundRequest =
  { orderId :: String
  , idempotencyKey :: String
  }

type RefundAccepted =
  { actionId :: String
  , message :: Maybe String
  }

data RefundError
  = RefundRefused
      { status :: Maybe Int
      , key :: Maybe String
      , message :: String
      , body :: String
      }
  | RefundTransient
      { reason :: TransientReason
      , message :: String
      }

derive instance Eq RefundError

instance Show RefundError where
  show = case _ of
    RefundRefused r -> "(RefundRefused " <> show r <> ")"
    RefundTransient r -> "(RefundTransient " <> show r <> ")"

type CallbackPayload =
  { event :: String
  , zonedRequestTime :: Maybe String
  , orderId :: String
  , externalOrderId :: Maybe String
  , status :: OrderStatus
  , requestAmount :: Maybe Tetri
  , transferAmount :: Maybe Tetri
  , refundAmount :: Maybe Tetri
  , currency :: Maybe String
  }

data CallbackError
  = MissingSignature
  | MalformedSignature String
  | InvalidPublicKey String
  | InvalidSignature
  | InvalidPayload String

derive instance Eq CallbackError

instance Show CallbackError where
  show = case _ of
    MissingSignature -> "MissingSignature"
    MalformedSignature msg -> "(MalformedSignature " <> show msg <> ")"
    InvalidPublicKey msg -> "(InvalidPublicKey " <> show msg <> ")"
    InvalidSignature -> "InvalidSignature"
    InvalidPayload msg -> "(InvalidPayload " <> show msg <> ")"

type TokenResponse =
  { accessToken :: String
  , expiresInSeconds :: Int
  }

-- | HTTP statuses that must always be treated as transient/in-flight (never a definitive refusal):
-- | `401`, `403`, `408`, `409`, `429`, and all `5xx`.
isTransientStatus :: Int -> Boolean
isTransientStatus status =
  status == 401
    || status == 403
    || status == 408
    || status == 409
    || status == 429
    || (status >= 500 && status <= 599)

classifyCreateOrderStatus :: Int -> String -> CreateOrderFailure
classifyCreateOrderStatus status body
  | isTransientStatus status =
      TransientOrInFlight
        { reason: HttpStatus status body
        , message: "BOG createOrder transient/in-flight HTTP " <> show status
        }
  | status >= 400 && status <= 499 =
      DefinitiveRefusal
        { status: Just status
        , message: "BOG createOrder refused with HTTP " <> show status
        , body
        }
  | otherwise =
      TransientOrInFlight
        { reason: HttpStatus status body
        , message: "BOG createOrder unexpected HTTP " <> show status
        }

classifyRefundStatus :: Int -> String -> RefundError
classifyRefundStatus status body
  | isTransientStatus status =
      RefundTransient
        { reason: HttpStatus status body
        , message: "BOG refund transient/in-flight HTTP " <> show status
        }
  | status >= 400 && status <= 499 =
      RefundRefused
        { status: Just status
        , key: Nothing
        , message: "BOG refund refused with HTTP " <> show status
        , body
        }
  | otherwise =
      RefundTransient
        { reason: HttpStatus status body
        , message: "BOG refund unexpected HTTP " <> show status
        }

validateCreateOrderRequest :: CreateOrderRequest -> Either CreateOrderFailure Unit
validateCreateOrderRequest req = case unit of
  _
    | String.length req.idempotencyKey == 0 ->
        refusal "idempotencyKey must not be empty"
    | String.length req.externalOrderId == 0 ->
        refusal "externalOrderId must not be empty"
    | String.length req.externalOrderId > 25 ->
        refusal "externalOrderId must be at most 25 characters"
    | req.ttlMinutes < 2 || req.ttlMinutes > 1440 ->
        refusal "ttlMinutes must be between 2 and 1440"
    | req.totalAmount <= Tetri 0 ->
        refusal "totalAmount must be positive"
    | String.length req.callbackUrl == 0 ->
        refusal "callbackUrl must not be empty"
    | String.length req.redirectUrls.success == 0 || String.length req.redirectUrls.fail == 0 ->
        refusal "redirectUrls must not be empty"
    | null req.basket ->
        refusal "basket must not be empty"
    | any invalidItem req.basket ->
        refusal "basket items must have non-empty productId, positive quantity, and non-negative unitPrice"
    | otherwise -> Right unit
  where
  refusal msg = Left (DefinitiveRefusal { status: Nothing, message: msg, body: "" })
  invalidItem item =
    String.length item.productId == 0
      || item.quantity <= 0
      || item.unitPrice < Tetri 0

-- | Encodes a `CreateOrderRequest` to JSON with exact GEL decimal numbers formatted directly
-- | from integer tetri (no floating-point conversion).
encodeCreateOrderRequest :: CreateOrderRequest -> String
encodeCreateOrderRequest req =
  "{"
    <> joinWith ","
      [ field "callback_url" (writeJSON req.callbackUrl)
      , field "external_order_id" (writeJSON req.externalOrderId)
      , field "ttl" (show req.ttlMinutes)
      , field "purchase_units"
          ( "{"
              <> joinWith ","
                [ field "currency" (writeJSON "GEL")
                , field "total_amount" (formatLari req.totalAmount)
                , field "basket" ("[" <> joinWith "," (map encodeItem req.basket) <> "]")
                ]
              <> "}"
          )
      , field "redirect_urls"
          ( "{"
              <> joinWith ","
                [ field "success" (writeJSON req.redirectUrls.success)
                , field "fail" (writeJSON req.redirectUrls.fail)
                ]
              <> "}"
          )
      ]
    <> "}"
  where
  field k v = writeJSON k <> ":" <> v
  encodeItem item =
    let
      base =
        [ field "product_id" (writeJSON item.productId)
        , field "quantity" (show item.quantity)
        , field "unit_price" (formatLari item.unitPrice)
        ]
      desc = maybe [] (\d -> [ field "description" (writeJSON d) ]) item.description
    in
      "{" <> joinWith "," (base <> desc) <> "}"

-- | Helper wrapper that decodes JSON monetary values from strings (preferred, exact) or numbers.
newtype AmountField = AmountField Tetri

instance ReadForeign AmountField where
  readImpl f = do
    raw <- readString f <|> (readNumber f >>= finiteNumberString)
    case parseLari raw of
      Right tetri -> pure (AmountField tetri)
      Left msg -> throwError (pure (ForeignError msg))
    where
    finiteNumberString n
      | isFinite n = pure (show n)
      | otherwise = throwError (pure (ForeignError "non-finite amount"))

type RawTokenResponse =
  { access_token :: String
  , expires_in :: Int
  }

decodeTokenResponse :: String -> Either String TokenResponse
decodeTokenResponse body = do
  raw :: RawTokenResponse <- decodeJson "OAuth token response" body
  if String.length raw.access_token == 0 then
    Left "OAuth token response contained empty access_token"
  else if raw.expires_in <= 0 then
    Left "OAuth token response contained non-positive expires_in"
  else
    Right { accessToken: raw.access_token, expiresInSeconds: raw.expires_in }

type RawLink = { href :: String }

type RawCreateOrderResponse =
  { id :: String
  , _links ::
      { redirect :: RawLink
      , details :: Maybe RawLink
      }
  }

decodeCreatedOrder :: String -> Either String CreatedOrder
decodeCreatedOrder body = do
  raw :: RawCreateOrderResponse <- decodeJson "createOrder response" body
  if String.length raw.id == 0 then
    Left "createOrder response contained empty id"
  else if String.length raw._links.redirect.href == 0 then
    Left "createOrder response contained empty redirect link"
  else
    Right
      { orderId: raw.id
      , redirectUrl: raw._links.redirect.href
      , detailsUrl: map _.href raw._links.details
      }

type RawOrderStatus =
  { key :: String
  }

type RawReceiptPurchaseUnits =
  { request_amount :: AmountField
  , transfer_amount :: Maybe AmountField
  , refund_amount :: Maybe AmountField
  , currency_code :: Maybe String
  , currency :: Maybe String
  }

type RawReceiptResponse =
  { order_id :: Maybe String
  , id :: Maybe String
  , external_order_id :: Maybe String
  , order_status :: RawOrderStatus
  , purchase_units :: RawReceiptPurchaseUnits
  }

decodeReceipt :: String -> Either String Receipt
decodeReceipt body = do
  raw :: RawReceiptResponse <- decodeJson "receipt response" body
  orderId <- case raw.order_id <|> raw.id of
    Just oid | String.length oid > 0 -> Right oid
    _ -> Left "receipt response missing order_id"
  currency <- case raw.purchase_units.currency_code <|> raw.purchase_units.currency of
    Just c | String.length c > 0 -> Right c
    _ -> Left "receipt response missing purchase_units.currency_code"
  let AmountField requestAmount = raw.purchase_units.request_amount
  Right
    { orderId
    , externalOrderId: raw.external_order_id
    , status: parseOrderStatus raw.order_status.key
    , requestAmount
    , transferAmount: map (\(AmountField t) -> t) raw.purchase_units.transfer_amount
    , refundAmount: map (\(AmountField t) -> t) raw.purchase_units.refund_amount
    , currency
    }

type RawRefundResponse =
  { key :: String
  , message :: Maybe String
  , action_id :: Maybe String
  }

decodeRefundResponse :: Int -> String -> Either RefundError RefundAccepted
decodeRefundResponse status body = case decodeJson "refund response" body of
  Left err ->
    Left
      ( RefundTransient
          { reason: InvalidResponse err
          , message: "BOG refund response could not be decoded"
          }
      )
  Right (raw :: RawRefundResponse) ->
    if raw.key == "request_received" then
      case raw.action_id of
        Just actionId | String.length actionId > 0 ->
          Right { actionId, message: raw.message }
        _ ->
          Left
            ( RefundTransient
                { reason: InvalidResponse "refund response missing action_id"
                , message: "BOG refund response missing action_id"
                }
            )
    else
      Left
        ( RefundRefused
            { status: Just status
            , key: Just raw.key
            , message: fromMaybe ("BOG refund returned key " <> show raw.key) raw.message
            , body
            }
        )

type RawCallbackPurchaseUnits =
  { request_amount :: Maybe AmountField
  , transfer_amount :: Maybe AmountField
  , refund_amount :: Maybe AmountField
  , currency_code :: Maybe String
  , currency :: Maybe String
  }

type RawCallbackBody =
  { order_id :: Maybe String
  , id :: Maybe String
  , external_order_id :: Maybe String
  , order_status :: RawOrderStatus
  , purchase_units :: Maybe RawCallbackPurchaseUnits
  }

type RawCallbackEnvelope =
  { event :: String
  , zoned_request_time :: Maybe String
  , body :: RawCallbackBody
  }

decodeCallbackPayload :: String -> Either String CallbackPayload
decodeCallbackPayload rawBody = do
  env :: RawCallbackEnvelope <- decodeJson "callback payload" rawBody
  orderId <- case env.body.order_id <|> env.body.id of
    Just oid | String.length oid > 0 -> Right oid
    _ -> Left "callback payload missing body.order_id"
  let pu = env.body.purchase_units
  Right
    { event: env.event
    , zonedRequestTime: env.zoned_request_time
    , orderId
    , externalOrderId: env.body.external_order_id
    , status: parseOrderStatus env.body.order_status.key
    , requestAmount: pu >>= _.request_amount >>> map (\(AmountField t) -> t)
    , transferAmount: pu >>= _.transfer_amount >>> map (\(AmountField t) -> t)
    , refundAmount: pu >>= _.refund_amount >>> map (\(AmountField t) -> t)
    , currency: pu >>= \p -> p.currency_code <|> p.currency
    }

decodeJson :: forall a. ReadForeign a => String -> String -> Either String a
decodeJson label raw =
  lmap (\errs -> label <> " decode error: " <> show (map renderForeignError errs)) (readJSON raw)

-- | Strictly validates a standard Base64 string (rejecting non-Base64 characters, invalid length,
-- | or misplaced padding).
validateBase64 :: String -> Either String String
validateBase64 raw =
  let
    trimmed = trim raw
    chars = toCharArray trimmed
    len = length chars
  in
    if len == 0 then
      Left "base64 value is empty"
    else if len `mod` 4 /= 0 then
      Left "base64 length must be a multiple of 4"
    else
      let
        padCount =
          if drop (len - 2) trimmed == "==" then 2
          else if drop (len - 1) trimmed == "=" then 1
          else 0
        bodyPart = toCharArray (take (len - padCount) trimmed)
      in
        if null bodyPart then
          Left "base64 payload contains only padding"
        else if all isBase64DataChar bodyPart then
          Right trimmed
        else
          Left "base64 contains invalid characters or misplaced padding"
  where
  isBase64DataChar ch =
    let
      code = fromEnum ch
    in
      (code >= 65 && code <= 90) -- A-Z

        || (code >= 97 && code <= 122) -- a-z
        || (code >= 48 && code <= 57) -- 0-9
        || code == 43 -- +
        || code == 47 -- /

-- | Extracts and strictly validates the Base64 DER body from a PEM SubjectPublicKeyInfo block.
extractSpkiBase64 :: String -> Either String String
extractSpkiBase64 pem = do
  let
    beginMarker = "-----BEGIN PUBLIC KEY-----"
    endMarker = "-----END PUBLIC KEY-----"
  startIdx <- case indexOf (Pattern beginMarker) pem of
    Just idx -> Right (idx + CodeUnits.length beginMarker)
    Nothing -> Left "PEM public key missing BEGIN PUBLIC KEY header"
  let afterBegin = drop startIdx pem
  endIdx <- case indexOf (Pattern endMarker) afterBegin of
    Just idx -> Right idx
    Nothing -> Left "PEM public key missing END PUBLIC KEY footer"
  let
    inner = take endIdx afterBegin
    compact =
      joinWith ""
        ( split (Pattern "\t")
            ( joinWith ""
                ( split (Pattern " ")
                    ( joinWith ""
                        ( split (Pattern "\r")
                            (joinWith "" (split (Pattern "\n") inner))
                        )
                    )
                )
            )
        )
  validateBase64 compact
