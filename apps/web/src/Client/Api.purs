-- | Browser HTTP client for Morevi storefront, order, and OTP auth JSON API routes,
-- | plus safe URL helpers for external BOG redirects and YouTube track preview embeds.
module Client.Api
  ( AdminOrderDto
  , AuthMeDto
  , CheckoutOutcomeDto(..)
  , LegacyOrderDto
  , OrderDto
  , OrderLineDto
  , authLogout
  , authMe
  , authRequestCode
  , authVerifyCode
  , extractYouTubeVideoId
  , fetchOrderByToken
  , getJson
  , navigateExternal
  , patchJson
  , postJson
  , submitCheckout
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Aff (Aff, message, try)
import Fetch (fetch)
import Morevi.Discogs (isHttpUrl, trimAscii)
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Yoga.JSON (class ReadForeign, class WriteForeign)
import Yoga.JSON as JSON

type ApiErrorBody =
  { error :: Maybe String
  , message :: Maybe String
  }

type OrderLineDto =
  { productId :: String
  , unitPriceTetri :: Int
  , quantity :: Int
  }

type OrderDto =
  { id :: String
  , orderNumber :: String
  , customerEmail :: String
  , language :: String
  , fulfilment :: String
  , totalTetri :: Int
  , totalGel :: String
  , state :: String
  , refundReason :: Maybe String
  , paymentUrl :: Maybe String
  , lines :: Array OrderLineDto
  , createdAt :: Number
  }

type AdminOrderDto =
  { id :: String
  , orderNumber :: String
  , accessToken :: String
  , customerEmail :: String
  , language :: String
  , fulfilment :: String
  , totalTetri :: Int
  , totalGel :: String
  , state :: String
  , refundReason :: Maybe String
  , paymentUrl :: Maybe String
  , lines :: Array OrderLineDto
  , createdAt :: Number
  }

type LegacyOrderDto =
  { id :: String
  , orderNumber :: String
  , status :: String
  , totalTetri :: Int
  , currency :: String
  , itemsJson :: String
  , createdAt :: Number
  }

type AuthMeDto =
  { authenticated :: Boolean
  , email :: Maybe String
  , isAdmin :: Boolean
  , orders :: Array AdminOrderDto
  , legacyOrders :: Array LegacyOrderDto
  }

data CheckoutOutcomeDto
  = CheckoutRedirect
      { orderId :: String
      , orderNumber :: String
      , accessToken :: String
      , paymentUrl :: String
      , resumed :: Boolean
      }
  | CheckoutAlreadySettled
      { orderId :: String
      , orderNumber :: String
      , accessToken :: String
      , state :: String
      }

type RawCheckoutResponse =
  { result :: String
  , orderId :: String
  , orderNumber :: String
  , accessToken :: String
  , paymentUrl :: Maybe String
  , resumed :: Maybe Boolean
  , state :: Maybe String
  }

submitCheckout
  :: { customerEmail :: String
     , language :: String
     , lines :: Array { productId :: String, unitPriceTetri :: Int, quantity :: Int }
     }
  -> Aff (Either { code :: String, message :: String } CheckoutOutcomeDto)
submitCheckout payload = do
  res <- postJson "/api/checkout" payload
  pure $ res <#> \(r :: RawCheckoutResponse) ->
    if r.result == "already_settled" then
      CheckoutAlreadySettled
        { orderId: r.orderId
        , orderNumber: r.orderNumber
        , accessToken: r.accessToken
        , state: fromMaybe "paid" r.state
        }
    else
      CheckoutRedirect
        { orderId: r.orderId
        , orderNumber: r.orderNumber
        , accessToken: r.accessToken
        , paymentUrl: fromMaybe "" r.paymentUrl
        , resumed: fromMaybe false r.resumed
        }

fetchOrderByToken :: { token :: String, reconcile :: Boolean } -> Aff (Either { code :: String, message :: String } OrderDto)
fetchOrderByToken { token, reconcile } = do
  let url = "/api/orders/" <> token <> if reconcile then "?reconcile=1" else ""
  res :: Either _ { order :: OrderDto } <- getJson url
  pure (map _.order res)

authRequestCode :: { email :: String, language :: String } -> Aff (Either { code :: String, message :: String } Unit)
authRequestCode payload = do
  res :: Either _ { ok :: Boolean } <- postJson "/api/auth/code" payload
  pure (void res)

authVerifyCode :: { email :: String, code :: String } -> Aff (Either { code :: String, message :: String } { email :: String, isAdmin :: Boolean })
authVerifyCode payload =
  postJson "/api/auth/verify" payload

authLogout :: Aff (Either { code :: String, message :: String } Unit)
authLogout = do
  res :: Either _ { ok :: Boolean } <- postJson "/api/auth/logout" {}
  pure (void res)

authMe :: Aff (Either { code :: String, message :: String } AuthMeDto)
authMe = getJson "/api/auth/me"

navigateExternal :: String -> Effect Unit
navigateExternal url =
  when (isHttpUrl url) do
    win <- window
    loc <- Window.location win
    Location.assign url loc

-- | Extracts an 11-character YouTube video ID from standard watch, embed, or youtu.be URLs.
extractYouTubeVideoId :: String -> Maybe String
extractYouTubeVideoId raw =
  let
    u = trimAscii raw
  in
    if not (isHttpUrl u) then Nothing
    else
      let
        fromV = case split (Pattern "v=") u of
          [ _, after ] -> takeId after
          _ -> Nothing
        fromShort = case split (Pattern "youtu.be/") u of
          [ _, after ] -> takeId after
          _ -> Nothing
        fromEmbed = case split (Pattern "/embed/") u of
          [ _, after ] -> takeId after
          _ -> Nothing
      in
        case fromV of
          Just id -> Just id
          Nothing -> case fromShort of
            Just id -> Just id
            Nothing -> fromEmbed
  where
  takeId s =
    let
      clean = Array.head (split (Pattern "&") s) >>= (Array.head <<< split (Pattern "?")) >>= (Array.head <<< split (Pattern "#"))
    in
      case clean of
        Just id | CodeUnits.length id == 11 && isSafeId id -> Just id
        _ -> Nothing

  isSafeId s = Array.all isIdChar (CodeUnits.toCharArray s)
  isIdChar c =
    (c >= 'a' && c <= 'z')
      || (c >= 'A' && c <= 'Z')
      || (c >= '0' && c <= '9')
      || c == '-'
      || c == '_'

getJson :: forall a. ReadForeign a => String -> Aff (Either { code :: String, message :: String } a)
getJson url = requestJson GET url Nothing

postJson :: forall body a. WriteForeign body => ReadForeign a => String -> body -> Aff (Either { code :: String, message :: String } a)
postJson url body = requestJson POST url (Just (JSON.writeJSON body))

patchJson :: forall body a. WriteForeign body => ReadForeign a => String -> body -> Aff (Either { code :: String, message :: String } a)
patchJson url body = requestJson PATCH url (Just (JSON.writeJSON body))

requestJson
  :: forall a
   . ReadForeign a
  => Method
  -> String
  -> Maybe String
  -> Aff (Either { code :: String, message :: String } a)
requestJson method url mBody = do
  attempted <- try do
    res <- case mBody of
      Nothing ->
        fetch url
          { method
          , headers: { "Accept": "application/json" }
          }
      Just body ->
        fetch url
          { method
          , headers:
              { "Accept": "application/json"
              , "Content-Type": "application/json"
              }
          , body
          }
    text <- res.text
    pure { status: res.status, text }
  pure case attempted of
    Left err ->
      Left { code: "network_error", message: message err }
    Right { status, text }
      | status >= 200 && status < 300 ->
          case JSON.readJSON text of
            Right decoded -> Right decoded
            Left _ -> Left { code: "decode_error", message: "Unexpected JSON response" }
      | otherwise ->
          case JSON.readJSON text of
            Right (errBody :: ApiErrorBody) ->
              Left
                { code: fromMaybe ("http_" <> show status) errBody.error
                , message: fromMaybe (fromMaybe ("HTTP " <> show status) errBody.error) errBody.message
                }
            Left _ ->
              Left { code: "http_" <> show status, message: if String.trim text == "" then "HTTP " <> show status else text }
