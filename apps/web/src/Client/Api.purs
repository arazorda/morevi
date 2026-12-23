-- | Browser HTTP client for Morevi storefront, order, OTP auth, and admin JSON API routes,
-- | plus safe URL helpers for external BOG redirects and YouTube track preview embeds.
module Client.Api
  ( AdminAlertsDto
  , AdminAlertRowDto
  , AdminOrderDto
  , AdminOutboxRowDto
  , AdminProductDto
  , AuthMeDto
  , CategorySummaryDto
  , CheckoutOutcomeDto(..)
  , DiscogsFolderDto
  , DiscogsRunDto
  , DraftProductDto
  , LegacyOrderDto
  , OrderDto
  , OrderLineDto
  , SoldInShopOutcomeDto(..)
  , adminCancelImportRun
  , adminCancelOrder
  , adminCancelWpRun
  , adminFetchAlerts
  , adminFetchDiscogsFolders
  , adminFetchDiscogsRuns
  , adminFetchDrafts
  , adminFetchOrders
  , adminFetchProducts
  , adminFetchWpRuns
  , adminMarkOrderPickedUp
  , adminMarkOrderReady
  , adminPublishDraft
  , adminSoldInShop
  , adminStartDiscogsImport
  , adminStartWpImport
  , adminUpdateDraft
  , authLogout
  , authMe
  , authRequestCode
  , authVerifyCode
  , extractYouTubeVideoId
  , fetchOrderByToken
  , navigateExternal
  , submitCheckout
  ) where

import Prelude

import Catalogue.Types (CatalogueCategory, CatalogueTrack)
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

type AdminAlertRowDto =
  { orderId :: String
  , orderNumber :: String
  , kind :: String
  , sendState :: String
  , createdAt :: Number
  }

type AdminOutboxRowDto =
  { id :: String
  , orderId :: String
  , orderNumber :: String
  , recipient :: String
  , language :: String
  , kind :: String
  , state :: String
  , attempts :: Int
  , createdAt :: Number
  }

type AdminAlertsDto =
  { alerts :: Array AdminAlertRowDto
  , failedOutbox :: Array AdminOutboxRowDto
  , stuckOrders :: Array OrderDto
  }

type AdminProductDto =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , priceTetri :: Int
  , stock :: Int
  , reservedOnline :: Int
  , coverImageUrl :: String
  , status :: String
  }

type DiscogsFolderDto =
  { id :: Int
  , name :: String
  , count :: Int
  }

type DiscogsRunDto =
  { id :: String
  , source :: String
  , username :: String
  , folderId :: Int
  , state :: String
  , processedCount :: Int
  , createdCount :: Int
  , skippedCount :: Int
  , lastError :: String
  , startedAt :: Number
  , updatedAt :: Number
  }

type CategorySummaryDto =
  { id :: String
  , slug :: String
  , name :: String
  , activeCount :: Int
  , draftCount :: Int
  }

type DraftProductDto =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , year :: Maybe Int
  , country :: String
  , format :: String
  , condition :: String
  , sleeveCondition :: String
  , priceTetri :: Int
  , stock :: Int
  , descriptionKa :: String
  , descriptionEn :: String
  , coverImageUrl :: String
  , imageUrls :: Array String
  , tracks :: Array CatalogueTrack
  , videos :: Array { uri :: String, title :: String }
  , categories :: Array CatalogueCategory
  , discogsNotes :: String
  , discogsReleaseId :: Maybe Int
  , discogsInstanceId :: Maybe Int
  , discogsFolderId :: Maybe Int
  , existingSameReleaseCount :: Int
  , status :: String
  , createdAt :: Number
  , updatedAt :: Number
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

data SoldInShopOutcomeDto
  = SoldInShopOk { remainingStock :: Int, activeOnlineReservations :: Int }
  | SoldInShopWarn { availableStock :: Int, reservedOnline :: Int }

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

adminFetchOrders :: Maybe String -> Aff (Either { code :: String, message :: String } (Array AdminOrderDto))
adminFetchOrders mState = do
  let
    url = case mState of
      Just st | trimAscii st /= "" -> "/api/admin/orders?limit=100&state=" <> trimAscii st
      _ -> "/api/admin/orders?limit=100"
  res :: Either _ { orders :: Array AdminOrderDto } <- getJson url
  pure (map _.orders res)

adminMarkOrderReady :: String -> Aff (Either { code :: String, message :: String } OrderDto)
adminMarkOrderReady orderId = do
  res :: Either _ { order :: OrderDto } <- postJson ("/api/admin/orders/" <> orderId <> "/ready") {}
  pure (map _.order res)

adminMarkOrderPickedUp :: String -> Aff (Either { code :: String, message :: String } OrderDto)
adminMarkOrderPickedUp orderId = do
  res :: Either _ { order :: OrderDto } <- postJson ("/api/admin/orders/" <> orderId <> "/pickup") {}
  pure (map _.order res)

adminCancelOrder :: { orderId :: String, restock :: Boolean } -> Aff (Either { code :: String, message :: String } OrderDto)
adminCancelOrder { orderId, restock } = do
  res :: Either _ { order :: OrderDto } <- postJson ("/api/admin/orders/" <> orderId <> "/cancel") { restock }
  pure (map _.order res)

adminFetchAlerts :: Aff (Either { code :: String, message :: String } AdminAlertsDto)
adminFetchAlerts = getJson "/api/admin/alerts"

adminFetchProducts :: Aff (Either { code :: String, message :: String } (Array AdminProductDto))
adminFetchProducts = do
  res :: Either _ { products :: Array AdminProductDto } <- getJson "/api/admin/products?limit=200"
  pure (map _.products res)

type RawSoldInShopResponse =
  { warning :: Boolean
  , remainingStock :: Maybe Int
  , activeOnlineReservations :: Maybe Int
  , availableStock :: Maybe Int
  , reservedOnline :: Maybe Int
  }

adminSoldInShop :: { productId :: String, quantity :: Int } -> Aff (Either { code :: String, message :: String } SoldInShopOutcomeDto)
adminSoldInShop { productId, quantity } = do
  res :: Either _ RawSoldInShopResponse <- postJson ("/api/admin/products/" <> productId <> "/sold-in-shop") { quantity }
  pure $ res <#> \r ->
    if r.warning then
      SoldInShopWarn
        { availableStock: fromMaybe 0 r.availableStock
        , reservedOnline: fromMaybe 0 r.reservedOnline
        }
    else
      SoldInShopOk
        { remainingStock: fromMaybe 0 r.remainingStock
        , activeOnlineReservations: fromMaybe 0 r.activeOnlineReservations
        }

adminFetchDiscogsFolders :: Aff (Either { code :: String, message :: String } { username :: String, folders :: Array DiscogsFolderDto })
adminFetchDiscogsFolders = getJson "/api/admin/discogs/folders"

adminFetchDiscogsRuns :: Aff (Either { code :: String, message :: String } { activeRun :: Maybe DiscogsRunDto, runs :: Array DiscogsRunDto })
adminFetchDiscogsRuns = getJson "/api/admin/discogs/runs?limit=20"

adminStartDiscogsImport :: { folderId :: Int } -> Aff (Either { code :: String, message :: String } DiscogsRunDto)
adminStartDiscogsImport payload = do
  res :: Either _ { run :: DiscogsRunDto } <- postJson "/api/admin/discogs/import" payload
  pure (map _.run res)

adminCancelImportRun :: { runId :: String, reason :: String } -> Aff (Either { code :: String, message :: String } DiscogsRunDto)
adminCancelImportRun { runId, reason } = do
  res :: Either _ { run :: DiscogsRunDto } <- postJson ("/api/admin/discogs/runs/" <> runId <> "/cancel") { reason }
  pure (map _.run res)

adminFetchWpRuns :: Aff (Either { code :: String, message :: String } { configured :: Boolean, host :: String, activeRun :: Maybe DiscogsRunDto, runs :: Array DiscogsRunDto })
adminFetchWpRuns = getJson "/api/admin/wordpress/runs?limit=20"

adminStartWpImport :: Aff (Either { code :: String, message :: String } DiscogsRunDto)
adminStartWpImport = do
  res :: Either _ { run :: DiscogsRunDto } <- postJson "/api/admin/wordpress/import" {}
  pure (map _.run res)

adminCancelWpRun :: { runId :: String, reason :: String } -> Aff (Either { code :: String, message :: String } DiscogsRunDto)
adminCancelWpRun { runId, reason } = do
  res :: Either _ { run :: DiscogsRunDto } <- postJson ("/api/admin/wordpress/runs/" <> runId <> "/cancel") { reason }
  pure (map _.run res)

adminFetchDrafts :: Aff (Either { code :: String, message :: String } { drafts :: Array DraftProductDto, categories :: Array CategorySummaryDto })
adminFetchDrafts = getJson "/api/admin/drafts?limit=100"

adminUpdateDraft
  :: String
  -> { artist :: String
     , title :: String
     , label :: String
     , catno :: String
     , year :: Maybe Int
     , clearYear :: Boolean
     , condition :: String
     , priceTetri :: Int
     , stock :: Int
     , coverImageUrl :: String
     , descriptionKa :: String
     , descriptionEn :: String
     , categories :: Array String
     }
  -> Aff (Either { code :: String, message :: String } DraftProductDto)
adminUpdateDraft productId payload = do
  res :: Either _ { draft :: DraftProductDto } <- patchJson ("/api/admin/drafts/" <> productId) payload
  pure (map _.draft res)

adminPublishDraft :: String -> Aff (Either { code :: String, message :: String } Unit)
adminPublishDraft productId = do
  res :: Either _ { ok :: Boolean } <- postJson ("/api/admin/drafts/" <> productId <> "/publish") {}
  pure (void res)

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
