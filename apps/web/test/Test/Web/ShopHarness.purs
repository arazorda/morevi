-- | JS-friendly test harness exposing the compiled Phase 3 adapters (`Bank`, `Mail`, `Clock`,
-- | `Ids`, `Cache`, cookies) and `Server.ShopApi` handlers over `InMemoryShop` for Vitest E2E tests.
module Test.Web.ShopHarness
  ( main
  , createHarness
  , sha256Utf8HexJs
  , parseCookiesJs
  , buildBrowserIdCookieJs
  , buildSessionCookieJs
  , clearSessionCookieJs
  ) where

import Prelude

import Bank as Bank
import Control.Promise (Promise, fromAff)
import Data.Array as Array
import Data.ArrayBuffer.Types (Uint8Array)
import Data.Either (Either(..))
import Data.Foldable (foldM)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Mail as Mail
import Morevi.Fulfilment (Fulfilment(..))
import Morevi.Language (Language(..))
import Morevi.Money as Money
import Morevi.Order (AlertKind(..))
import Morevi.Shop (BankReceiptStatus(..), CronSummary)
import Morevi.Time (Timestamp(..))
import Server.AuthCookie
  ( clearSessionCookie
  , parseCookies
  , withBrowserIdCookie
  , withSessionCookie
  )
import Server.Crypto (sha256Utf8HexEffect)
import Server.ShopAdapters
  ( bankServiceFromClient
  , liveCacheService
  , liveIdService
  , mailServiceFromClient
  )
import Server.ShopApi
  ( ShopApiEnv
  , handleAdminAlerts
  , handleAdminOrderCancel
  , handleAdminOrderPickup
  , handleAdminOrderReady
  , handleAdminProductSoldInShop
  , handleAuthCode
  , handleAuthLogout
  , handleAuthVerify
  , handleBankCallback
  , handleCheckout
  , handleGetOrder
  , handleShopCronTick
  )
import Server.ShopQueries (UpsertProductInput)
import TanStack.Start (ApiResponse, ApiResponseBody(..), HttpStatus(..), emptyResponse, statusCode)
import Test.Web.InMemoryShop (findOrderByIdRaw, getProductStock, newInMemoryShop)

main :: Effect Unit
main = pure unit

type HarnessConfig =
  { bogAuthUrl :: String
  , bogApiBaseUrl :: String
  , bogClientId :: String
  , bogClientSecret :: String
  , bogPublicKeyPem :: Nullable String
  , bogCallbackUrl :: String
  , bogSuccessUrl :: String
  , bogFailUrl :: String
  , resendApiBaseUrl :: String
  , resendApiKey :: String
  , mailFrom :: String
  , shopBaseUrl :: String
  , shopAlertEmails :: Array String
  , alertWebhookUrl :: Nullable String
  , adminBearerSecret :: Nullable String
  , secureCookies :: Boolean
  , initialTimeMs :: Number
  }

type JsApiResponse =
  { status :: Int
  , headers :: Array { name :: String, value :: String }
  , bodyText :: String
  }

encodeApiResponse :: ApiResponse -> JsApiResponse
encodeApiResponse res =
  { status: statusCode res.status
  , headers: map (\(Tuple name value) -> { name, value }) res.headers
  , bodyText: case res.body of
      TextBody t -> t
      _ -> ""
  }

createHarness
  :: HarnessConfig
  -> Effect
       { setClockMs :: Number -> Effect Unit
       , advanceClockMs :: Number -> Effect Unit
       , drainWaitUntil :: Effect (Promise Int)
       , upsertProduct :: UpsertProductInput -> Effect (Promise Unit)
       , addAdminEmail :: String -> Effect (Promise Unit)
       , getProductStock :: String -> Effect (Promise (Nullable Int))
       , getOrderBankId :: String -> Effect (Promise (Nullable String))
       , seedAwaitingBankOrder ::
           { orderId :: String
           , orderNumber :: String
           , accessToken :: String
           , browserId :: String
           , customerEmail :: String
           , productId :: String
           , unitPriceTetri :: Int
           , quantity :: Int
           , bankIdempotencyKey :: String
           }
           -> Effect (Promise Unit)
       , latchAlertForTest :: { orderId :: String, kind :: String } -> Effect (Promise Unit)
       , checkBankReceiptStatus :: String -> Effect (Promise { ok :: Boolean, tag :: String, amountTetri :: Nullable Int, currency :: Nullable String, error :: Nullable String })
       , invalidateProductsCache :: Array String -> Effect (Promise Unit)
       , checkout :: { cookieHeader :: Nullable String, rawBody :: String } -> Effect (Promise JsApiResponse)
       , bankCallback :: { signature :: Nullable String, rawBody :: Uint8Array } -> Effect (Promise JsApiResponse)
       , getOrder :: { token :: String, reconcile :: Boolean, cookieHeader :: Nullable String, authHeader :: Nullable String } -> Effect (Promise JsApiResponse)
       , authCode :: { rawBody :: String } -> Effect (Promise JsApiResponse)
       , authVerify :: { rawBody :: String } -> Effect (Promise JsApiResponse)
       , authLogout :: { cookieHeader :: Nullable String } -> Effect (Promise JsApiResponse)
       , runCron :: Effect (Promise CronSummary)
       , adminReady :: { orderId :: String, cookieHeader :: Nullable String, authHeader :: Nullable String } -> Effect (Promise JsApiResponse)
       , adminPickup :: { orderId :: String, cookieHeader :: Nullable String, authHeader :: Nullable String } -> Effect (Promise JsApiResponse)
       , adminCancel :: { orderId :: String, rawBody :: String, cookieHeader :: Nullable String, authHeader :: Nullable String } -> Effect (Promise JsApiResponse)
       , adminSoldInShop :: { productId :: String, rawBody :: String, cookieHeader :: Nullable String, authHeader :: Nullable String } -> Effect (Promise JsApiResponse)
       , adminAlerts :: { cookieHeader :: Nullable String, authHeader :: Nullable String } -> Effect (Promise JsApiResponse)
       , generateSampleIds :: Effect (Promise { orderId :: String, orderNumber :: String, accessToken :: String, idempotencyKey :: String, outboxId :: String, loginCodeId :: String, loginCode :: String })
       }
createHarness cfg = do
  shop <- newInMemoryShop
  clockRef <- Ref.new cfg.initialTimeMs
  pendingBgRef <- Ref.new ([] :: Array (Aff Unit))

  let
    bankConfig = (Bank.defaultConfig { clientId: cfg.bogClientId, clientSecret: cfg.bogClientSecret })
      { authUrl = cfg.bogAuthUrl
      , apiBaseUrl = cfg.bogApiBaseUrl
      }
  bankClient <- Bank.newClientWithClock (Ref.read clockRef) bankConfig

  let
    mailClient = Mail.newClient
      ( (Mail.defaultConfig { apiKey: cfg.resendApiKey, from: cfg.mailFrom })
          { apiBaseUrl = cfg.resendApiBaseUrl
          }
      )
    bankService = bankServiceFromClient
      { client: bankClient
      , shopBaseUrl: cfg.shopBaseUrl
      , callbackUrl: cfg.bogCallbackUrl
      , redirectUrls: Nothing
      , ttlMinutes: Just 15
      }
    mailService = mailServiceFromClient
      { client: mailClient
      , shopBaseUrl: cfg.shopBaseUrl
      , shopAlertEmails: cfg.shopAlertEmails
      , alertWebhookUrl: toMaybe cfg.alertWebhookUrl
      , pickupNote: Nothing
      , findOrderEmailContext: shop.queries.findOrderEmailContext
      }
    clockService =
      { now: liftEffect (Timestamp <$> Ref.read clockRef)
      }

    scheduleWaitUntil :: Aff Unit -> Effect Unit
    scheduleWaitUntil work = Ref.modify_ (\arr -> Array.snoc arr work) pendingBgRef

    env :: ShopApiEnv
    env =
      { services:
          { db: shop.db
          , bank: bankService
          , mail: mailService
          , clock: clockService
          , ids: liveIdService
          , cache: liveCacheService
          }
      , queries: shop.queries
      , scheduleWaitUntil
      , bogPublicKeyPem: toMaybe cfg.bogPublicKeyPem
      , secureCookies: cfg.secureCookies
      , adminBearerSecret: toMaybe cfg.adminBearerSecret
      }

  pure
    { setClockMs: \ms -> Ref.write ms clockRef
    , advanceClockMs: \delta -> Ref.modify_ (_ + delta) clockRef
    , drainWaitUntil: fromAff do
        tasks <- liftEffect do
          current <- Ref.read pendingBgRef
          Ref.write [] pendingBgRef
          pure current
        foldM (\n task -> task *> pure (n + 1)) 0 tasks
    , upsertProduct: \p -> fromAff (shop.queries.upsertProduct p)
    , addAdminEmail: \e -> fromAff (shop.queries.addAdminEmail e)
    , getProductStock: \pid -> fromAff (toNullable <$> getProductStock shop pid)
    , getOrderBankId: \oid -> fromAff do
        mOrder <- findOrderByIdRaw shop oid
        pure (toNullable (mOrder >>= _.bankOrderId))
    , seedAwaitingBankOrder: \seed -> fromAff do
        now <- clockService.now
        let unitPrice = fromMaybe Money.free (Money.fromTetri seed.unitPriceTetri)
        let total = fromMaybe Money.free (Money.multiply unitPrice seed.quantity)
        void $ shop.db.reserveOrder
          { id: seed.orderId
          , orderNumber: seed.orderNumber
          , accessToken: seed.accessToken
          , browserId: seed.browserId
          , customerEmail: seed.customerEmail
          , language: En
          , fulfilment: Pickup
          , lines: [ { productId: seed.productId, unitPrice, quantity: seed.quantity } ]
          , total
          , bankIdempotencyKey: seed.bankIdempotencyKey
          , createdAt: now
          }
    , latchAlertForTest: \{ orderId, kind } -> fromAff do
        now <- clockService.now
        let
          parsedKind = case kind of
            "refund_refused" -> RefundRefusedAlert
            "email_failed" -> EmailFailedAlert
            "amount_mismatch" -> AmountMismatchAlert
            _ -> BankWaitTooLongAlert
        void $ shop.db.latchOrderAlert { orderId, kind: parsedKind, now }
    , checkBankReceiptStatus: \bankOrderId -> fromAff do
        res <- bankService.getOrderStatus bankOrderId
        pure case res of
          Right (ReceiptPaid r) ->
            { ok: true
            , tag: "paid"
            , amountTetri: toNullable (Just (Money.toTetri r.amount))
            , currency: toNullable (Just r.currency)
            , error: toNullable Nothing
            }
          Right ReceiptPending ->
            { ok: true, tag: "pending", amountTetri: toNullable Nothing, currency: toNullable Nothing, error: toNullable Nothing }
          Right ReceiptRejected ->
            { ok: true, tag: "rejected", amountTetri: toNullable Nothing, currency: toNullable Nothing, error: toNullable Nothing }
          Right ReceiptRefundRequested ->
            { ok: true, tag: "refund_requested", amountTetri: toNullable Nothing, currency: toNullable Nothing, error: toNullable Nothing }
          Right ReceiptRefunded ->
            { ok: true, tag: "refunded", amountTetri: toNullable Nothing, currency: toNullable Nothing, error: toNullable Nothing }
          Right ReceiptRefundRefused ->
            { ok: true, tag: "refund_refused", amountTetri: toNullable Nothing, currency: toNullable Nothing, error: toNullable Nothing }
          Left err ->
            { ok: false, tag: "error", amountTetri: toNullable Nothing, currency: toNullable Nothing, error: toNullable (Just (show err)) }
    , invalidateProductsCache: \pids -> fromAff (liveCacheService.invalidateProducts pids)
    , checkout: \{ cookieHeader, rawBody } ->
        fromAff (encodeApiResponse <$> handleCheckout env { cookieHeader: toMaybe cookieHeader, rawBody })
    , bankCallback: \{ signature, rawBody } ->
        fromAff (encodeApiResponse <$> handleBankCallback env { signature: toMaybe signature, rawBody })
    , getOrder: \{ token, reconcile, cookieHeader, authHeader } ->
        fromAff
          ( encodeApiResponse <$> handleGetOrder env
              { token
              , reconcile
              , cookieHeader: toMaybe cookieHeader
              , authHeader: toMaybe authHeader
              }
          )
    , authCode: \{ rawBody } ->
        fromAff (encodeApiResponse <$> handleAuthCode env { rawBody })
    , authVerify: \{ rawBody } ->
        fromAff (encodeApiResponse <$> handleAuthVerify env { rawBody })
    , authLogout: \{ cookieHeader } ->
        fromAff (encodeApiResponse <$> handleAuthLogout env { cookieHeader: toMaybe cookieHeader })
    , runCron: fromAff (handleShopCronTick env)
    , adminReady: \{ orderId, cookieHeader, authHeader } ->
        fromAff
          ( encodeApiResponse <$> handleAdminOrderReady env
              { orderId
              , cookieHeader: toMaybe cookieHeader
              , authHeader: toMaybe authHeader
              }
          )
    , adminPickup: \{ orderId, cookieHeader, authHeader } ->
        fromAff
          ( encodeApiResponse <$> handleAdminOrderPickup env
              { orderId
              , cookieHeader: toMaybe cookieHeader
              , authHeader: toMaybe authHeader
              }
          )
    , adminCancel: \{ orderId, rawBody, cookieHeader, authHeader } ->
        fromAff
          ( encodeApiResponse <$> handleAdminOrderCancel env
              { orderId
              , rawBody
              , cookieHeader: toMaybe cookieHeader
              , authHeader: toMaybe authHeader
              }
          )
    , adminSoldInShop: \{ productId, rawBody, cookieHeader, authHeader } ->
        fromAff
          ( encodeApiResponse <$> handleAdminProductSoldInShop env
              { productId
              , rawBody
              , cookieHeader: toMaybe cookieHeader
              , authHeader: toMaybe authHeader
              }
          )
    , adminAlerts: \{ cookieHeader, authHeader } ->
        fromAff
          ( encodeApiResponse <$> handleAdminAlerts env
              { cookieHeader: toMaybe cookieHeader
              , authHeader: toMaybe authHeader
              }
          )
    , generateSampleIds: fromAff do
        orderId <- liveIdService.newOrderId
        orderNumber <- liveIdService.newOrderNumber
        accessToken <- liveIdService.newAccessToken
        idempotencyKey <- liveIdService.newIdempotencyKey
        outboxId <- liveIdService.newOutboxId
        loginCodeId <- liveIdService.newLoginCodeId
        loginCode <- liveIdService.newLoginCode
        pure { orderId, orderNumber, accessToken, idempotencyKey, outboxId, loginCodeId, loginCode }
    }

sha256Utf8HexJs :: String -> Effect String
sha256Utf8HexJs = sha256Utf8HexEffect

parseCookiesJs :: String -> Array { name :: String, value :: String }
parseCookiesJs = map (\(Tuple name value) -> { name, value }) <<< parseCookies

firstSetCookie :: ApiResponse -> String
firstSetCookie res = case Array.find (\(Tuple k _) -> k == "set-cookie") res.headers of
  Just (Tuple _ v) -> v
  Nothing -> ""

buildBrowserIdCookieJs :: { value :: String, secure :: Boolean } -> String
buildBrowserIdCookieJs opts = firstSetCookie (withBrowserIdCookie opts (emptyResponse StatusOK))

buildSessionCookieJs :: { value :: String, maxAgeSeconds :: Int, secure :: Boolean } -> String
buildSessionCookieJs opts = firstSetCookie (withSessionCookie opts (emptyResponse StatusOK))

clearSessionCookieJs :: { secure :: Boolean } -> String
clearSessionCookieJs opts = firstSetCookie (clearSessionCookie opts (emptyResponse StatusOK))
