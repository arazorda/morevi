-- | Runtime wiring for Phase 3 Shop API routes.
-- | Loads Bank of Georgia, Resend mail, alert webhook, cache, and cookie configuration from
-- | server environment variables, and plugs in `DatabaseService` + `ShopQueries` via a
-- | `ServerRef` hook (populated by `Turso.Shop` on merge, or returning 503 when unconfigured).
module Server.ShopRuntime
  ( ShopBackend
  , registerShopBackend
  , clearShopBackend
  , resolveShopApiEnv
  , resolveOptionalShopApiEnv
  ) where

import Prelude

import Bank as Bank
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, split, trim)
import Data.String.CodeUnits as CodeUnits
import Effect.Class (liftEffect)
import Mail as Mail
import Morevi.Shop.Types (DatabaseService)
import Server.AuthCookie (isSecureCookieContext)
import Server.ShopAdapters
  ( bankServiceFromClient
  , liveCacheService
  , liveClockService
  , liveIdService
  , mailServiceFromClient
  )
import Server.ShopApi (ShopApiEnv)
import Server.ShopQueries (ShopQueries)
import Server.Vercel (scheduleWaitUntilEffect)
import Turso.Shop as TursoShop
import TanStack.Start
  ( ApiRequest
  , ApiResponse
  , HttpStatus(..)
  , ServerM
  , ServerRef
  , apiRequestHeader
  , apiRequestUrl
  , createServerRef
  , getServerEnv
  , jsonResponse
  , readServerRef
  , withResponseHeader
  , writeServerRef
  )

type ShopBackend =
  { db :: DatabaseService
  , queries :: ShopQueries
  }

type CachedBankClient =
  { config :: Bank.Config
  , client :: Bank.BankClient
  }

backendRef :: ServerRef (Maybe ShopBackend)
backendRef = createServerRef Nothing

bankClientRef :: ServerRef (Maybe CachedBankClient)
bankClientRef = createServerRef Nothing

-- | Plug in the concrete `DatabaseService` + `ShopQueries` implementation (e.g. `Turso.Shop`).
registerShopBackend :: ShopBackend -> ServerM Unit
registerShopBackend backend = writeServerRef (Just backend) backendRef

-- | Clear the registered database backend (useful in tests).
clearShopBackend :: ServerM Unit
clearShopBackend = writeServerRef Nothing backendRef

-- | Resolves a `ShopApiEnv` for `/api/cron`: uses an explicitly registered test backend if
-- | present, or automatically wires `Turso.Shop` when `TURSO_DATABASE_URL` AND either
-- | `BOG_CLIENT_ID` or `SHOP_CRON_ENABLED=1` are configured (so Phase 0b skeleton checks
-- | without shop tables remain unaffected).
resolveOptionalShopApiEnv :: ApiRequest -> ServerM (Maybe ShopApiEnv)
resolveOptionalShopApiEnv request = do
  mBackend <- readServerRef backendRef
  case mBackend of
    Just backend -> Just <$> buildShopApiEnv request backend
    Nothing -> do
      mBogClientId <- getNonEmptyEnv "BOG_CLIENT_ID"
      mCronEnabled <- getNonEmptyEnv "SHOP_CRON_ENABLED"
      if mBogClientId == Nothing && mCronEnabled /= Just "1" then
        pure Nothing
      else
        resolveTursoShopBackend >>= case _ of
          Nothing -> pure Nothing
          Just backend -> Just <$> buildShopApiEnv request backend

-- | Resolves a `ShopApiEnv` for an incoming Shop API request: prefers an explicitly registered
-- | backend (tests), otherwise wires `Turso.Shop` directly from `TURSO_DATABASE_URL` /
-- | `TURSO_AUTH_TOKEN`, returning `503 Service Unavailable` with `Cache-Control: no-store`
-- | when neither is configured.
resolveShopApiEnv :: ApiRequest -> ServerM (Either ApiResponse ShopApiEnv)
resolveShopApiEnv request = do
  mBackend <- readServerRef backendRef >>= case _ of
    Just b -> pure (Just b)
    Nothing -> resolveTursoShopBackend
  case mBackend of
    Just backend -> Right <$> buildShopApiEnv request backend
    Nothing ->
      pure
        $ Left
        $ withResponseHeader "cache-control" "no-store"
        $ jsonResponse StatusServiceUnavailable
            { ok: false
            , error: "shop_not_configured"
            , message: "Shop database backend is not configured"
            }

resolveTursoShopBackend :: ServerM (Maybe ShopBackend)
resolveTursoShopBackend = do
  mUrl <- getNonEmptyEnv "TURSO_DATABASE_URL"
  case mUrl of
    Nothing -> pure Nothing
    Just url -> do
      authToken <- fromMaybe "" <$> getServerEnv "TURSO_AUTH_TOKEN"
      let db = { url, authToken }
      pure (Just { db: TursoShop.databaseService db, queries: TursoShop.shopQueries db })

buildShopApiEnv :: ApiRequest -> ShopBackend -> ServerM ShopApiEnv
buildShopApiEnv request backend = do
  shopBaseUrl <- stripTrailingSlash <<< fromMaybe "https://morevi.ge" <$> getNonEmptyEnv "SHOP_BASE_URL"
  bogClientId <- fromMaybe "" <$> getNonEmptyEnv "BOG_CLIENT_ID"
  bogClientSecret <- fromMaybe "" <$> getNonEmptyEnv "BOG_CLIENT_SECRET"
  bogAuthUrl <- fromMaybe Bank.defaultAuthUrl <$> getNonEmptyEnv "BOG_AUTH_URL"
  bogApiBaseUrl <- fromMaybe Bank.defaultApiBaseUrl <$> getNonEmptyEnv "BOG_API_BASE_URL"
  bogCallbackUrl <- fromMaybe (shopBaseUrl <> "/api/bank/callback") <$> getNonEmptyEnv "BOG_CALLBACK_URL"
  mBogSuccessUrl <- getNonEmptyEnv "BOG_SUCCESS_URL"
  mBogFailUrl <- getNonEmptyEnv "BOG_FAIL_URL"
  bogTtlMinutes <- map (\s -> Int.fromString s) <$> getNonEmptyEnv "BOG_TTL_MINUTES"
  bogPublicKeyPem <- map normalizePem <$> getNonEmptyEnv "BOG_PUBLIC_KEY_PEM"

  resendApiKey <- fromMaybe "" <$> getNonEmptyEnv "RESEND_API_KEY"
  mailFrom <- fromMaybe "Morevi <orders@morevi.ge>" <$> getNonEmptyEnv "MAIL_FROM"
  mailReplyTo <- getNonEmptyEnv "MAIL_REPLY_TO"
  resendApiBaseUrl <- fromMaybe Mail.defaultApiBaseUrl <$> getNonEmptyEnv "RESEND_API_BASE_URL"
  alertEmailsRaw <- getNonEmptyEnv "SHOP_ALERT_EMAILS"
  alertWebhookUrl <- getNonEmptyEnv "SHOP_ALERT_WEBHOOK_URL"
  mPickupKa <- getNonEmptyEnv "SHOP_PICKUP_NOTE_KA"
  mPickupEn <- getNonEmptyEnv "SHOP_PICKUP_NOTE_EN"
  adminBearerSecret <- getNonEmptyEnv "ADMIN_SECRET"

  let
    bogRedirectOverride = case mBogSuccessUrl, mBogFailUrl of
      Just success, Just fail -> Just { success, fail }
      _, _ -> Nothing
    pickupNote = case mPickupKa, mPickupEn of
      Just ka, Just en -> Just { ka, en }
      _, _ -> Nothing

    bankConfig :: Bank.Config
    bankConfig = (Bank.defaultConfig { clientId: bogClientId, clientSecret: bogClientSecret })
      { authUrl = bogAuthUrl
      , apiBaseUrl = bogApiBaseUrl
      }

    mailConfig :: Mail.Config
    mailConfig = (Mail.defaultConfig { apiKey: resendApiKey, from: mailFrom })
      { replyTo = mailReplyTo
      , apiBaseUrl = resendApiBaseUrl
      }
    shopAlertEmails = case alertEmailsRaw of
      Nothing -> []
      Just raw -> Array.filter (_ /= "") (map trim (split (Pattern ",") raw))
    secureCookies = isSecureCookieContext
      { forwardedProto: apiRequestHeader "x-forwarded-proto" request
      , requestUrl: apiRequestUrl request
      }

  bankClient <- getOrCreateBankClient bankConfig
  let
    mailClient = Mail.newClient mailConfig
    bankService = bankServiceFromClient
      { client: bankClient
      , shopBaseUrl
      , callbackUrl: bogCallbackUrl
      , redirectUrls: bogRedirectOverride
      , ttlMinutes: join bogTtlMinutes
      }
    mailService = mailServiceFromClient
      { client: mailClient
      , shopBaseUrl
      , shopAlertEmails
      , alertWebhookUrl
      , pickupNote
      , findOrderEmailContext: backend.queries.findOrderEmailContext
      }

  pure
    { services:
        { db: backend.db
        , bank: bankService
        , mail: mailService
        , clock: liveClockService
        , ids: liveIdService
        , cache: liveCacheService
        }
    , queries: backend.queries
    , scheduleWaitUntil: scheduleWaitUntilEffect
    , bogPublicKeyPem
    , secureCookies
    , adminBearerSecret
    }

getOrCreateBankClient :: Bank.Config -> ServerM Bank.BankClient
getOrCreateBankClient config = do
  mCached <- readServerRef bankClientRef
  case mCached of
    Just cached | sameBankConfig cached.config config ->
      pure cached.client
    _ -> do
      client <- liftEffect (Bank.newClient config)
      writeServerRef (Just { config, client }) bankClientRef
      pure client

sameBankConfig :: Bank.Config -> Bank.Config -> Boolean
sameBankConfig a b =
  a.clientId == b.clientId
    && a.clientSecret == b.clientSecret
    && a.authUrl == b.authUrl
    && a.apiBaseUrl == b.apiBaseUrl
    && a.timeoutMs == b.timeoutMs
    && a.tokenExpiryBufferMs == b.tokenExpiryBufferMs

getNonEmptyEnv :: String -> ServerM (Maybe String)
getNonEmptyEnv name = do
  mVal <- getServerEnv name
  pure case mVal of
    Just v | trim v /= "" -> Just (trim v)
    _ -> Nothing

normalizePem :: String -> String
normalizePem = replaceAll (Pattern "\\n") (Replacement "\n")

stripTrailingSlash :: String -> String
stripTrailingSlash url =
  let
    len = CodeUnits.length url
  in
    if len > 0 && CodeUnits.drop (len - 1) url == "/" then
      stripTrailingSlash (CodeUnits.take (len - 1) url)
    else
      url
