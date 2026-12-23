-- | Testable Phase 3 Shop API handlers parameterized on `ShopApiEnv` (`Services` + `ShopQueries`).
-- | Every response explicitly sets `Cache-Control: no-store`.
module Server.ShopApi
  ( ShopApiEnv
  , authorizeAdminRequest
  , handleCheckout
  , handleBankCallback
  , handleGetOrder
  , handleAuthCode
  , handleAuthVerify
  , handleAuthLogout
  , handleAuthMe
  , handleShopCronTick
  , handleAdminOrdersList
  , handleAdminProductsList
  , handleAdminOrderReady
  , handleAdminOrderPickup
  , handleAdminOrderCancel
  , handleAdminProductSoldInShop
  , handleAdminAlerts
  , orderStateCode
  ) where

import Prelude

import Bank as Bank
import Data.ArrayBuffer.Types (Uint8Array)
import Data.Either (Either(..))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect)
import Morevi.Cart (CartLine)
import Morevi.Fulfilment (Fulfilment(..), fulfilmentCode)
import Morevi.Language (Language(..), languageCode, parseLanguageCode)
import Morevi.Money as Money
import Morevi.Order
  ( OrderEmailKind(..)
  , OrderState(..)
  , OutboxState(..)
  , RefundReason(..)
  , RefundState(..)
  , UnpaidStage(..)
  , isUnpaid
  )
import Morevi.Shop
  ( AdminError(..)
  , AlertRecord
  , AlertSendState(..)
  , AuthError(..)
  , CheckoutError(..)
  , CheckoutResult(..)
  , CronSummary
  , OrderRecord
  , OutboxItem
  , ReconcileResult(..)
  , Services
  , SoldInShopResult(..)
  , adminCancel
  , adminMarkPickedUp
  , adminSoldInShop
  , advanceOrderRefund
  , checkout
  , flushAlerts
  , flushOutbox
  , normalizeEmail
  , reconcileOrderCore
  , requestLoginCode
  , runCronTick
  , verifyLoginCode
  )
import Morevi.Time as Time
import Server.AuthCookie
  ( browserIdCookieName
  , clearSessionCookie
  , lookupCookie
  , sessionCookieName
  , sessionMaxAgeSeconds
  , withBrowserIdCookie
  , withSessionCookie
  )
import Server.Crypto (verifyBearerSecret)
import Server.ShopAdapters (alertKindCode, hashSecretToken, newBrowserId, newSessionId, newSessionToken)
import Server.ShopQueries (ShopQueries)
import TanStack.Start
  ( ApiResponse
  , HttpStatus(..)
  , jsonResponse
  , withResponseHeader
  )
import Yoga.JSON as JSON

type ShopApiEnv =
  { services :: Services
  , queries :: ShopQueries
  , scheduleWaitUntil :: Aff Unit -> Effect Unit
  , bogPublicKeyPem :: Maybe String
  , secureCookies :: Boolean
  , adminBearerSecret :: Maybe String
  }

noStore :: ApiResponse -> ApiResponse
noStore = withResponseHeader "cache-control" "no-store"

type RawCheckoutLine =
  { productId :: String
  , unitPrice :: Maybe Int
  , unitPriceTetri :: Maybe Int
  , quantity :: Int
  }

type RawCheckoutBody =
  { customerEmail :: String
  , language :: Maybe String
  , lines :: Array RawCheckoutLine
  }

-- | `POST /api/checkout`
handleCheckout
  :: ShopApiEnv
  -> { cookieHeader :: Maybe String, rawBody :: String }
  -> Aff ApiResponse
handleCheckout env { cookieHeader, rawBody } = do
  mExistingBrowserId <- pure (lookupCookie browserIdCookieName cookieHeader)
  { browserId, mintedBrowserId } <- case mExistingBrowserId of
    Just existing -> pure { browserId: existing, mintedBrowserId: Nothing }
    Nothing -> do
      fresh <- newBrowserId
      pure { browserId: fresh, mintedBrowserId: Just fresh }
  let
    withBrowserCookie :: ApiResponse -> ApiResponse
    withBrowserCookie res = case mintedBrowserId of
      Nothing -> noStore res
      Just bid ->
        noStore (withBrowserIdCookie { value: bid, secure: env.secureCookies } res)
  case decodeCheckoutBody rawBody of
    Left { code, message } ->
      pure (withBrowserCookie (jsonResponse StatusBadRequest { ok: false, error: code, message }))
    Right parsed -> do
      outcome <- checkout env.services
        { browserId
        , customerEmail: parsed.customerEmail
        , language: parsed.language
        , fulfilment: Pickup
        , lines: parsed.lines
        }
      pure $ withBrowserCookie case outcome of
        Right (RedirectToBank r) ->
          jsonResponse StatusOK
            { ok: true
            , result: "redirect"
            , orderId: r.order.id
            , orderNumber: r.order.orderNumber
            , accessToken: r.order.accessToken
            , paymentUrl: r.paymentUrl
            , resumed: r.resumed
            }
        Right (OrderAlreadySettled o) ->
          jsonResponse StatusOK
            { ok: true
            , result: "already_settled"
            , orderId: o.id
            , orderNumber: o.orderNumber
            , accessToken: o.accessToken
            , state: orderStateCode o.state
            }
        Left err -> checkoutErrorResponse err

decodeCheckoutBody
  :: String
  -> Either { code :: String, message :: String }
       { customerEmail :: String, language :: Language, lines :: Array CartLine }
decodeCheckoutBody rawBody = case JSON.readJSON rawBody of
  Left _ ->
    Left { code: "invalid_json", message: "Invalid JSON checkout request body" }
  Right (raw :: RawCheckoutBody) -> do
    language <- parseOptionalLanguage raw.language
    lines <- traverse decodeLine raw.lines
    Right { customerEmail: raw.customerEmail, language, lines }
  where
  decodeLine :: RawCheckoutLine -> Either { code :: String, message :: String } CartLine
  decodeLine line =
    let
      mTetri = case line.unitPriceTetri of
        Just t -> Just t
        Nothing -> line.unitPrice
    in
      case mTetri >>= Money.fromTetri of
        Nothing ->
          Left { code: "invalid_price", message: "Invalid unit price for product " <> line.productId }
        Just unitPrice ->
          Right { productId: line.productId, unitPrice, quantity: line.quantity }

checkoutErrorResponse :: CheckoutError -> ApiResponse
checkoutErrorResponse = case _ of
  CheckoutInvalidEmail ->
    jsonResponse StatusBadRequest { ok: false, error: "invalid_email", message: "Customer email is required" }
  CheckoutInvalidCart err ->
    jsonResponse StatusBadRequest { ok: false, error: "invalid_cart", message: show err }
  CheckoutDuplicateProduct pid ->
    jsonResponse StatusBadRequest { ok: false, error: "duplicate_product", message: "Duplicate product in cart: " <> pid }
  CheckoutProductUnavailable ->
    jsonResponse StatusConflict { ok: false, error: "product_unavailable", message: "One or more products are unavailable" }
  CheckoutPriceChanged ->
    jsonResponse StatusConflict { ok: false, error: "price_changed", message: "Product price changed since cart was loaded" }
  CheckoutOutOfStock ->
    jsonResponse StatusConflict { ok: false, error: "out_of_stock", message: "Insufficient stock for one or more items" }
  CheckoutConflict ->
    jsonResponse StatusConflict { ok: false, error: "conflict", message: "Checkout conflict, please retry" }
  CheckoutBankRefused msg ->
    jsonResponse StatusBadGateway { ok: false, error: "bank_refused", message: msg }
  CheckoutBankUnavailable msg ->
    jsonResponse StatusServiceUnavailable { ok: false, error: "bank_unavailable", message: msg }

-- | `POST /api/bank/callback`
-- | Verifies `Callback-Signature` over exact raw wire bytes BEFORE JSON parsing, reconciles
-- | the order, and schedules outbox/alert flushing via `waitUntil` without blocking the webhook.
handleBankCallback
  :: ShopApiEnv
  -> { signature :: Maybe String, rawBody :: Uint8Array }
  -> Aff ApiResponse
handleBankCallback env { signature, rawBody } =
  case env.bogPublicKeyPem of
    Just pem | String.trim pem /= "" -> do
      verified <- Bank.verifyCallbackBytes { publicKeyPem: pem, signature, rawBody }
      case verified of
        Left Bank.MissingSignature ->
          pure $ noStore $ jsonResponse StatusUnauthorized { ok: false, error: "missing_signature" }
        Left (Bank.MalformedSignature msg) ->
          pure $ noStore $ jsonResponse StatusUnauthorized { ok: false, error: "malformed_signature", message: msg }
        Left Bank.InvalidSignature ->
          pure $ noStore $ jsonResponse StatusUnauthorized { ok: false, error: "invalid_signature" }
        Left (Bank.InvalidPublicKey msg) ->
          pure $ noStore $ jsonResponse StatusServiceUnavailable { ok: false, error: "invalid_public_key", message: msg }
        Left (Bank.InvalidPayload msg) ->
          pure $ noStore $ jsonResponse StatusBadRequest { ok: false, error: "invalid_payload", message: msg }
        Right payload -> do
          mOrder <- env.services.db.findOrderByBankOrderId payload.orderId
          case mOrder of
            Nothing ->
              pure $ noStore $ jsonResponse StatusOK
                { ok: true
                , status: "ignored"
                , bankOrderId: payload.orderId
                }
            Just order -> case order.state of
              OrderRefund { state: RefundWanted } -> handleRefundCallback order
              OrderRefund { state: RefundRequested } -> handleRefundCallback order
              _ -> do
                { result, order: updated, emailEnqueued } <- reconcileOrderCore env.services order
                liftEffect $ env.scheduleWaitUntil do
                  when emailEnqueued (void (attempt (flushOutbox env.services)))
                  void (attempt (flushAlerts env.services))
                pure $ noStore $ jsonResponse StatusOK
                  { ok: true
                  , status: reconcileStatusCode result
                  , orderId: updated.id
                  , orderNumber: updated.orderNumber
                  , state: orderStateCode updated.state
                  }
    _ ->
      pure $ noStore $ jsonResponse StatusServiceUnavailable
        { ok: false
        , error: "bank_public_key_not_configured"
        }
  where
  handleRefundCallback :: OrderRecord -> Aff ApiResponse
  handleRefundCallback order = do
    advanced <- advanceOrderRefund env.services order
    latest <- fromMaybe order <$> env.services.db.findOrderById order.id
    liftEffect $ env.scheduleWaitUntil do
      when advanced (void (attempt (flushOutbox env.services)))
      void (attempt (flushAlerts env.services))
    pure $ noStore $ jsonResponse StatusOK
      { ok: true
      , status: if advanced then "refund_updated" else "unchanged"
      , orderId: latest.id
      , orderNumber: latest.orderNumber
      , state: orderStateCode latest.state
      }

-- | `GET /api/orders/$token` (supports `?reconcile=1` for BOG return page).
handleGetOrder
  :: ShopApiEnv
  -> { token :: String
     , reconcile :: Boolean
     , cookieHeader :: Maybe String
     , authHeader :: Maybe String
     }
  -> Aff ApiResponse
handleGetOrder env { token, reconcile, cookieHeader, authHeader } = do
  mOrder <- resolveAuthorizedOrder
  case mOrder of
    Nothing ->
      pure $ noStore $ jsonResponse StatusNotFound { ok: false, error: "order_not_found" }
    Just order -> do
      latest <-
        if reconcile then do
          { order: updated, emailEnqueued } <- reconcileOrderCore env.services order
          liftEffect $ env.scheduleWaitUntil do
            when emailEnqueued (void (attempt (flushOutbox env.services)))
            void (attempt (flushAlerts env.services))
          pure updated
        else
          pure order
      pure $ noStore $ jsonResponse StatusOK
        { ok: true
        , order: serializeOrder latest
        }
  where
  resolveAuthorizedOrder :: Aff (Maybe OrderRecord)
  resolveAuthorizedOrder = do
    byToken <- env.queries.findOrderByAccessToken token
    case byToken of
      Just order -> pure (Just order)
      Nothing -> do
        adminBearer <- isValidAdminBearer env authHeader
        if adminBearer then
          env.services.db.findOrderById token
        else do
          mSession <- lookupActiveSession env cookieHeader
          case mSession of
            Nothing -> pure Nothing
            Just session -> do
              mById <- env.services.db.findOrderById token
              pure case mById of
                Just order
                  | session.isAdmin || normalizeEmail session.email == normalizeEmail order.customerEmail ->
                      Just order
                _ -> Nothing

type RawAuthCodeBody =
  { email :: String
  , language :: Maybe String
  }

-- | `POST /api/auth/code`
handleAuthCode :: ShopApiEnv -> { rawBody :: String } -> Aff ApiResponse
handleAuthCode env { rawBody } = case JSON.readJSON rawBody of
  Left _ ->
    pure $ noStore $ jsonResponse StatusBadRequest { ok: false, error: "invalid_json" }
  Right (raw :: RawAuthCodeBody) -> case parseOptionalLanguage raw.language of
    Left { code, message } ->
      pure $ noStore $ jsonResponse StatusBadRequest { ok: false, error: code, message }
    Right language -> do
      result <- requestLoginCode env.services { email: raw.email, language }
      pure $ noStore case result of
        Right _ ->
          jsonResponse StatusOK { ok: true }
        Left AuthInvalidEmail ->
          jsonResponse StatusBadRequest { ok: false, error: "invalid_email" }
        Left AuthRateLimited ->
          jsonResponse StatusTooManyRequests { ok: false, error: "rate_limited" }
        Left (AuthDeliveryFailed msg) ->
          jsonResponse StatusBadGateway { ok: false, error: "delivery_failed", message: msg }
        Left _ ->
          jsonResponse StatusBadRequest { ok: false, error: "auth_error" }

type RawAuthVerifyBody =
  { email :: String
  , code :: String
  }

-- | `POST /api/auth/verify`
handleAuthVerify :: ShopApiEnv -> { rawBody :: String } -> Aff ApiResponse
handleAuthVerify env { rawBody } = case JSON.readJSON rawBody of
  Left _ ->
    pure $ noStore $ jsonResponse StatusBadRequest { ok: false, error: "invalid_json" }
  Right (raw :: RawAuthVerifyBody) -> do
    result <- verifyLoginCode env.services { email: raw.email, code: raw.code }
    case result of
      Right verifiedEmail -> do
        sessionId <- newSessionId
        sessionToken <- newSessionToken
        now <- env.services.clock.now
        tokenHash <- hashSecretToken sessionToken
        let
          expiresAt = Time.addDuration now (Time.seconds (toNumber sessionMaxAgeSeconds))
        env.queries.createSession
          { id: sessionId
          , tokenHash
          , email: verifiedEmail
          , createdAt: now
          , expiresAt
          }
        isAdmin <- env.queries.isAdminEmail verifiedEmail
        pure
          $ noStore
          $ withSessionCookie
              { value: sessionToken
              , maxAgeSeconds: sessionMaxAgeSeconds
              , secure: env.secureCookies
              }
          $ jsonResponse StatusOK
              { ok: true
              , email: verifiedEmail
              , isAdmin
              }
      Left err ->
        pure $ noStore case err of
          AuthInvalidEmail ->
            jsonResponse StatusBadRequest { ok: false, error: "invalid_email" }
          AuthCodeNotFound ->
            jsonResponse StatusUnauthorized { ok: false, error: "invalid_code" }
          AuthInvalidCode ->
            jsonResponse StatusUnauthorized { ok: false, error: "invalid_code" }
          AuthCodeAlreadyUsed ->
            jsonResponse StatusUnauthorized { ok: false, error: "code_already_used" }
          AuthCodeExpired ->
            jsonResponse StatusUnauthorized { ok: false, error: "code_expired" }
          AuthTooManyAttempts ->
            jsonResponse StatusTooManyRequests { ok: false, error: "too_many_attempts" }
          AuthRateLimited ->
            jsonResponse StatusTooManyRequests { ok: false, error: "rate_limited" }
          AuthDeliveryFailed msg ->
            jsonResponse StatusBadGateway { ok: false, error: "delivery_failed", message: msg }

-- | `POST /api/auth/logout`
handleAuthLogout :: ShopApiEnv -> { cookieHeader :: Maybe String } -> Aff ApiResponse
handleAuthLogout env { cookieHeader } = do
  case lookupCookie sessionCookieName cookieHeader of
    Just sessionToken -> do
      tokenHash <- hashSecretToken sessionToken
      env.queries.deleteSessionByTokenHash tokenHash
    Nothing ->
      pure unit
  pure
    $ noStore
    $ clearSessionCookie { secure: env.secureCookies }
    $ jsonResponse StatusOK { ok: true }

type SerializedLegacyOrder =
  { id :: String
  , orderNumber :: String
  , status :: String
  , totalTetri :: Int
  , currency :: String
  , itemsJson :: String
  , createdAt :: Number
  }

type SerializedOrderWithToken =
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
  , lines :: Array { productId :: String, unitPriceTetri :: Int, quantity :: Int }
  , createdAt :: Number
  }

-- | `GET /api/auth/me`
-- | Returns the active session, admin flag, live orders, and legacy WordPress orders.
handleAuthMe :: ShopApiEnv -> { cookieHeader :: Maybe String } -> Aff ApiResponse
handleAuthMe env { cookieHeader } =
  lookupActiveSession env cookieHeader >>= case _ of
    Nothing ->
      pure $ noStore $ jsonResponse StatusOK
        { ok: true
        , authenticated: false
        , email: Nothing :: Maybe String
        , isAdmin: false
        , orders: [] :: Array SerializedOrderWithToken
        , legacyOrders: [] :: Array SerializedLegacyOrder
        }
    Just session -> do
      orders <- env.queries.listOrdersByCustomerEmail session.email
      legacyOrders <- env.queries.listLegacyOrdersByCustomerEmail session.email
      pure $ noStore $ jsonResponse StatusOK
        { ok: true
        , authenticated: true
        , email: Just session.email
        , isAdmin: session.isAdmin
        , orders: map serializeOrderWithToken orders
        , legacyOrders: map
            ( \lo ->
                { id: lo.id
                , orderNumber: lo.orderNumber
                , status: lo.status
                , totalTetri: lo.totalTetri
                , currency: lo.currency
                , itemsJson: lo.itemsJson
                , createdAt: Time.toEpochMs lo.createdAt
                }
            )
            legacyOrders
        }

-- | `GET /api/admin/orders`
handleAdminOrdersList
  :: ShopApiEnv
  -> { limit :: Int, state :: Maybe String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminOrdersList env { limit, state, cookieHeader, authHeader } =
  withAdminGuard env { cookieHeader, authHeader } do
    orders <- env.queries.listAdminOrders { limit, state }
    pure $ noStore $ jsonResponse StatusOK
      { ok: true
      , orders: map serializeOrderWithToken orders
      }

-- | `GET /api/admin/products`
handleAdminProductsList
  :: ShopApiEnv
  -> { limit :: Int, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminProductsList env { limit, cookieHeader, authHeader } =
  withAdminGuard env { cookieHeader, authHeader } do
    products <- env.queries.listAdminActiveProducts { limit }
    pure $ noStore $ jsonResponse StatusOK
      { ok: true
      , products
      }

-- | Runs the periodic shop maintenance tick inline (for `/api/cron`) and prunes expired
-- | sessions and out-of-window login codes best-effort.
handleShopCronTick :: ShopApiEnv -> Aff CronSummary
handleShopCronTick env = do
  summary <- runCronTick env.services
  now <- env.services.clock.now
  void (attempt (env.queries.pruneExpiredAuth now))
  pure summary

-- | `POST /api/admin/orders/$id/ready`
-- | Transitions `Paid -> Ready` and enqueues `OrderReadyEmail` in one atomic batch, then
-- | flushes the outbox once post-response via `waitUntil` (non-blocking and single-attempt).
handleAdminOrderReady
  :: ShopApiEnv
  -> { orderId :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminOrderReady env { orderId, cookieHeader, authHeader } =
  withAdminGuard env { cookieHeader, authHeader } do
    outboxId <- env.services.ids.newOutboxId
    now <- env.services.clock.now
    result <- env.services.db.adminMarkReady { orderId, outboxId, now }
    case result of
      Right order -> do
        liftEffect $ env.scheduleWaitUntil (void (attempt (flushOutbox env.services)))
        pure $ noStore $ jsonResponse StatusOK
          { ok: true
          , order: serializeOrder order
          }
      Left err ->
        pure $ noStore (adminErrorResponse err)

-- | `POST /api/admin/orders/$id/pickup`
handleAdminOrderPickup
  :: ShopApiEnv
  -> { orderId :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminOrderPickup env { orderId, cookieHeader, authHeader } =
  withAdminGuard env { cookieHeader, authHeader } do
    result <- adminMarkPickedUp env.services orderId
    pure $ noStore case result of
      Right order ->
        jsonResponse StatusOK { ok: true, order: serializeOrder order }
      Left err ->
        adminErrorResponse err

type RawAdminCancelBody =
  { restock :: Boolean
  }

-- | `POST /api/admin/orders/$id/cancel`
handleAdminOrderCancel
  :: ShopApiEnv
  -> { orderId :: String, rawBody :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminOrderCancel env { orderId, rawBody, cookieHeader, authHeader } =
  withAdminGuard env { cookieHeader, authHeader } do
    case JSON.readJSON rawBody of
      Left _ ->
        pure $ noStore $ jsonResponse StatusBadRequest { ok: false, error: "invalid_json" }
      Right (raw :: RawAdminCancelBody) -> do
        result <- adminCancel env.services { orderId, restock: raw.restock }
        pure $ noStore case result of
          Right order ->
            jsonResponse StatusOK { ok: true, order: serializeOrder order }
          Left err ->
            adminErrorResponse err

type RawSoldInShopBody =
  { quantity :: Int
  }

-- | `POST /api/admin/products/$id/sold-in-shop`
handleAdminProductSoldInShop
  :: ShopApiEnv
  -> { productId :: String, rawBody :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminProductSoldInShop env { productId, rawBody, cookieHeader, authHeader } =
  withAdminGuard env { cookieHeader, authHeader } do
    case JSON.readJSON rawBody of
      Left _ ->
        pure $ noStore $ jsonResponse StatusBadRequest { ok: false, error: "invalid_json" }
      Right (raw :: RawSoldInShopBody) -> do
        result <- adminSoldInShop env.services { productId, quantity: raw.quantity }
        pure $ noStore case result of
          Right (SoldInShopRecorded r) ->
            jsonResponse StatusOK
              { ok: true
              , result: "recorded"
              , warning: false
              , productId: r.productId
              , remainingStock: r.remainingStock
              , activeOnlineReservations: r.activeOnlineReservations
              }
          Right (SoldInShopWarnOnlineReservation r) ->
            jsonResponse StatusOK
              { ok: true
              , result: "warn_online_reservation"
              , warning: true
              , productId: r.productId
              , availableStock: r.availableStock
              , reservedOnline: r.reservedOnline
              }
          Left err ->
            adminErrorResponse err

-- | `GET /api/admin/alerts`
handleAdminAlerts
  :: ShopApiEnv
  -> { cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminAlerts env { cookieHeader, authHeader } =
  withAdminGuard env { cookieHeader, authHeader } do
    now <- env.services.clock.now
    overview <- env.queries.listAdminAlertsOverview now
    pure $ noStore $ jsonResponse StatusOK
      { ok: true
      , alerts: map serializeAlert overview.alerts
      , failedOutbox: map serializeOutboxItem overview.failedOutbox
      , stuckOrders: map serializeOrder overview.stuckOrders
      }

authorizeAdminRequest
  :: ShopApiEnv
  -> { cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff (Either ApiResponse Unit)
authorizeAdminRequest env { cookieHeader, authHeader } = do
  bearerOk <- isValidAdminBearer env authHeader
  if bearerOk then
    pure (Right unit)
  else do
    mSession <- lookupActiveSession env cookieHeader
    pure case mSession of
      Just session | session.isAdmin -> Right unit
      Just _ ->
        Left $ noStore $ jsonResponse StatusForbidden { ok: false, error: "forbidden" }
      Nothing ->
        Left $ noStore $ jsonResponse StatusUnauthorized { ok: false, error: "unauthorized" }

withAdminGuard
  :: ShopApiEnv
  -> { cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
  -> Aff ApiResponse
withAdminGuard env creds action =
  authorizeAdminRequest env creds >>= case _ of
    Left errRes -> pure errRes
    Right _ -> action

isValidAdminBearer :: ShopApiEnv -> Maybe String -> Aff Boolean
isValidAdminBearer env mAuth = case env.adminBearerSecret of
  Just secret | String.trim secret /= "" -> verifyBearerSecret secret mAuth
  _ -> pure false

lookupActiveSession
  :: ShopApiEnv
  -> Maybe String
  -> Aff (Maybe { id :: String, email :: String, isAdmin :: Boolean, expiresAt :: Time.Timestamp })
lookupActiveSession env cookieHeader = case lookupCookie sessionCookieName cookieHeader of
  Nothing -> pure Nothing
  Just token -> do
    now <- env.services.clock.now
    tokenHash <- hashSecretToken token
    env.queries.findSessionByTokenHash { tokenHash, now }

adminErrorResponse :: AdminError -> ApiResponse
adminErrorResponse = case _ of
  AdminOrderNotFound ->
    jsonResponse StatusNotFound { ok: false, error: "order_not_found" }
  AdminProductNotFound ->
    jsonResponse StatusNotFound { ok: false, error: "product_not_found" }
  AdminInvalidOrderState state ->
    jsonResponse StatusConflict
      { ok: false
      , error: "invalid_order_state"
      , state: orderStateCode state
      }
  AdminInvalidQuantity ->
    jsonResponse StatusBadRequest { ok: false, error: "invalid_quantity" }
  AdminInsufficientStock r ->
    jsonResponse StatusConflict
      { ok: false
      , error: "insufficient_stock"
      , productId: r.productId
      , requested: r.requested
      , available: r.available
      }

parseOptionalLanguage :: Maybe String -> Either { code :: String, message :: String } Language
parseOptionalLanguage mLang = case mLang of
  Nothing -> Right Ka
  Just raw -> case parseLanguageCode (String.toLower (String.trim raw)) of
    Just lang -> Right lang
    Nothing -> Left { code: "invalid_language", message: "Supported languages are \"ka\" and \"en\"" }

orderStateCode :: OrderState -> String
orderStateCode = case _ of
  Unpaid AwaitingBankOrder -> "awaiting_bank_order"
  Unpaid (AwaitingPayment _) -> "awaiting_payment"
  Paid -> "paid"
  Ready -> "ready"
  PickedUp -> "picked_up"
  Rejected -> "rejected"
  OrderRefund { state: RefundWanted } -> "refund_wanted"
  OrderRefund { state: RefundRequested } -> "refund_requested"
  OrderRefund { state: RefundDone } -> "refund_done"
  OrderRefund { state: RefundRefused } -> "refund_refused"

refundReasonCode :: OrderState -> Maybe String
refundReasonCode = case _ of
  OrderRefund { reason: LatePaymentOutOfStock } -> Just "late_payment_out_of_stock"
  OrderRefund { reason: AdminCancelled { restock: true } } -> Just "admin_cancelled_restocked"
  OrderRefund { reason: AdminCancelled { restock: false } } -> Just "admin_cancelled_no_restock"
  _ -> Nothing

reconcileStatusCode :: ReconcileResult -> String
reconcileStatusCode = case _ of
  ReconcileNotFound -> "not_found"
  ReconcileIgnored -> "ignored"
  ReconcileBankUnavailable _ -> "bank_unavailable"
  ReconcileUnchanged _ -> "unchanged"
  ReconcilePaid _ -> "paid"
  ReconcileRejected _ -> "rejected"
  ReconcileLatePaymentRefundWanted _ -> "late_payment_refund_wanted"
  ReconcileAmountMismatch _ -> "amount_mismatch"

outboxKindCode :: OrderEmailKind -> String
outboxKindCode = case _ of
  OrderConfirmedEmail -> "order_confirmed"
  OrderReadyEmail -> "order_ready"
  OrderRefundedEmail -> "order_refunded"

outboxStateCode :: OutboxState -> String
outboxStateCode = case _ of
  OutboxPending -> "pending"
  OutboxClaimed _ -> "claimed"
  OutboxSent -> "sent"
  OutboxFailed -> "failed"

alertSendStateCode :: AlertSendState -> String
alertSendStateCode = case _ of
  AlertPending -> "pending"
  AlertClaimed _ -> "claimed"
  AlertSent -> "sent"

serializeOrder
  :: OrderRecord
  -> { id :: String
     , orderNumber :: String
     , customerEmail :: String
     , language :: String
     , fulfilment :: String
     , totalTetri :: Int
     , totalGel :: String
     , state :: String
     , refundReason :: Maybe String
     , paymentUrl :: Maybe String
     , lines :: Array { productId :: String, unitPriceTetri :: Int, quantity :: Int }
     , createdAt :: Number
     }
serializeOrder order =
  { id: order.id
  , orderNumber: order.orderNumber
  , customerEmail: order.customerEmail
  , language: languageCode order.language
  , fulfilment: fulfilmentCode order.fulfilment
  , totalTetri: Money.toTetri order.total
  , totalGel: Money.formatGel order.total
  , state: orderStateCode order.state
  , refundReason: refundReasonCode order.state
  , paymentUrl: if isUnpaid order.state then order.paymentUrl else Nothing
  , lines: map
      ( \line ->
          { productId: line.productId
          , unitPriceTetri: Money.toTetri line.unitPrice
          , quantity: line.quantity
          }
      )
      order.lines
  , createdAt: Time.toEpochMs order.createdAt
  }

serializeOrderWithToken
  :: OrderRecord
  -> { id :: String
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
     , lines :: Array { productId :: String, unitPriceTetri :: Int, quantity :: Int }
     , createdAt :: Number
     }
serializeOrderWithToken order =
  { id: order.id
  , orderNumber: order.orderNumber
  , accessToken: order.accessToken
  , customerEmail: order.customerEmail
  , language: languageCode order.language
  , fulfilment: fulfilmentCode order.fulfilment
  , totalTetri: Money.toTetri order.total
  , totalGel: Money.formatGel order.total
  , state: orderStateCode order.state
  , refundReason: refundReasonCode order.state
  , paymentUrl: if isUnpaid order.state then order.paymentUrl else Nothing
  , lines: map
      ( \line ->
          { productId: line.productId
          , unitPriceTetri: Money.toTetri line.unitPrice
          , quantity: line.quantity
          }
      )
      order.lines
  , createdAt: Time.toEpochMs order.createdAt
  }

serializeAlert
  :: AlertRecord
  -> { orderId :: String
     , orderNumber :: String
     , kind :: String
     , sendState :: String
     , createdAt :: Number
     }
serializeAlert alert =
  { orderId: alert.orderId
  , orderNumber: alert.orderNumber
  , kind: alertKindCode alert.kind
  , sendState: alertSendStateCode alert.sendState
  , createdAt: Time.toEpochMs alert.createdAt
  }

serializeOutboxItem
  :: OutboxItem
  -> { id :: String
     , orderId :: String
     , orderNumber :: String
     , recipient :: String
     , language :: String
     , kind :: String
     , state :: String
     , attempts :: Int
     , createdAt :: Number
     }
serializeOutboxItem item =
  { id: item.id
  , orderId: item.orderId
  , orderNumber: item.orderNumber
  , recipient: item.recipient
  , language: languageCode item.language
  , kind: outboxKindCode item.kind
  , state: outboxStateCode item.entry.state
  , attempts: item.entry.attempts
  , createdAt: Time.toEpochMs item.createdAt
  }
