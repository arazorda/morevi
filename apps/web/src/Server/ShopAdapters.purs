-- | Production service adapters bridging `Bank`, `Mail`, `Server.Cache`, `Server.Crypto`,
-- | `Server.NodeCrypto`, and the system UTC clock to `Morevi.Shop.Types` service records.
module Server.ShopAdapters
  ( BankAdapterConfig
  , MailAdapterConfig
  , bankServiceFromClient
  , mailServiceFromClient
  , liveClockService
  , liveIdService
  , liveCacheService
  , hashSecretToken
  , newBrowserId
  , newSessionId
  , newSessionToken
  , alertKindCode
  ) where

import Prelude

import Bank as Bank
import Control.Parallel (parOneOf)
import Data.Array as Array
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (traverse)
import Effect.Aff (Aff, delay, message, try)
import Effect.Class (liftEffect)
import Effect.Now as Now
import Fetch (fetch)
import Mail as Mail
import Morevi.Language (Bilingual, Language(..))
import Morevi.Language as Language
import Morevi.Money (Money(..))
import Morevi.Money as Money
import Morevi.Order (AlertKind(..), OrderEmailKind(..))
import Morevi.Shop.Types
  ( BankCreateFailure(..)
  , BankReceiptStatus(..)
  , BankRefundFailure(..)
  , BankService
  , BankStatusFailure(..)
  , CacheService
  , ClockService
  , IdService
  , MailService
  , ShopAlertNotification
  )
import Morevi.Time (Timestamp(..))
import Server.Cache (invalidateCacheTagsAff)
import Server.Crypto (randomHex, randomIntBelow, sha256Utf8Hex)
import Server.ShopQueries (OrderEmailContext)
import Yoga.JSON as JSON

type BankAdapterConfig =
  { client :: Bank.BankClient
  , shopBaseUrl :: String
  , callbackUrl :: String
  , redirectUrls :: Maybe Bank.RedirectUrls
  , ttlMinutes :: Maybe Int
  }

-- | Adapts `Bank.BankClient` to `Morevi.Shop.Types.BankService`.
bankServiceFromClient :: BankAdapterConfig -> BankService
bankServiceFromClient config =
  { createOrder: \input -> do
      let
        orderReturnUrls = buildReturnUrls config input.language input.accessToken

        req :: Bank.CreateOrderRequest
        req =
          { idempotencyKey: input.idempotencyKey
          , language: toBankLanguage input.language
          , externalOrderId: input.externalOrderId
          , ttlMinutes: fromMaybe 15 config.ttlMinutes
          , callbackUrl: config.callbackUrl
          , redirectUrls: orderReturnUrls
          , totalAmount: Bank.Tetri (Money.toTetri input.total)
          , basket: map toBasketItem input.lines
          }
      Bank.createOrder config.client req <#> case _ of
        Right created ->
          Right
            { bankOrderId: created.orderId
            , paymentUrl: created.redirectUrl
            }
        Left (Bank.DefinitiveRefusal r) ->
          Left (BankCreateDefinitiveRefusal (fromMaybe 400 r.status) r.message)
        Left (Bank.TransientOrInFlight r) ->
          Left (BankCreateTransientError r.message)

  , getOrderStatus: \bankOrderId ->
      Bank.getReceipt config.client bankOrderId <#> case _ of
        Left (Bank.ReceiptNotFound _) ->
          Left BankStatusNotFound
        Left (Bank.ReceiptTransient r) ->
          Left (BankStatusTransientError r.message)
        Left (Bank.ReceiptDecodeError msg) ->
          Left (BankStatusTransientError msg)
        Right receipt ->
          mapReceiptStatus receipt

  , requestRefund: \{ bankOrderId, idempotencyKey } ->
      Bank.refund config.client { orderId: bankOrderId, idempotencyKey } <#> case _ of
        Right _ ->
          Right unit
        Left (Bank.RefundRefused r) ->
          Left (BankRefundRefused r.message)
        Left (Bank.RefundTransient r) ->
          Left (BankRefundTransientError r.message)
  }
  where
  toBankLanguage :: Language -> Bank.Language
  toBankLanguage = case _ of
    Ka -> Bank.Ka
    En -> Bank.En

  toBasketItem line =
    { productId: line.productId
    , quantity: line.quantity
    , unitPrice: Bank.Tetri (Money.toTetri line.unitPrice)
    , description: Nothing
    }

  mapReceiptStatus :: Bank.Receipt -> Either BankStatusFailure BankReceiptStatus
  mapReceiptStatus receipt = case receipt.status of
    Bank.Completed ->
      let
        Bank.Tetri amountTetri = fromMaybe receipt.requestAmount receipt.transferAmount
        -- Convert via `Morevi.Money.fromTetri`; if the bank reported an amount outside
        -- `[0, Morevi.Money.maxTetri]`, preserve the exact raw tetri WITHOUT clamping so
        -- `Morevi.Order.verifyPayment` detects the mismatch and latches `AmountMismatchAlert`.
        reportedAmount = case Money.fromTetri amountTetri of
          Just validMoney -> validMoney
          Nothing -> Money amountTetri
      in
        Right (ReceiptPaid { amount: reportedAmount, currency: receipt.currency })
    Bank.Rejected -> Right ReceiptRejected
    Bank.RefundRequested -> Right ReceiptRefundRequested
    Bank.Refunded -> Right ReceiptRefunded
    Bank.RefundedPartially -> Left (BankStatusTransientError "Unexpected partial refund status from BOG")
    Bank.OrderRefundRefused -> Right ReceiptRefundRefused
    Bank.Created -> Right ReceiptPending
    Bank.Processing -> Right ReceiptPending
    Bank.UnknownStatus raw -> case String.toLower (String.trim raw) of
      "auth_requested" -> Right ReceiptPending
      "partial_completed" -> Right ReceiptPending
      "refund_requested_partial" -> Right ReceiptRefundRequested
      "refunded_partial" -> Left (BankStatusTransientError "Unexpected partial refund status from BOG")
      other -> Left (BankStatusTransientError ("Unknown BOG receipt status: " <> other))

  buildReturnUrls :: BankAdapterConfig -> Language -> String -> Bank.RedirectUrls
  buildReturnUrls cfg lang accessToken = case cfg.redirectUrls of
    Just custom ->
      { success: appendTokenQuery custom.success accessToken
      , fail: appendTokenQuery custom.fail accessToken
      }
    Nothing ->
      let
        base = stripTrailingSlash cfg.shopBaseUrl <> Language.pathPrefix lang <> "/orders/" <> accessToken
      in
        { success: base <> "?reconcile=1&status=success"
        , fail: base <> "?reconcile=1&status=fail"
        }

  appendTokenQuery :: String -> String -> String
  appendTokenQuery url token =
    let
      sep = if String.contains (String.Pattern "?") url then "&" else "?"
    in
      url <> sep <> "token=" <> token <> "&reconcile=1"

type MailAdapterConfig =
  { client :: Mail.MailClient
  , shopBaseUrl :: String
  , shopAlertEmails :: Array String
  , alertWebhookUrl :: Maybe String
  , pickupNote :: Maybe (Bilingual String)
  , findOrderEmailContext :: String -> Aff (Maybe OrderEmailContext)
  }

-- | Adapts `Mail.MailClient` + optional non-email alert webhook URL to `Morevi.Shop.Types.MailService`.
mailServiceFromClient :: MailAdapterConfig -> MailService
mailServiceFromClient config =
  { sendOrderEmail: \email -> do
      let
        orderUrl =
          stripTrailingSlash config.shopBaseUrl
            <> Language.pathPrefix email.language
            <> "/orders/"
            <> email.accessToken
      templateResult <- case email.kind of
        OrderConfirmedEmail ->
          config.findOrderEmailContext email.orderId <#> case _ of
            Nothing ->
              Left ("Order email context not found for order " <> email.orderId)
            Just ctx ->
              Right
                ( Mail.OrderConfirmed
                    { language: email.language
                    , orderNumber: email.orderNumber
                    , items: ctx.items
                    , total: ctx.total
                    , orderUrl
                    , pickupNote: config.pickupNote
                    }
                )
        OrderReadyEmail ->
          pure
            ( Right
                ( Mail.OrderReady
                    { language: email.language
                    , orderNumber: email.orderNumber
                    , orderUrl
                    , pickupNote: config.pickupNote
                    }
                )
            )
        OrderRefundedEmail ->
          config.findOrderEmailContext email.orderId <#> case _ of
            Nothing ->
              Left ("Order email context not found for order " <> email.orderId)
            Just ctx ->
              Right
                ( Mail.OrderRefunded
                    { language: email.language
                    , orderNumber: email.orderNumber
                    , amount: ctx.total
                    , orderUrl
                    }
                )
      case templateResult of
        Left err -> pure (Left err)
        Right template ->
          Mail.sendTemplate config.client
            { to: email.recipient
            , replyTo: Nothing
            , idempotencyKey: Just email.outboxId
            , template
            }
            <#> case _ of
              Right _ -> Right unit
              Left err -> Left (mailErrorMessage err)

  , sendDirectLoginCode: \msg ->
      Mail.sendLoginCode config.client
        { to: msg.recipient
        , language: msg.language
        , code: msg.code
        }
        <#> case _ of
          Right _ -> Right unit
          Left err -> Left (mailErrorMessage err)

  , sendShopAlert: \alert -> do
      let
        recipients = Array.filter (_ /= "") (map String.trim config.shopAlertEmails)
        mWebhook = config.alertWebhookUrl >>= \u ->
          let
            trimmed = String.trim u
          in
            if trimmed == "" then Nothing else Just trimmed
      if Array.null recipients && mWebhook == Nothing then
        pure (Left "No shop alert channels configured")
      else do
        let detail = alertDetailMessage alert
        emailOutcomes <- traverse (sendAlertEmail alert detail) recipients
        webhookOutcomes <- case mWebhook of
          Nothing -> pure []
          Just url -> map pure (postAlertWebhook url alert detail)
        let
          allOutcomes = emailOutcomes <> webhookOutcomes
          anySucceeded = Array.any isRight allOutcomes
          errors = Array.mapMaybe leftToMaybe allOutcomes
        if anySucceeded then
          pure (Right unit)
        else
          pure (Left (String.joinWith "; " errors))
  }
  where
  sendAlertEmail :: ShopAlertNotification -> String -> String -> Aff (Either String Unit)
  sendAlertEmail alert detail recipient =
    Mail.sendTemplate config.client
      { to: recipient
      , replyTo: Nothing
      , idempotencyKey: Just ("alert:" <> alert.orderId <> ":" <> alertKindCode alert.kind <> ":" <> recipient)
      , template: Mail.ShopAlert
          { language: En
          , kind: alert.kind
          , orderNumber: Just alert.orderNumber
          , detail
          }
      }
      <#> case _ of
        Right _ -> Right unit
        Left err -> Left ("email(" <> recipient <> "): " <> mailErrorMessage err)

  postAlertWebhook :: String -> ShopAlertNotification -> String -> Aff (Either String Unit)
  postAlertWebhook url alert detail = do
    let
      payload = JSON.writeJSON
        { event: "shop_alert"
        , kind: alertKindCode alert.kind
        , orderId: alert.orderId
        , orderNumber: alert.orderNumber
        , text: "[Morevi Alert] " <> detail
        }
    outcome <- parOneOf
      [ Just <$> try do
          res <- fetch url
            { method: POST
            , headers:
                { "Content-Type": "application/json"
                , "Accept": "application/json"
                }
            , body: payload
            }
          body <- res.text
          pure { status: res.status, body }
      , Nothing <$ delay (Milliseconds 5000.0)
      ]
    pure case outcome of
      Nothing -> Left "webhook: timed out"
      Just (Left err) -> Left ("webhook: " <> message err)
      Just (Right { status, body })
        | status >= 200 && status < 300 -> Right unit
        | otherwise -> Left ("webhook: HTTP " <> show status <> " " <> body)

  isRight = case _ of
    Right _ -> true
    Left _ -> false

  leftToMaybe = case _ of
    Left e -> Just e
    Right _ -> Nothing

-- | Real UTC epoch millisecond clock service.
liveClockService :: ClockService
liveClockService =
  { now: liftEffect (Timestamp <<< unwrap <<< unInstant <$> Now.now)
  }

-- | Production CSPRNG ID and token service backed by WebCrypto CSPRNG + synchronous pure SHA-256.
liveIdService :: IdService
liveIdService =
  { newOrderId: map ("ord_" <> _) (randomHex 16)
  , newOrderNumber: generateOrderNumber
  , newAccessToken: randomHex 32
  , newIdempotencyKey: generateUuidStyleKey
  , newOutboxId: map ("obx_" <> _) (randomHex 16)
  , newLoginCodeId: map ("otp_" <> _) (randomHex 16)
  , newLoginCode: generateSixDigitCode
  , hashLoginCode: sha256Utf8Hex
  }

-- | SHA-256 hex digest for session tokens (mirrors `hashLoginCode`, backed by OpenSSL `node:crypto`).
hashSecretToken :: String -> Aff String
hashSecretToken = sha256Utf8Hex

-- | Mint a CSPRNG browser identity token for `morevi_browser_id`.
newBrowserId :: Aff String
newBrowserId = map ("brw_" <> _) (randomHex 16)

-- | Mint a CSPRNG session record ID.
newSessionId :: Aff String
newSessionId = map ("ses_" <> _) (randomHex 16)

-- | Mint a 256-bit CSPRNG opaque session token (only its SHA-256 hash is stored in the DB).
newSessionToken :: Aff String
newSessionToken = randomHex 32

-- | Wraps `Server.Cache.invalidateCacheTagsAff`, invalidating `catalogue` plus `product:<id>`
-- | for every affected product ID.
liveCacheService :: CacheService
liveCacheService =
  { invalidateProducts: \productIds -> do
      let tags = [ "catalogue" ] <> map (\pid -> "product:" <> pid) (Array.nub productIds)
      void (invalidateCacheTagsAff tags)
  }

-- | Generates a short readable order number like `MRV-7K4P9M2X` (12 chars, well under BOG's
-- | 25-character display limit) using unambiguous uppercase alphanumeric characters.
generateOrderNumber :: Aff String
generateOrderNumber = do
  chars <- traverse (\_ -> pickAlphabetChar) (Array.range 1 8)
  pure ("MRV-" <> CodeUnits.fromCharArray chars)
  where
  alphabet :: Array Char
  alphabet = CodeUnits.toCharArray "23456789ABCDEFGHJKLMNPQRSTUVWXYZ"

  pickAlphabetChar = do
    idx <- randomIntBelow (Array.length alphabet)
    pure (fromMaybe 'X' (Array.index alphabet idx))

-- | Generates a 6-digit numeric CSPRNG login code (`"000000"`–`"999999"`).
generateSixDigitCode :: Aff String
generateSixDigitCode = do
  n <- randomIntBelow 1000000
  let raw = show n
  let padLen = max 0 (6 - CodeUnits.length raw)
  pure (CodeUnits.fromCharArray (Array.replicate padLen '0') <> raw)

-- | Generates a 32-hex-digit CSPRNG idempotency key formatted as `8-4-4-4-12` (UUID-shaped).
generateUuidStyleKey :: Aff String
generateUuidStyleKey = do
  hex <- randomHex 16
  pure
    ( CodeUnits.slice 0 8 hex
        <> "-"
        <> CodeUnits.slice 8 12 hex
        <> "-"
        <> CodeUnits.slice 12 16 hex
        <> "-"
        <> CodeUnits.slice 16 20 hex
        <> "-"
        <> CodeUnits.slice 20 32 hex
    )

alertKindCode :: AlertKind -> String
alertKindCode = case _ of
  RefundRefusedAlert -> "refund_refused"
  EmailFailedAlert -> "email_failed"
  AmountMismatchAlert -> "amount_mismatch"
  BankWaitTooLongAlert -> "bank_wait_too_long"

alertDetailMessage :: ShopAlertNotification -> String
alertDetailMessage alert = case alert.kind of
  RefundRefusedAlert ->
    "Refund refused by Bank of Georgia for order " <> alert.orderNumber <> " (" <> alert.orderId <> ")"
  EmailFailedAlert ->
    "Customer email permanently failed after max retries for order " <> alert.orderNumber <> " (" <> alert.orderId <> ")"
  AmountMismatchAlert ->
    "Payment amount or currency mismatch detected for order " <> alert.orderNumber <> " (" <> alert.orderId <> ")"
  BankWaitTooLongAlert ->
    "Order " <> alert.orderNumber <> " (" <> alert.orderId <> ") has been waiting on Bank of Georgia for over 1 hour"

mailErrorMessage :: Mail.MailError -> String
mailErrorMessage = case _ of
  Mail.RetryableFailure r -> r.message
  Mail.PermanentRejection r -> r.message

stripTrailingSlash :: String -> String
stripTrailingSlash url =
  let
    len = CodeUnits.length url
  in
    if len > 0 && CodeUnits.drop (len - 1) url == "/" then
      stripTrailingSlash (CodeUnits.take (len - 1) url)
    else
      url
