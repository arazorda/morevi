-- | Resend-compatible email client and bilingual template entry points for Morevi.
module Mail
  ( MailClient
  , module Mail.Templates
  , module Mail.Types
  , newClient
  , sendEmail
  , sendLoginCode
  , sendTemplate
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Mail.Server (HttpOutcome(..))
import Mail.Server as Server
import Mail.Templates
  ( EmailTemplate(..)
  , LoginCodeEmail
  , OrderConfirmedEmailData
  , OrderItemSummary
  , OrderReadyEmailData
  , OrderRefundedEmailData
  , RenderedEmail
  , ShopAlertEmailData
  , defaultPickupNote
  , escapeHtml
  , renderEmail
  , renderLoginCode
  , renderOrderConfirmed
  , renderOrderReady
  , renderOrderRefunded
  , renderShopAlert
  , safeHref
  )
import Mail.Types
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
  )
import Morevi.Language (Language)

newtype MailClient = MailClient Config

newClient :: Config -> MailClient
newClient = MailClient

-- | Sends an email via `POST /emails`, forwarding `Idempotency-Key` when supplied (for outbox
-- | deduplication) and classifying failures into `RetryableFailure` vs `PermanentRejection`.
sendEmail :: MailClient -> SendRequest -> Aff (Either MailError SendResult)
sendEmail (MailClient config) req = case validateSendRequest config req of
  Left err -> pure (Left err)
  Right _ -> do
    let encodedBody = encodeSendRequest { from: config.from, replyTo: config.replyTo } req
    outcome <- Server.postEmail
      { apiBaseUrl: config.apiBaseUrl
      , apiKey: config.apiKey
      , idempotencyKey: req.idempotencyKey
      , body: encodedBody
      , timeoutMs: config.timeoutMs
      }
    pure case outcome of
      HttpTimeout ->
        Left
          ( RetryableFailure
              { reason: Timeout
              , retryAfterSeconds: Nothing
              , message: "Mail send request timed out"
              }
          )
      HttpNetworkError detail ->
        Left
          ( RetryableFailure
              { reason: NetworkError detail
              , retryAfterSeconds: Nothing
              , message: "Mail send network error: " <> detail
              }
          )
      HttpResponse { status, body, retryAfter }
        | status >= 200 && status < 300 ->
            case decodeSendResult body of
              Right result -> Right result
              Left err ->
                Left
                  ( RetryableFailure
                      { reason: InvalidResponse err
                      , retryAfterSeconds: Nothing
                      , message: "Mail provider returned undecodable 2xx response: " <> err
                      }
                  )
        | otherwise -> Left (classifySendStatus status retryAfter body)

-- | Renders a bilingual `EmailTemplate` and sends it via `sendEmail`.
sendTemplate
  :: MailClient
  -> { to :: String
     , replyTo :: Maybe String
     , idempotencyKey :: Maybe String
     , template :: EmailTemplate
     }
  -> Aff (Either MailError SendResult)
sendTemplate client { to, replyTo, idempotencyKey, template } =
  let
    rendered = renderEmail template
  in
    sendEmail client
      { to
      , subject: rendered.subject
      , html: rendered.html
      , text: rendered.text
      , replyTo
      , idempotencyKey
      }

-- | Sends a login OTP code directly (never via the outbox, so no `Idempotency-Key` is attached).
sendLoginCode
  :: MailClient
  -> { to :: String
     , language :: Language
     , code :: String
     }
  -> Aff (Either MailError SendResult)
sendLoginCode client { to, language, code } =
  sendTemplate client
    { to
    , replyTo: Nothing
    , idempotencyKey: Nothing
    , template: LoginCode { language, code }
    }
