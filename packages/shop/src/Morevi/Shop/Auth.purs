-- | Passwordless email login code workflows: database-enforced per-email rate limiting,
-- | hashed storage, direct email delivery (never via outbox), 10-minute expiry, 5-attempt
-- | limit, and single-use verification.
module Morevi.Shop.Auth
  ( normalizeEmail
  , requestLoginCode
  , verifyLoginCode
  ) where

import Prelude

import Data.Either (Either(..))
import Data.String as String
import Effect.Aff (Aff)
import Morevi.Language (Language)
import Morevi.Shop.Types
  ( AuthError(..)
  , LoginCodeCreateError(..)
  , LoginCodeVerifyResult(..)
  , Services
  , loginCodeRateLimitWindow
  )
import Morevi.Time (Timestamp(..))
import Morevi.Time as Time

normalizeEmail :: String -> String
normalizeEmail = String.toLower <<< String.trim

-- | Issues a login code if under the DB per-email rate limit, stores only its hash, and
-- | sends it directly via `mail.sendDirectLoginCode` (never through the outbox).
requestLoginCode
  :: Services
  -> { email :: String, language :: Language }
  -> Aff (Either AuthError Unit)
requestLoginCode services { email: rawEmail, language } = do
  let email = normalizeEmail rawEmail
  if String.null email then
    pure (Left AuthInvalidEmail)
  else do
    now <- services.clock.now
    codeId <- services.ids.newLoginCodeId
    code <- services.ids.newLoginCode
    let
      codeHash = services.ids.hashLoginCode code
      expiresAt = Time.otpExpiresAt now
      rateLimitWindowStart = Timestamp (Time.toEpochMs now - Time.toMilliseconds loginCodeRateLimitWindow)
    services.db.createLoginCode
      { id: codeId
      , email
      , codeHash
      , createdAt: now
      , expiresAt
      , rateLimitWindowStart
      }
      >>= case _ of
        Left LoginCodeRateLimited ->
          pure (Left AuthRateLimited)
        Right _ ->
          services.mail.sendDirectLoginCode { recipient: email, language, code } >>= case _ of
            Left msg -> pure (Left (AuthDeliveryFailed msg))
            Right _ -> pure (Right unit)

-- | Verifies a login code atomically against 10-minute expiry, max 5 attempts, and
-- | single-use consumption.
verifyLoginCode
  :: Services
  -> { email :: String, code :: String }
  -> Aff (Either AuthError String)
verifyLoginCode services { email: rawEmail, code } = do
  let email = normalizeEmail rawEmail
  if String.null email then
    pure (Left AuthInvalidEmail)
  else do
    now <- services.clock.now
    let codeHash = services.ids.hashLoginCode (String.trim code)
    services.db.verifyLoginCode { email, codeHash, now } >>= case _ of
      LoginCodeVerified verifiedEmail -> pure (Right verifiedEmail)
      LoginCodeNotFound -> pure (Left AuthCodeNotFound)
      LoginCodeAlreadyUsed -> pure (Left AuthCodeAlreadyUsed)
      LoginCodeExpired -> pure (Left AuthCodeExpired)
      LoginCodeTooManyAttempts -> pure (Left AuthTooManyAttempts)
      LoginCodeMismatch -> pure (Left AuthInvalidCode)
