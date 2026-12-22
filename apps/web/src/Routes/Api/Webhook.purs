-- | Raw-body webhook API route (`/api/webhook`).
-- | Reads exact raw request bytes without JSON parsing so HMAC/RSA signature checks
-- | see byte-for-byte identical input to what Bank of Georgia signed.
module Routes.Api.Webhook (apiRoute) where

import Prelude

import Data.ArrayBuffer.Typed (byteLength)
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.Crypto (constantTimeEquals, hmacSha256Hex, sha256Hex)
import TanStack.Start
  ( CompiledApiRouteSpec
  , HttpStatus(..)
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  , getServerEnv
  , jsonResponse
  , readApiRequestBytes
  , withResponseHeader
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiWebhook defaultApiRoute
  { post = Just \{ request } -> do
      rawBytes <- readApiRequestBytes request
      let len = byteLength rawBytes
      digestHex <- liftAff (sha256Hex rawBytes)
      mSecret <- getServerEnv "WEBHOOK_SECRET"
      case mSecret of
        Just secret | secret /= "" -> do
          let mSig = apiRequestHeader "x-webhook-signature" request
          expected <- liftAff (hmacSha256Hex secret rawBytes)
          verified <- case mSig of
            Just provided -> liftAff (constantTimeEquals expected provided)
            Nothing -> pure false
          if verified then
            pure
              $ withResponseHeader "cache-control" "no-store"
              $ jsonResponse StatusAccepted
                  { ok: true
                  , byteLength: len
                  , sha256: digestHex
                  , signatureVerified: true
                  }
          else
            pure
              $ withResponseHeader "cache-control" "no-store"
              $ jsonResponse StatusUnauthorized
                  { ok: false
                  , byteLength: len
                  , sha256: digestHex
                  , signatureVerified: false
                  }
        _ ->
          pure
            $ withResponseHeader "cache-control" "no-store"
            $ jsonResponse StatusAccepted
                { ok: true
                , byteLength: len
                , sha256: digestHex
                , signatureVerified: Nothing :: Maybe Boolean
                }
  }
