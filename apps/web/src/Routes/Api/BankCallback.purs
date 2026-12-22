-- | Bank of Georgia payment callback API route (`POST /api/bank/callback`).
-- | Reads exact raw request bytes before RSA-SHA256 signature verification.
module Routes.Api.BankCallback (routePattern, apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ShopApi (handleBankCallback)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  , readApiRequestBytes
  )

routePattern :: String
routePattern = "/api/bank/callback"

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiBankCallback defaultApiRoute
  { post = Just \{ request } ->
      resolveShopApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env -> do
          rawBody <- readApiRequestBytes request
          liftAff $ handleBankCallback env
            { signature: apiRequestHeader "callback-signature" request
            , rawBody
            }
  }
