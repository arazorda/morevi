-- | Fixed-path login code request API route (`POST /api/auth/code`) for IP rate limiting.
module Routes.Api.Auth.Code (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ShopApi (handleAuthCode)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , defaultApiRoute
  , defineApiRoute
  , readApiRequestText
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAuthCode defaultApiRoute
  { post = Just \{ request } ->
      resolveShopApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env -> do
          rawBody <- readApiRequestText request
          liftAff $ handleAuthCode env { rawBody }
  }
