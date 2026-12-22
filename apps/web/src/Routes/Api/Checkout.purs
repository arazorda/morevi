-- | Fixed-path checkout API route (`POST /api/checkout`) for IP rate limiting.
module Routes.Api.Checkout (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ShopApi (handleCheckout)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  , readApiRequestText
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiCheckout defaultApiRoute
  { post = Just \{ request } ->
      resolveShopApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env -> do
          rawBody <- readApiRequestText request
          liftAff $ handleCheckout env
            { cookieHeader: apiRequestHeader "cookie" request
            , rawBody
            }
  }
