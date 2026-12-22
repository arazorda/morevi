-- | Admin alerts overview API route (`GET /api/admin/alerts`).
module Routes.Api.Admin.Alerts (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ShopApi (handleAdminAlerts)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminAlerts defaultApiRoute
  { get = Just \{ request } ->
      resolveShopApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          liftAff $ handleAdminAlerts env
            { cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
