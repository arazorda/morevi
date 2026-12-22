-- | Admin mark-ready API route (`POST /api/admin/orders/$id/ready`).
module Routes.Api.Admin.Orders.ParamId.Ready (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ShopApi (handleAdminOrderReady)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminOrdersIdReady defaultApiRoute
  { post = Just \{ params, request } ->
      resolveShopApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          liftAff $ handleAdminOrderReady env
            { orderId: params.id
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
