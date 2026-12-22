-- | Order status lookup API route (`GET /api/orders/$token`, optional `?reconcile=1`).
module Routes.Api.Orders.ParamToken (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ShopApi (handleGetOrder)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , apiRequestSearchParam
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiOrdersToken defaultApiRoute
  { get = Just \{ params, request } ->
      resolveShopApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          liftAff $ handleGetOrder env
            { token: params.token
            , reconcile: apiRequestSearchParam "reconcile" request == Just "1"
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
