-- | Admin orders list (`GET /api/admin/orders`).
module Routes.Api.Admin.Orders (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ShopApi (handleAdminOrdersList)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , apiRequestSearchParam
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminOrders defaultApiRoute
  { get = Just \{ request } ->
      resolveShopApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          let
            limit = fromMaybe 50 (apiRequestSearchParam "limit" request >>= Int.fromString)
            state = apiRequestSearchParam "state" request
          in
            liftAff $ handleAdminOrdersList env
              { limit
              , state
              , cookieHeader: apiRequestHeader "cookie" request
              , authHeader: apiRequestHeader "authorization" request
              }
  }
