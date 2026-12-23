-- | Admin active catalogue products list (`GET /api/admin/products`).
module Routes.Api.Admin.Products (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ShopApi (handleAdminProductsList)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , apiRequestSearchParam
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminProducts defaultApiRoute
  { get = Just \{ request } ->
      resolveShopApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          let
            limit = fromMaybe 100 (apiRequestSearchParam "limit" request >>= Int.fromString)
          in
            liftAff $ handleAdminProductsList env
              { limit
              , cookieHeader: apiRequestHeader "cookie" request
              , authHeader: apiRequestHeader "authorization" request
              }
  }
