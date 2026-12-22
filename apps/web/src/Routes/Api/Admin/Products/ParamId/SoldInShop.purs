-- | Admin in-shop sale API route (`POST /api/admin/products/$id/sold-in-shop`).
module Routes.Api.Admin.Products.ParamId.SoldInShop (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ShopApi (handleAdminProductSoldInShop)
import Server.ShopRuntime (resolveShopApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  , readApiRequestText
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminProductsIdSoldInShop defaultApiRoute
  { post = Just \{ params, request } ->
      resolveShopApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env -> do
          rawBody <- readApiRequestText request
          liftAff $ handleAdminProductSoldInShop env
            { productId: params.id
            , rawBody
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
