-- | Admin draft publish route (`POST /api/admin/drafts/$id/publish`).
module Routes.Api.Admin.Drafts.ParamId.Publish (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ImportApi (handleAdminDraftPublish)
import Server.ImportRuntime (resolveImportApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminDraftsIdPublish defaultApiRoute
  { post = Just \{ params, request } ->
      resolveImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          liftAff $ handleAdminDraftPublish env
            { productId: params.id
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
