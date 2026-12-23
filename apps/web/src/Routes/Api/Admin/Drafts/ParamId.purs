-- | Admin draft inspect & update route (`GET` / `PATCH /api/admin/drafts/$id`).
module Routes.Api.Admin.Drafts.ParamId (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ImportApi (handleAdminDraftGet, handleAdminDraftUpdate)
import Server.ImportRuntime (resolveImportApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  , readApiRequestText
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminDraftsId defaultApiRoute
  { get = Just \{ params, request } ->
      resolveImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          liftAff $ handleAdminDraftGet env
            { productId: params.id
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  , patch = Just \{ params, request } ->
      resolveImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env -> do
          rawBody <- readApiRequestText request
          liftAff $ handleAdminDraftUpdate env
            { productId: params.id
            , rawBody
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
