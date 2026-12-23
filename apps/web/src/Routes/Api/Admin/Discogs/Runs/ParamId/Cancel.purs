-- | Admin Discogs import run cancel route (`POST /api/admin/discogs/runs/$id/cancel`).
module Routes.Api.Admin.Discogs.Runs.ParamId.Cancel (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ImportApi (handleAdminDiscogsRunCancel)
import Server.ImportRuntime (resolveImportApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  , readApiRequestText
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminDiscogsRunsIdCancel defaultApiRoute
  { post = Just \{ params, request } ->
      resolveImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env -> do
          rawBody <- readApiRequestText request
          liftAff $ handleAdminDiscogsRunCancel env
            { runId: params.id
            , rawBody
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
