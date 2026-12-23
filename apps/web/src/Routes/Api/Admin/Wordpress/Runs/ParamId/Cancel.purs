-- | `POST /api/admin/wordpress/runs/$id/cancel` — cancels an active WordPress migration run.
module Routes.Api.Admin.Wordpress.Runs.ParamId.Cancel (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.WpImportApi (handleAdminWpRunCancel)
import Server.WpImportRuntime (resolveWpImportApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  , readApiRequestText
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminWordpressRunsIdCancel defaultApiRoute
  { post = Just \{ params, request } ->
      resolveWpImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env -> do
          rawBody <- readApiRequestText request
          liftAff $ handleAdminWpRunCancel env
            { runId: params.id
            , rawBody
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
