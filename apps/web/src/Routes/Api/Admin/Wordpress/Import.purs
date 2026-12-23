-- | `POST /api/admin/wordpress/import` — starts a resumable WordPress migration run.
module Routes.Api.Admin.Wordpress.Import (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.WpImportApi (handleAdminWpImportStart)
import Server.WpImportRuntime (resolveWpImportApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  , readApiRequestText
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminWordpressImport defaultApiRoute
  { post = Just \{ request } ->
      resolveWpImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env -> do
          rawBody <- readApiRequestText request
          liftAff $ handleAdminWpImportStart env
            { rawBody
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
