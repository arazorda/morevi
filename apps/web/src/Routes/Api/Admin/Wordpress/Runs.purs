-- | `GET /api/admin/wordpress/runs` — lists recent WordPress migration runs and active status.
module Routes.Api.Admin.Wordpress.Runs (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.WpImportApi (handleAdminWpRuns)
import Server.WpImportRuntime (resolveWpImportApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , apiRequestSearchParam
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminWordpressRuns defaultApiRoute
  { get = Just \{ request } ->
      resolveWpImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          liftAff $ handleAdminWpRuns env
            { limit: fromMaybe 20 (apiRequestSearchParam "limit" request >>= Int.fromString)
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
