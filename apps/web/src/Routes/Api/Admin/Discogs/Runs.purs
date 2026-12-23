-- | Admin Discogs import runs API route (`GET /api/admin/discogs/runs`).
module Routes.Api.Admin.Discogs.Runs (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ImportApi (handleAdminDiscogsRuns)
import Server.ImportRuntime (resolveImportApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , apiRequestSearchParam
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminDiscogsRuns defaultApiRoute
  { get = Just \{ request } ->
      resolveImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          let
            limit = fromMaybe 20 (apiRequestSearchParam "limit" request >>= Int.fromString)
          in
            liftAff $ handleAdminDiscogsRuns env
              { limit
              , cookieHeader: apiRequestHeader "cookie" request
              , authHeader: apiRequestHeader "authorization" request
              }
  }
