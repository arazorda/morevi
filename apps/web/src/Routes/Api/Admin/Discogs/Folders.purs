-- | Admin Discogs folders API route (`GET /api/admin/discogs/folders`).
module Routes.Api.Admin.Discogs.Folders (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ImportApi (handleAdminDiscogsFolders)
import Server.ImportRuntime (resolveImportApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , apiRequestSearchParam
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminDiscogsFolders defaultApiRoute
  { get = Just \{ request } ->
      resolveImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          liftAff $ handleAdminDiscogsFolders env
            { username: apiRequestSearchParam "username" request
            , cookieHeader: apiRequestHeader "cookie" request
            , authHeader: apiRequestHeader "authorization" request
            }
  }
