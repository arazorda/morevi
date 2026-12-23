-- | Admin drafts list route (`GET /api/admin/drafts`).
module Routes.Api.Admin.Drafts (apiRoute) where

import Prelude

import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.ImportApi (handleAdminDraftsList)
import Server.ImportRuntime (resolveImportApiEnv)
import TanStack.Start
  ( CompiledApiRouteSpec
  , apiRequestHeader
  , apiRequestSearchParam
  , defaultApiRoute
  , defineApiRoute
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiAdminDrafts defaultApiRoute
  { get = Just \{ request } ->
      resolveImportApiEnv request >>= case _ of
        Left errRes -> pure errRes
        Right env ->
          let
            limit = fromMaybe 50 (apiRequestSearchParam "limit" request >>= Int.fromString)
            offset = fromMaybe 0 (apiRequestSearchParam "offset" request >>= Int.fromString)
          in
            liftAff $ handleAdminDraftsList env
              { limit
              , offset
              , cookieHeader: apiRequestHeader "cookie" request
              , authHeader: apiRequestHeader "authorization" request
              }
  }
