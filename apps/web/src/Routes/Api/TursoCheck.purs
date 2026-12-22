-- | Turso verification endpoint (`/api/turso-check`).
-- | - `POST` (guarded by `Authorization: Bearer $CRON_SECRET`): ensures skeleton schema,
-- |   verifies `PRAGMA foreign_keys` enforcement and FTS5 diacritics + Georgian search.
-- | - `GET`: read-only status check (never writes).
module Routes.Api.TursoCheck (apiRoute) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.Crypto (verifyBearerSecret)
import Server.Database (getDatabase, readTursoStatus, runTursoVerification)
import TanStack.Start
  ( CompiledApiRouteSpec
  , HttpStatus(..)
  , apiRequestHeader
  , defaultApiRoute
  , defineApiRoute
  , getServerEnv
  , jsonResponse
  , withResponseHeader
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiTursoCheck defaultApiRoute
  { get = Just \_ -> do
      db <- getDatabase
      status <- liftAff (readTursoStatus db)
      pure
        $ withResponseHeader "cache-control" "no-store"
        $ jsonResponse StatusOK status
  , post = Just \{ request } -> do
      mSecret <- getServerEnv "CRON_SECRET"
      case mSecret of
        Just secret | secret /= "" -> do
          authorized <- liftAff (verifyBearerSecret secret (apiRequestHeader "authorization" request))
          if not authorized then
            pure
              $ withResponseHeader "cache-control" "no-store"
              $ jsonResponse StatusUnauthorized { ok: false, error: "Unauthorized" }
          else do
            db <- getDatabase
            result <- liftAff (runTursoVerification db)
            pure
              $ withResponseHeader "cache-control" "no-store"
              $ jsonResponse (if result.ok then StatusOK else StatusInternalServerError) result
        _ ->
          pure
            $ withResponseHeader "cache-control" "no-store"
            $ jsonResponse StatusServiceUnavailable { ok: false, error: "CRON_SECRET is not configured" }
  }
