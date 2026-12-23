-- | Admin API handlers for Phase 5 WordPress / WooCommerce migration (products, customers,
-- | historical `legacy_orders`, and `301` `url_redirects`).
-- | Every response sets `Cache-Control: no-store` and requires admin authentication.
module Server.WpImportApi
  ( WpCronSummary
  , WpImportApiEnv
  , handleAdminWpImportStart
  , handleAdminWpRunCancel
  , handleAdminWpRuns
  , handleWpCronStep
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Effect.Aff (Aff)
import Morevi.Discogs (trimAscii)
import Morevi.Shop.Import
  ( FetchChunkOutcome(..)
  , ImportRunRecord
  , ImportRunState(..)
  , StartImportError(..)
  , StepImportResult(..)
  )
import Morevi.Shop.WpImport
  ( WpImportServices
  , cancelWordPressImport
  , startWordPressImport
  , stepWordPressImport
  , wordpressImportSource
  )
import Morevi.Time (toEpochMs)
import TanStack.Start
  ( ApiResponse
  , HttpStatus(..)
  , jsonResponse
  , withResponseHeader
  )
import WordPress (encodeImportCursor, initImportCursor)
import Yoga.JSON as JSON

type WpImportApiEnv =
  { services :: WpImportServices
  , wpConfigured :: Boolean
  , wpHost :: String
  , defaultPerPage :: Int
  , isAdminAuth :: { cookieHeader :: Maybe String, authHeader :: Maybe String } -> Aff (Either ApiResponse Unit)
  }

type WpCronSummary =
  { status :: String
  , runId :: Maybe String
  , state :: Maybe String
  , chunkCreated :: Int
  , chunkSkipped :: Int
  , processedCount :: Int
  , createdCount :: Int
  , skippedCount :: Int
  , lastError :: String
  }

type AdminCreds =
  { cookieHeader :: Maybe String
  , authHeader :: Maybe String
  }

noStore :: ApiResponse -> ApiResponse
noStore = withResponseHeader "cache-control" "no-store"

withAdmin :: WpImportApiEnv -> AdminCreds -> Aff ApiResponse -> Aff ApiResponse
withAdmin env creds action =
  env.isAdminAuth creds >>= case _ of
    Left errRes -> pure (noStore errRes)
    Right _ -> action

-- | `GET /api/admin/wordpress/runs`
handleAdminWpRuns
  :: WpImportApiEnv
  -> { limit :: Int, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminWpRuns env { limit, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    runs <- env.services.db.listImportRuns { source: wordpressImportSource, limit }
    activeRun <- env.services.db.findActiveImportRun wordpressImportSource
    pure $ noStore $ jsonResponse StatusOK
      { ok: true
      , configured: env.wpConfigured
      , host: env.wpHost
      , activeRun: map serializeRun activeRun
      , runs: map serializeRun runs
      }

type RawStartWpBody =
  { perPage :: Maybe Int
  , runNow :: Maybe Boolean
  }

-- | `POST /api/admin/wordpress/import`
handleAdminWpImportStart
  :: WpImportApiEnv
  -> { rawBody :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminWpImportStart env { rawBody, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    if not env.wpConfigured then
      pure $ noStore $ jsonResponse StatusServiceUnavailable
        { ok: false
        , error: "wordpress_not_configured"
        , message: "WP_HOST, WP_KEY, and WP_SECRET must be configured"
        }
    else do
      let
        parsed = case String.trim rawBody of
          "" -> Right { perPage: Nothing, runNow: Nothing }
          body -> JSON.readJSON body :: Either _ RawStartWpBody
      case parsed of
        Left _ ->
          pure $ noStore $ jsonResponse StatusBadRequest
            { ok: false
            , error: "invalid_json"
            , message: "Expected optional JSON body { perPage?, runNow? }"
            }
        Right raw -> do
          let
            perPage = clamp 1 100 (fromMaybe env.defaultPerPage raw.perPage)
            initialCursor = encodeImportCursor (initImportCursor { perPage })
            runNow = fromMaybe true raw.runNow
          started <- startWordPressImport env.services { host: env.wpHost, initialCursor }
          case started of
            Left ImportAlreadyRunning ->
              pure $ noStore $ jsonResponse StatusConflict
                { ok: false
                , error: "import_already_running"
                , message: "A WordPress import run is already in progress"
                }
            Left (ImportInvalidInput msg) ->
              pure $ noStore $ jsonResponse StatusBadRequest
                { ok: false
                , error: "invalid_input"
                , message: msg
                }
            Right run ->
              if not runNow then
                pure $ noStore $ jsonResponse StatusOK
                  { ok: true
                  , run: serializeRun run
                  , step: Nothing :: Maybe WpCronSummary
                  }
              else do
                stepRes <- stepWordPressImport env.services
                let
                  summary = summarizeStep stepRes
                  latestRun = case stepRes of
                    StepProgressed r -> r.run
                    _ -> run
                pure $ noStore $ jsonResponse StatusOK
                  { ok: true
                  , run: serializeRun latestRun
                  , step: Just summary
                  }

type RawCancelWpBody =
  { reason :: Maybe String
  }

-- | `POST /api/admin/wordpress/runs/$id/cancel`
handleAdminWpRunCancel
  :: WpImportApiEnv
  -> { runId :: String, rawBody :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminWpRunCancel env { runId, rawBody, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    let
      reason = case String.trim rawBody of
        "" -> "Cancelled by admin"
        body -> case JSON.readJSON body of
          Right (raw :: RawCancelWpBody) -> fromMaybe "Cancelled by admin" (map trimAscii raw.reason)
          Left _ -> "Cancelled by admin"
    cancelled <- cancelWordPressImport env.services { runId, reason }
    pure $ noStore case cancelled of
      Nothing ->
        jsonResponse StatusNotFound
          { ok: false
          , error: "run_not_found"
          , message: "No running WordPress import found with id " <> runId
          }
      Just run ->
        jsonResponse StatusOK
          { ok: true
          , run: serializeRun run
          }

-- | Advances one bounded chunk of an active WordPress import (called by `/api/cron`).
handleWpCronStep :: WpImportApiEnv -> Aff WpCronSummary
handleWpCronStep env = summarizeStep <$> stepWordPressImport env.services

summarizeStep :: StepImportResult -> WpCronSummary
summarizeStep = case _ of
  StepNoActiveRun ->
    { status: "idle"
    , runId: Nothing
    , state: Nothing
    , chunkCreated: 0
    , chunkSkipped: 0
    , processedCount: 0
    , createdCount: 0
    , skippedCount: 0
    , lastError: ""
    }
  StepBusy ->
    { status: "busy"
    , runId: Nothing
    , state: Just "running"
    , chunkCreated: 0
    , chunkSkipped: 0
    , processedCount: 0
    , createdCount: 0
    , skippedCount: 0
    , lastError: ""
    }
  StepLeaseLost ->
    { status: "lease_lost"
    , runId: Nothing
    , state: Nothing
    , chunkCreated: 0
    , chunkSkipped: 0
    , processedCount: 0
    , createdCount: 0
    , skippedCount: 0
    , lastError: ""
    }
  StepProgressed r ->
    { status: case r.outcome of
        FetchCompleted -> "completed"
        FetchPausedRetryable _ -> "paused"
        FetchFatalError _ -> "failed"
    , runId: Just r.run.id
    , state: Just (runStateCode r.run.state)
    , chunkCreated: r.chunkCreated
    , chunkSkipped: r.chunkSkipped
    , processedCount: r.run.processedCount
    , createdCount: r.run.createdCount
    , skippedCount: r.run.skippedCount
    , lastError: r.run.lastError
    }

runStateCode :: ImportRunState -> String
runStateCode = case _ of
  ImportRunning -> "running"
  ImportCompleted -> "completed"
  ImportFailed -> "failed"

serializeRun
  :: ImportRunRecord
  -> { id :: String
     , source :: String
     , username :: String
     , folderId :: Int
     , state :: String
     , processedCount :: Int
     , createdCount :: Int
     , skippedCount :: Int
     , lastError :: String
     , startedAt :: Number
     , updatedAt :: Number
     }
serializeRun r =
  { id: r.id
  , source: r.source
  , username: r.username
  , folderId: r.folderId
  , state: runStateCode r.state
  , processedCount: r.processedCount
  , createdCount: r.createdCount
  , skippedCount: r.skippedCount
  , lastError: r.lastError
  , startedAt: toEpochMs r.startedAt
  , updatedAt: toEpochMs r.updatedAt
  }
