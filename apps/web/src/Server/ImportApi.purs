-- | Admin API handlers for Phase 4 Discogs collection imports and draft review/publishing.
-- | Every response sets `Cache-Control: no-store` and requires an authenticated admin session
-- | or `Authorization: Bearer $ADMIN_SECRET`.
module Server.ImportApi
  ( DiscogsCronSummary
  , ImportApiEnv
  , handleAdminDiscogsFolders
  , handleAdminDiscogsImportStart
  , handleAdminDiscogsRunCancel
  , handleAdminDiscogsRuns
  , handleAdminDraftGet
  , handleAdminDraftPublish
  , handleAdminDraftUpdate
  , handleAdminDraftsList
  , handleDiscogsCronStep
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Traversable (traverse)
import Discogs (CollectionFolder, DiscogsError(..), encodeImportCursor, initImportCursor)
import Effect.Aff (Aff)
import Morevi.Discogs (DraftTrack, PublishError(..), productStatusCode, trimAscii)
import Morevi.Shop.Import
  ( FetchChunkOutcome(..)
  , ImportRunRecord
  , ImportRunState(..)
  , ImportServices
  , PublishDraftError(..)
  , StartImportError(..)
  , StepImportResult(..)
  , cancelDiscogsImport
  , discogsImportSource
  , publishDraftProduct
  , startDiscogsImport
  , stepDiscogsImport
  )
import Morevi.Time (toEpochMs)
import TanStack.Start
  ( ApiResponse
  , HttpStatus(..)
  , jsonResponse
  , withResponseHeader
  )
import Turso.Import (CategorySummary, DraftProductView, DraftUpdateError(..), ImportQueries)
import Yoga.JSON as JSON

type ImportApiEnv =
  { services :: ImportServices
  , queries :: ImportQueries
  , listFolders :: String -> Aff (Either DiscogsError (Array CollectionFolder))
  , discogsConfigured :: Boolean
  , defaultUsername :: String
  , defaultPerPage :: Int
  , isAdminAuth :: { cookieHeader :: Maybe String, authHeader :: Maybe String } -> Aff (Either ApiResponse Unit)
  }

type DiscogsCronSummary =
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

withAdmin :: ImportApiEnv -> AdminCreds -> Aff ApiResponse -> Aff ApiResponse
withAdmin env creds action =
  env.isAdminAuth creds >>= case _ of
    Left errRes -> pure (noStore errRes)
    Right _ -> action

-- | `GET /api/admin/discogs/folders`
handleAdminDiscogsFolders
  :: ImportApiEnv
  -> { username :: Maybe String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminDiscogsFolders env { username, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    let
      targetUser = case username of
        Just u | trimAscii u /= "" -> trimAscii u
        _ -> env.defaultUsername
    env.listFolders targetUser <#> case _ of
      Right folders ->
        noStore $ jsonResponse StatusOK
          { ok: true
          , username: targetUser
          , folders
          }
      Left err ->
        noStore (discogsErrorResponse err)

-- | `GET /api/admin/discogs/runs`
handleAdminDiscogsRuns
  :: ImportApiEnv
  -> { limit :: Int, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminDiscogsRuns env { limit, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    runs <- env.services.db.listImportRuns { source: discogsImportSource, limit }
    activeRun <- env.services.db.findActiveImportRun discogsImportSource
    pure $ noStore $ jsonResponse StatusOK
      { ok: true
      , activeRun: map serializeRun activeRun
      , runs: map serializeRun runs
      }

type RawStartImportBody =
  { folderId :: Int
  , username :: Maybe String
  , perPage :: Maybe Int
  , runNow :: Maybe Boolean
  }

-- | `POST /api/admin/discogs/import`
handleAdminDiscogsImportStart
  :: ImportApiEnv
  -> { rawBody :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminDiscogsImportStart env { rawBody, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    if not env.discogsConfigured then
      pure $ noStore $ jsonResponse StatusServiceUnavailable
        { ok: false
        , error: "discogs_not_configured"
        , message: "DISCOGS_TOKEN is not configured"
        }
    else case JSON.readJSON rawBody of
      Left _ ->
        pure $ noStore $ jsonResponse StatusBadRequest
          { ok: false
          , error: "invalid_json"
          , message: "Expected JSON body with folderId"
          }
      Right (raw :: RawStartImportBody) -> do
        let
          username = case raw.username of
            Just u | trimAscii u /= "" -> trimAscii u
            _ -> env.defaultUsername
          perPage = clamp 1 100 (fromMaybe env.defaultPerPage raw.perPage)
          initialCursor = encodeImportCursor (initImportCursor { username, folderId: raw.folderId, perPage })
          runNow = fromMaybe true raw.runNow
        started <- startDiscogsImport env.services { username, folderId: raw.folderId, initialCursor }
        case started of
          Left ImportAlreadyRunning ->
            pure $ noStore $ jsonResponse StatusConflict
              { ok: false
              , error: "import_already_running"
              , message: "A Discogs import run is already in progress"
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
                , step: Nothing :: Maybe DiscogsCronSummary
                }
            else do
              stepRes <- stepDiscogsImport env.services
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

type RawCancelImportBody =
  { reason :: Maybe String
  }

-- | `POST /api/admin/discogs/runs/$id/cancel`
handleAdminDiscogsRunCancel
  :: ImportApiEnv
  -> { runId :: String, rawBody :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminDiscogsRunCancel env { runId, rawBody, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    let
      reason = case String.trim rawBody of
        "" -> "Cancelled by admin"
        body -> case JSON.readJSON body of
          Right (raw :: RawCancelImportBody) -> fromMaybe "Cancelled by admin" raw.reason
          Left _ -> "Cancelled by admin"
    cancelled <- cancelDiscogsImport env.services { runId, reason }
    pure $ noStore case cancelled of
      Nothing ->
        jsonResponse StatusNotFound
          { ok: false
          , error: "run_not_found"
          , message: "No running import found with id " <> runId
          }
      Just run ->
        jsonResponse StatusOK
          { ok: true
          , run: serializeRun run
          }

-- | Advances one bounded chunk of the active Discogs import run (called by `/api/cron`).
handleDiscogsCronStep :: ImportApiEnv -> Aff DiscogsCronSummary
handleDiscogsCronStep env = summarizeStep <$> stepDiscogsImport env.services

-- | `GET /api/admin/drafts`
handleAdminDraftsList
  :: ImportApiEnv
  -> { limit :: Int, offset :: Int, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminDraftsList env { limit, offset, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    drafts <- env.queries.listDrafts { limit, offset }
    categories <- env.queries.listCategories
    pure $ noStore $ jsonResponse StatusOK
      { ok: true
      , drafts: map serializeDraft drafts
      , categories: map serializeCategory categories
      }

-- | `GET /api/admin/drafts/$id`
handleAdminDraftGet
  :: ImportApiEnv
  -> { productId :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminDraftGet env { productId, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    env.queries.findDraftById productId <#> case _ of
      Nothing ->
        noStore $ jsonResponse StatusNotFound { ok: false, error: "draft_not_found" }
      Just draft ->
        noStore $ jsonResponse StatusOK { ok: true, draft: serializeDraft draft }

type RawUpdateDraftBody =
  { slug :: Maybe String
  , artist :: Maybe String
  , title :: Maybe String
  , label :: Maybe String
  , catno :: Maybe String
  , year :: Maybe Int
  , clearYear :: Maybe Boolean
  , country :: Maybe String
  , format :: Maybe String
  , condition :: Maybe String
  , sleeveCondition :: Maybe String
  , priceTetri :: Maybe Int
  , stock :: Maybe Int
  , descriptionKa :: Maybe String
  , descriptionEn :: Maybe String
  , coverImageUrl :: Maybe String
  , imageUrls :: Maybe (Array String)
  , tracks :: Maybe (Array DraftTrack)
  , categories :: Maybe (Array String)
  }

-- | `PATCH /api/admin/drafts/$id`
handleAdminDraftUpdate
  :: ImportApiEnv
  -> { productId :: String, rawBody :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminDraftUpdate env { productId, rawBody, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    case JSON.readJSON rawBody of
      Left _ ->
        pure $ noStore $ jsonResponse StatusBadRequest
          { ok: false
          , error: "invalid_json"
          , message: "Invalid JSON draft update payload"
          }
      Right (raw :: RawUpdateDraftBody) -> do
        now <- env.services.clock.now
        mCats <- case raw.categories of
          Nothing -> pure Nothing
          Just names ->
            Just <$> traverse
              ( \name -> do
                  cid <- env.services.ids.newCategoryId
                  pure { id: cid, name }
              )
              names
        let
          yearUpdate = case raw.clearYear, raw.year of
            Just true, _ -> Just Nothing
            _, Just y -> Just (Just y)
            _, Nothing -> Nothing
        res <- env.queries.updateDraft
          { id: productId
          , slug: raw.slug
          , artist: raw.artist
          , title: raw.title
          , label: raw.label
          , catno: raw.catno
          , year: yearUpdate
          , country: raw.country
          , format: raw.format
          , condition: raw.condition
          , sleeveCondition: raw.sleeveCondition
          , priceTetri: raw.priceTetri
          , stock: raw.stock
          , descriptionKa: raw.descriptionKa
          , descriptionEn: raw.descriptionEn
          , coverImageUrl: raw.coverImageUrl
          , imageUrls: raw.imageUrls
          , tracks: raw.tracks
          , categories: mCats
          , now
          }
        pure $ noStore case res of
          Right draft ->
            jsonResponse StatusOK { ok: true, draft: serializeDraft draft }
          Left DraftNotFound ->
            jsonResponse StatusNotFound { ok: false, error: "draft_not_found" }
          Left (DraftNotEditable st) ->
            jsonResponse StatusConflict { ok: false, error: "draft_not_editable", status: st }
          Left DraftSlugTaken ->
            jsonResponse StatusConflict { ok: false, error: "slug_taken" }
          Left (DraftInvalidField msg) ->
            jsonResponse StatusBadRequest { ok: false, error: "invalid_field", message: msg }

-- | `POST /api/admin/drafts/$id/publish`
handleAdminDraftPublish
  :: ImportApiEnv
  -> { productId :: String, cookieHeader :: Maybe String, authHeader :: Maybe String }
  -> Aff ApiResponse
handleAdminDraftPublish env { productId, cookieHeader, authHeader } =
  withAdmin env { cookieHeader, authHeader } do
    publishDraftProduct env.services productId <#> case _ of
      Right _ ->
        noStore $ jsonResponse StatusOK
          { ok: true
          , productId
          , status: "active"
          }
      Left PublishDraftNotFound ->
        noStore $ jsonResponse StatusNotFound { ok: false, error: "draft_not_found" }
      Left (PublishDraftInvalid PublishPriceRequired) ->
        noStore $ jsonResponse StatusBadRequest
          { ok: false
          , error: "price_required"
          , message: "Draft must have a positive price before publishing"
          }
      Left (PublishDraftInvalid PublishTitleRequired) ->
        noStore $ jsonResponse StatusBadRequest
          { ok: false
          , error: "title_required"
          , message: "Draft must have a non-empty title before publishing"
          }
      Left (PublishDraftInvalid (PublishNotDraft st)) ->
        noStore $ jsonResponse StatusConflict
          { ok: false
          , error: "not_draft"
          , status: productStatusCode st
          }

summarizeStep :: StepImportResult -> DiscogsCronSummary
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

discogsErrorResponse :: DiscogsError -> ApiResponse
discogsErrorResponse = case _ of
  RateLimited r ->
    jsonResponse StatusTooManyRequests
      { ok: false
      , error: "discogs_rate_limited"
      , retryAfterSeconds: r.retryAfterSeconds
      }
  Unauthorized r ->
    jsonResponse StatusBadGateway
      { ok: false
      , error: "discogs_unauthorized"
      , status: r.status
      }
  NotFound _ ->
    jsonResponse StatusNotFound { ok: false, error: "discogs_not_found" }
  InvalidConfig msg ->
    jsonResponse StatusServiceUnavailable { ok: false, error: "discogs_not_configured", message: msg }
  other ->
    jsonResponse StatusBadGateway { ok: false, error: "discogs_error", message: show other }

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

serializeDraft
  :: DraftProductView
  -> { id :: String
     , slug :: String
     , artist :: String
     , title :: String
     , label :: String
     , catno :: String
     , year :: Maybe Int
     , country :: String
     , format :: String
     , condition :: String
     , sleeveCondition :: String
     , priceTetri :: Int
     , stock :: Int
     , descriptionKa :: String
     , descriptionEn :: String
     , coverImageUrl :: String
     , imageUrls :: Array String
     , tracks :: Array DraftTrack
     , videos :: Array { uri :: String, title :: String }
     , categories :: Array { name :: String, slug :: String }
     , discogsNotes :: String
     , discogsReleaseId :: Maybe Int
     , discogsInstanceId :: Maybe Int
     , discogsFolderId :: Maybe Int
     , existingSameReleaseCount :: Int
     , status :: String
     , createdAt :: Number
     , updatedAt :: Number
     }
serializeDraft d =
  { id: d.id
  , slug: d.slug
  , artist: d.artist
  , title: d.title
  , label: d.label
  , catno: d.catno
  , year: d.year
  , country: d.country
  , format: d.format
  , condition: d.condition
  , sleeveCondition: d.sleeveCondition
  , priceTetri: d.priceTetri
  , stock: d.stock
  , descriptionKa: d.descriptionKa
  , descriptionEn: d.descriptionEn
  , coverImageUrl: d.coverImageUrl
  , imageUrls: d.imageUrls
  , tracks: d.tracks
  , videos: d.videos
  , categories: d.categories
  , discogsNotes: d.discogsNotes
  , discogsReleaseId: d.discogsReleaseId
  , discogsInstanceId: d.discogsInstanceId
  , discogsFolderId: d.discogsFolderId
  , existingSameReleaseCount: d.existingSameReleaseCount
  , status: d.status
  , createdAt: toEpochMs d.createdAt
  , updatedAt: toEpochMs d.updatedAt
  }

serializeCategory :: CategorySummary -> CategorySummary
serializeCategory = identity
