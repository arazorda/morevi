-- | Scheduled job API route (`/api/cron`).
-- | Guarded by `Authorization: Bearer $CRON_SECRET`, demonstrates Vercel `waitUntil`
-- | post-response work, and supports cache-tag invalidation via `/v1/edge-cache/invalidate-by-tags`.
module Routes.Api.Cron (apiRoute) where

import Prelude

import Data.Array (filter)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), split, trim)
import Effect.Aff (Milliseconds(..), delay, try)
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Morevi.Shop (CronSummary)
import Server.Cache (InvalidationResult, invalidateCacheTags)
import Server.Crypto (verifyBearerSecret)
import Server.Database (getDatabase, listRecentCronRuns, recordCronRun)
import Server.ImportApi (DiscogsCronSummary, handleDiscogsCronStep)
import Server.ImportRuntime (resolveOptionalImportApiEnv)
import Server.ShopApi (handleShopCronTick)
import Server.ShopRuntime (resolveOptionalShopApiEnv)
import Server.Vercel (getBackgroundRunCount, recordBackgroundRun, scheduleWaitUntil)
import Server.WpImportApi (WpCronSummary, handleWpCronStep)
import Server.WpImportRuntime (resolveOptionalWpImportApiEnv)
import TanStack.Start
  ( ApiContext
  , ApiResponse
  , CompiledApiRouteSpec
  , HttpStatus(..)
  , ServerM
  , apiRequestHeader
  , apiRequestSearchParam
  , defaultApiRoute
  , defineApiRoute
  , getServerEnv
  , jsonResponse
  , withResponseHeader
  )

handleCron :: ApiContext () () -> ServerM ApiResponse
handleCron { request } = do
  mSecret <- getServerEnv "CRON_SECRET"
  case mSecret of
    Nothing ->
      pure
        $ withResponseHeader "cache-control" "no-store"
        $ jsonResponse StatusServiceUnavailable
            { ok: false
            , error: "CRON_SECRET is not configured"
            }
    Just secret | secret == "" ->
      pure
        $ withResponseHeader "cache-control" "no-store"
        $ jsonResponse StatusServiceUnavailable
            { ok: false
            , error: "CRON_SECRET is not configured"
            }
    Just secret -> do
      let authHeader = apiRequestHeader "authorization" request
      authorized <- liftAff (verifyBearerSecret secret authHeader)
      if not authorized then
        pure
          $ withResponseHeader "cache-control" "no-store"
          $ jsonResponse StatusUnauthorized
              { ok: false
              , error: "Unauthorized"
              }
      else do
        let
          note = case apiRequestSearchParam "note" request of
            Just n | trim n /= "" -> trim n
            _ -> "cron-tick"
          tagsToInvalidate = case apiRequestSearchParam "invalidate" request of
            Just raw -> filter (_ /= "") (map trim (split (Pattern ",") raw))
            Nothing -> []
          shouldInspect = apiRequestSearchParam "inspect" request == Just "1"

        -- Schedule post-response background work via Vercel's `waitUntil`.
        mDbUrl <- getServerEnv "TURSO_DATABASE_URL"
        mDb <- case mDbUrl of
          Just u | u /= "" -> Just <$> getDatabase
          _ -> pure Nothing

        unless shouldInspect do
          _ <- recordBackgroundRun
          scheduleWaitUntil do
            -- Brief async yield to prove work completes after HTTP response returns.
            delay (Milliseconds 25.0)
            case mDb of
              Just db -> void $ try (recordCronRun db ("waitUntil:" <> note))
              Nothing -> pure unit

        invalidation :: Maybe InvalidationResult <-
          if tagsToInvalidate == [] then pure Nothing
          else Just <$> invalidateCacheTags tagsToInvalidate

        -- When the shop database backend is configured, run the periodic shop maintenance
        -- tick inline so Vercel waits for completion and the response includes `CronSummary`.
        shopCron :: Maybe CronSummary <-
          if shouldInspect then
            pure Nothing
          else
            resolveOptionalShopApiEnv request >>= case _ of
              Nothing -> pure Nothing
              Just shopEnv -> Just <$> liftAff (handleShopCronTick shopEnv)

        -- When `DISCOGS_TOKEN` and `TURSO_DATABASE_URL` are configured, advance any active
        -- Discogs collection import by one bounded chunk.
        discogsImport :: Maybe DiscogsCronSummary <-
          if shouldInspect then
            pure Nothing
          else
            resolveOptionalImportApiEnv request >>= case _ of
              Nothing -> pure Nothing
              Just importEnv -> Just <$> liftAff (handleDiscogsCronStep importEnv)

        -- When `WP_HOST`/`WP_KEY`/`WP_SECRET` and `TURSO_DATABASE_URL` are configured,
        -- advance any active WordPress migration run by one bounded chunk.
        wordpressImport :: Maybe WpCronSummary <-
          if shouldInspect then
            pure Nothing
          else
            resolveOptionalWpImportApiEnv request >>= case _ of
              Nothing -> pure Nothing
              Just wpEnv -> Just <$> liftAff (handleWpCronStep wpEnv)

        bgCount <- getBackgroundRunCount
        recentRuns <- case shouldInspect, mDb of
          true, Just db -> do
            res <- liftAff $ try (listRecentCronRuns db)
            pure case res of
              Right rows -> Just rows
              Left _ -> Nothing
          _, _ -> pure Nothing

        pure
          $ withResponseHeader "cache-control" "no-store"
          $ jsonResponse StatusOK
              { ok: true
              , waitUntilScheduled: not shouldInspect
              , backgroundRunCount: bgCount
              , invalidation
              , recentRuns
              , shopCron
              , discogsImport
              , wordpressImport
              }

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiCron defaultApiRoute
  { get = Just handleCron
  , post = Just handleCron
  }
