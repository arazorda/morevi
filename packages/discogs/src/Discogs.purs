-- | Discogs API v2 client with resumable bounded-chunk folder traversal and rate-limit awareness.
-- | Decodes release metadata, cover/gallery image URLs, and YouTube video links without downloading
-- | image binaries.
module Discogs
  ( DiscogsClient
  , getRelease
  , importFolderChunk
  , importFolderChunkWithClock
  , listFolderReleases
  , listFolders
  , module Discogs.Types
  , newClient
  ) where

import Prelude

import Data.Array as Array
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String (trim)
import Data.String as String
import Discogs.Server (HttpOutcome(..))
import Discogs.Server as Server
import Discogs.Types
  ( ChunkBudget
  , ChunkResult
  , ChunkStopReason(..)
  , CollectionFolder
  , CollectionItem
  , CollectionNote
  , Config
  , DiscogsError(..)
  , DiscogsResponse
  , FolderReleasesPage
  , ImportCursor
  , ImportedItem
  , Pagination
  , RateLimitInfo
  , ReleaseArtist
  , ReleaseBasicInfo
  , ReleaseDetail
  , ReleaseFormat
  , ReleaseImage
  , ReleaseLabel
  , ReleaseVideo
  , Track
  , classifyHttpStatus
  , decodeFolderReleasesPage
  , decodeFolders
  , decodeImportCursor
  , decodeReleaseDetail
  , defaultApiBaseUrl
  , defaultChunkBudget
  , defaultConfig
  , emptyRateLimit
  , encodeImportCursor
  , formatArtists
  , initImportCursor
  , isRetryableError
  , parseHeaderInt
  , validateConfig
  )
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Now (now)

newtype DiscogsClient = DiscogsClient Config

newClient :: Config -> DiscogsClient
newClient = DiscogsClient

-- | Lists collection folders for a Discogs user (`GET /users/{username}/collection/folders`).
listFolders :: DiscogsClient -> String -> Aff (Either DiscogsError (DiscogsResponse (Array CollectionFolder)))
listFolders (DiscogsClient config) username = case validateConfig config of
  Left err -> pure (Left err)
  Right _
    | String.length (trim username) == 0 ->
        pure (Left (InvalidConfig "Discogs username must not be empty"))
    | otherwise -> do
        outcome <- Server.getFolders
          { apiBaseUrl: config.apiBaseUrl
          , token: config.token
          , userAgent: config.userAgent
          , username
          , timeoutMs: config.timeoutMs
          }
        pure (interpretOutcome decodeFolders outcome)

-- | Lists one page of releases in a user's collection folder
-- | (`GET /users/{username}/collection/folders/{folder_id}/releases?page=...&per_page=...`).
listFolderReleases
  :: DiscogsClient
  -> { username :: String
     , folderId :: Int
     , page :: Int
     , perPage :: Int
     }
  -> Aff (Either DiscogsError (DiscogsResponse FolderReleasesPage))
listFolderReleases (DiscogsClient config) { username, folderId, page, perPage } = case validateConfig config of
  Left err -> pure (Left err)
  Right _
    | String.length (trim username) == 0 ->
        pure (Left (InvalidConfig "Discogs username must not be empty"))
    | folderId < 0 ->
        pure (Left (InvalidConfig "Discogs folderId must be non-negative"))
    | page < 1 ->
        pure (Left (InvalidConfig "Discogs page must be >= 1"))
    | perPage < 1 || perPage > 100 ->
        pure (Left (InvalidConfig "Discogs perPage must be between 1 and 100"))
    | otherwise -> do
        outcome <- Server.getFolderReleases
          { apiBaseUrl: config.apiBaseUrl
          , token: config.token
          , userAgent: config.userAgent
          , username
          , folderId
          , page
          , perPage
          , timeoutMs: config.timeoutMs
          }
        pure (interpretOutcome decodeFolderReleasesPage outcome)

-- | Fetches full metadata, tracklist, image URLs, and YouTube video links for a release
-- | (`GET /releases/{release_id}`).
getRelease :: DiscogsClient -> Int -> Aff (Either DiscogsError (DiscogsResponse ReleaseDetail))
getRelease (DiscogsClient config) releaseId = case validateConfig config of
  Left err -> pure (Left err)
  Right _
    | releaseId <= 0 ->
        pure (Left (InvalidConfig "Discogs releaseId must be positive"))
    | otherwise -> do
        outcome <- Server.getRelease
          { apiBaseUrl: config.apiBaseUrl
          , token: config.token
          , userAgent: config.userAgent
          , releaseId
          , timeoutMs: config.timeoutMs
          }
        pure (interpretOutcome decodeReleaseDetail outcome)

-- | Processes a bounded chunk of a Discogs collection folder import using the system clock.
-- | Stops cleanly when completed, when request/time budgets are reached, when rate-limit
-- | headroom drops to `minRemainingRateLimit`, or on `429`/error—always returning every item
-- | already fetched plus the exact `nextCursor` to resume on the next cron tick.
importFolderChunk :: DiscogsClient -> ChunkBudget -> ImportCursor -> Aff ChunkResult
importFolderChunk = importFolderChunkWithClock systemClockMs

systemClockMs :: Effect Number
systemClockMs = unwrap <<< unInstant <$> now

-- | Same as `importFolderChunk` with an injectable millisecond clock for deterministic tests.
importFolderChunkWithClock
  :: Effect Number
  -> DiscogsClient
  -> ChunkBudget
  -> ImportCursor
  -> Aff ChunkResult
importFolderChunkWithClock clockMs client budget initialCursor
  | initialCursor.done =
      pure
        { items: []
        , nextCursor: initialCursor
        , requestsMade: 0
        , lastRateLimit: Nothing
        , stopReason: Completed
        }
  | budget.maxRequests <= 0 =
      pure
        { items: []
        , nextCursor: initialCursor
        , requestsMade: 0
        , lastRateLimit: Nothing
        , stopReason: RequestBudgetReached
        }
  | budget.maxDurationMs <= 0 =
      pure
        { items: []
        , nextCursor: initialCursor
        , requestsMade: 0
        , lastRateLimit: Nothing
        , stopReason: TimeBudgetReached
        }
  | otherwise =
      do
        startedAtMs <- liftEffect clockMs
        fetchPage startedAtMs [] initialCursor 0 Nothing
      where
      hasLowHeadroom :: RateLimitInfo -> Maybe Int
      hasLowHeadroom rl = case rl.remaining of
        Just rem | rem <= budget.minRemainingRateLimit -> Just rem
        _ -> Nothing

      finish items nextCursor requestsMade lastRateLimit stopReason =
        pure { items, nextCursor, requestsMade, lastRateLimit, stopReason }

      fetchPage startedAtMs acc cursor requestsMade lastRateLimit = do
        nowMs <- liftEffect clockMs
        if nowMs - startedAtMs >= toNumber budget.maxDurationMs then
          finish acc cursor requestsMade lastRateLimit TimeBudgetReached
        else if requestsMade >= budget.maxRequests then
          finish acc cursor requestsMade lastRateLimit RequestBudgetReached
        else do
          pageRes <- listFolderReleases client
            { username: cursor.username
            , folderId: cursor.folderId
            , page: cursor.nextPage
            , perPage: cursor.perPage
            }
          case pageRes of
            Left (RateLimited { retryAfterSeconds, rateLimit }) ->
              finish acc cursor (requestsMade + 1) (Just rateLimit) (RateLimitedStop { retryAfterSeconds })
            Left err ->
              finish acc cursor requestsMade lastRateLimit (ChunkError err)
            Right { value: pageData, rateLimit } -> do
              let
                requestsAfterPage = requestsMade + 1
                rl = Just rateLimit
                cursorWithTotals = cursor
                  { totalPages = Just pageData.pagination.pages
                  , totalItems = Just pageData.pagination.items
                  }
                remainingOnPage = Array.drop cursor.skipInPage pageData.releases
                isLastPage =
                  pageData.pagination.pages <= 0
                    || pageData.pagination.page >= pageData.pagination.pages
                    || Array.null pageData.releases
                advanceAfterPage =
                  if isLastPage then
                    cursorWithTotals
                      { nextPage = cursor.nextPage + 1
                      , skipInPage = 0
                      , done = true
                      }
                  else
                    cursorWithTotals
                      { nextPage = cursor.nextPage + 1
                      , skipInPage = 0
                      , done = false
                      }
              if not budget.fetchReleaseDetails then do
                let
                  newItems = map (\item -> { collectionItem: item, release: Nothing }) remainingOnPage
                  acc' = acc <> newItems
                if advanceAfterPage.done then
                  finish acc' advanceAfterPage requestsAfterPage rl Completed
                else case hasLowHeadroom rateLimit of
                  Just rem ->
                    finish acc' advanceAfterPage requestsAfterPage rl (RateLimitHeadroomReached { remaining: rem })
                  Nothing ->
                    fetchPage startedAtMs acc' advanceAfterPage requestsAfterPage rl
              else if Array.null remainingOnPage then do
                if advanceAfterPage.done then
                  finish acc advanceAfterPage requestsAfterPage rl Completed
                else case hasLowHeadroom rateLimit of
                  Just rem ->
                    finish acc advanceAfterPage requestsAfterPage rl (RateLimitHeadroomReached { remaining: rem })
                  Nothing ->
                    fetchPage startedAtMs acc advanceAfterPage requestsAfterPage rl
              else case hasLowHeadroom rateLimit of
                Just rem ->
                  finish acc cursorWithTotals requestsAfterPage rl (RateLimitHeadroomReached { remaining: rem })
                Nothing ->
                  fetchDetails
                    startedAtMs
                    acc
                    cursorWithTotals
                    isLastPage
                    remainingOnPage
                    0
                    requestsAfterPage
                    rl

      fetchDetails startedAtMs acc cursor isLastPage remainingItems offset requestsMade lastRateLimit =
        case Array.index remainingItems offset of
          Nothing ->
            let
              nextCursor =
                if isLastPage then
                  cursor { nextPage = cursor.nextPage + 1, skipInPage = 0, done = true }
                else
                  cursor { nextPage = cursor.nextPage + 1, skipInPage = 0, done = false }
            in
              if nextCursor.done then
                finish acc nextCursor requestsMade lastRateLimit Completed
              else
                fetchPage startedAtMs acc nextCursor requestsMade lastRateLimit
          Just item -> do
            let currentCursor = cursor { skipInPage = cursor.skipInPage + offset }
            nowMs <- liftEffect clockMs
            if nowMs - startedAtMs >= toNumber budget.maxDurationMs then
              finish acc currentCursor requestsMade lastRateLimit TimeBudgetReached
            else if requestsMade >= budget.maxRequests then
              finish acc currentCursor requestsMade lastRateLimit RequestBudgetReached
            else do
              relRes <- getRelease client item.releaseId
              case relRes of
                Left (RateLimited { retryAfterSeconds, rateLimit }) ->
                  finish acc currentCursor (requestsMade + 1) (Just rateLimit) (RateLimitedStop { retryAfterSeconds })
                Left err ->
                  finish acc currentCursor requestsMade lastRateLimit (ChunkError err)
                Right { value: detail, rateLimit } -> do
                  let
                    acc' = Array.snoc acc { collectionItem: item, release: Just detail }
                    requests' = requestsMade + 1
                    rl = Just rateLimit
                    nextOffset = offset + 1
                    finishedPage = nextOffset >= Array.length remainingItems
                    nextCursor =
                      if finishedPage then
                        if isLastPage then
                          cursor { nextPage = cursor.nextPage + 1, skipInPage = 0, done = true }
                        else
                          cursor { nextPage = cursor.nextPage + 1, skipInPage = 0, done = false }
                      else
                        cursor { skipInPage = cursor.skipInPage + nextOffset }
                  if nextCursor.done then
                    finish acc' nextCursor requests' rl Completed
                  else case hasLowHeadroom rateLimit of
                    Just rem ->
                      finish acc' nextCursor requests' rl (RateLimitHeadroomReached { remaining: rem })
                    Nothing ->
                      fetchDetails startedAtMs acc' cursor isLastPage remainingItems nextOffset requests' rl

interpretOutcome :: forall a. (String -> Either String a) -> HttpOutcome -> Either DiscogsError (DiscogsResponse a)
interpretOutcome decode = case _ of
  HttpTimeout -> Left Timeout
  HttpNetworkError msg -> Left (NetworkError msg)
  HttpResponse { status, body, rateLimit }
    | status >= 200 && status < 300 ->
        case decode body of
          Right value -> Right { value, rateLimit }
          Left err -> Left (DecodeError err)
    | otherwise -> Left (classifyHttpStatus status rateLimit body)
