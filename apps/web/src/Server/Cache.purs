-- | Server-only CDN caching headers and Vercel cache-tag invalidation helper.
module Server.Cache
  ( PublicCacheSpec
  , InvalidationResult
  , publicCacheHeaders
  , notFoundCacheHeaders
  , setPublicCacheHeaders
  , setNotFoundCacheHeaders
  , invalidateCacheTags
  , invalidateCacheTagsAff
  ) where

import Prelude

import Control.Parallel (parOneOf)
import Data.Array (drop, null, take)
import Data.Either (Either(..))
import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff, delay, message, try)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Fetch (Method(..), fetch)
import JSURI (encodeURIComponent)
import Node.Process as Process
import TanStack.Start (ServerM, setResponseHeader)
import Yoga.JSON as JSON

-- | Vercel's `/v1/edge-cache/invalidate-by-tags` accepts at most 16 tags per request.
maxTagsPerBatch :: Int
maxTagsPerBatch = 16

chunkTags :: Array String -> Array (Array String)
chunkTags remaining
  | null remaining = []
  | otherwise = [ take maxTagsPerBatch remaining ] <> chunkTags (drop maxTagsPerBatch remaining)

type PublicCacheSpec =
  { cdnMaxAge :: Int
  , staleWhileRevalidate :: Int
  , tags :: Array String
  }

type InvalidationResult =
  { ok :: Boolean
  , status :: Int
  , tags :: Array String
  , skipped :: Boolean
  , detail :: String
  }

-- | Pure Vercel CDN + browser revalidation headers for `createPublicGetFn`.
publicCacheHeaders :: PublicCacheSpec -> Array (Tuple String String)
publicCacheHeaders spec =
  [ Tuple "Vercel-CDN-Cache-Control"
      ( "public, s-maxage=" <> show spec.cdnMaxAge
          <> ", stale-while-revalidate="
          <> show spec.staleWhileRevalidate
      )
  , Tuple "Cache-Control" "public, max-age=0, must-revalidate"
  ]
    <> if null spec.tags then [] else [ Tuple "Vercel-Cache-Tag" (String.joinWith "," spec.tags) ]

-- | Short TTL + `catalogue` tag for 404 pages so newly published records are not stuck behind a 404.
notFoundCacheHeaders :: Array (Tuple String String)
notFoundCacheHeaders = publicCacheHeaders
  { cdnMaxAge: 60
  , staleWhileRevalidate: 300
  , tags: [ "catalogue" ]
  }

-- | Set Vercel CDN + browser revalidation headers and cache tags.
-- | Call ONLY after data has succeeded so error responses are never cached.
setPublicCacheHeaders :: PublicCacheSpec -> ServerM Unit
setPublicCacheHeaders spec =
  traverse_ (\(Tuple k v) -> setResponseHeader k v) (publicCacheHeaders spec)

-- | Set short TTL + `catalogue` tag on 404 responses inside `ServerM`.
setNotFoundCacheHeaders :: ServerM Unit
setNotFoundCacheHeaders =
  traverse_ (\(Tuple k v) -> setResponseHeader k v) notFoundCacheHeaders

-- | Invalidate Vercel CDN cache entries via `/v1/edge-cache/invalidate-by-tags`,
-- | chunking past Vercel's 16-tag-per-request limit and catching network failures.
-- | Reads `VERCEL_API_TOKEN`, `VERCEL_PROJECT_ID`, optional `VERCEL_TEAM_ID`,
-- | optional `VERCEL_CACHE_TARGET` (defaults to `"production"`), and optional
-- | `VERCEL_API_BASE_URL` (defaults to `"https://api.vercel.com"` for testing).
invalidateCacheTags :: Array String -> ServerM InvalidationResult
invalidateCacheTags = liftAff <<< invalidateCacheTagsAff

-- | `Aff` version of `invalidateCacheTags` for `Morevi.Shop.Types.CacheService`.
invalidateCacheTagsAff :: Array String -> Aff InvalidationResult
invalidateCacheTagsAff tags
  | null tags = pure
      { ok: true
      , status: 0
      , tags
      , skipped: true
      , detail: "No cache tags provided."
      }
  | otherwise = do
      mToken <- liftEffect (Process.lookupEnv "VERCEL_API_TOKEN")
      mProject <- liftEffect (Process.lookupEnv "VERCEL_PROJECT_ID")
      case mToken, mProject of
        Just token, Just projectId | token /= "" && projectId /= "" -> do
          mTeam <- liftEffect (Process.lookupEnv "VERCEL_TEAM_ID")
          baseUrl <- fromMaybe "https://api.vercel.com" <$> liftEffect (Process.lookupEnv "VERCEL_API_BASE_URL")
          target <- fromMaybe "production" <$> liftEffect (Process.lookupEnv "VERCEL_CACHE_TARGET")
          let
            enc = fromMaybe "" <<< encodeURIComponent
            teamQuery = case mTeam of
              Just team | team /= "" -> "&teamId=" <> enc team
              _ -> ""
            url = baseUrl <> "/v1/edge-cache/invalidate-by-tags?projectIdOrName="
              <> enc projectId
              <> teamQuery
          sendBatches url token target tags (chunkTags tags)
        _, _ -> pure
          { ok: false
          , status: 0
          , tags
          , skipped: true
          , detail: "VERCEL_API_TOKEN or VERCEL_PROJECT_ID is not set."
          }

sendBatches :: String -> String -> String -> Array String -> Array (Array String) -> Aff InvalidationResult
sendBatches url token target allTags = go { ok: true, status: 200, tags: allTags, skipped: false, detail: "ok" }
  where
  go acc remaining = case take 1 remaining of
    [ batch ] -> do
      let body = JSON.writeJSON { tags: batch, target }
      attempted <- parOneOf
        [ Just <$> try do
            response <- fetch url
              { method: POST
              , headers:
                  { "Authorization": "Bearer " <> token
                  , "Content-Type": "application/json"
                  }
              , body
              }
            text <- response.text
            pure { status: response.status, text }
        , Nothing <$ delay (Milliseconds 3000.0)
        ]
      case attempted of
        Nothing ->
          pure
            { ok: false
            , status: 0
            , tags: allTags
            , skipped: false
            , detail: "Vercel cache invalidation request timed out"
            }
        Just (Left err) ->
          pure
            { ok: false
            , status: 0
            , tags: allTags
            , skipped: false
            , detail: message err
            }
        Just (Right { status, text }) ->
          let
            ok = status >= 200 && status < 300
            detail = if text == "" then "ok" else text
          in
            if ok then
              go { ok: true, status, tags: allTags, skipped: false, detail } (drop 1 remaining)
            else
              pure { ok: false, status, tags: allTags, skipped: false, detail }
    _ -> pure acc
