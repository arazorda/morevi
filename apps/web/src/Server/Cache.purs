-- | Server-only CDN caching headers and Vercel cache-tag invalidation helper.
module Server.Cache
  ( PublicCacheSpec
  , InvalidationResult
  , setPublicCacheHeaders
  , setNotFoundCacheHeaders
  , invalidateCacheTags
  ) where

import Prelude

import Data.Array (null)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Effect.Aff.Class (liftAff)
import Fetch (Method(..), fetch)
import JSURI (encodeURIComponent)
import TanStack.Start (ServerM, getServerEnv, setResponseHeader)
import Yoga.JSON as JSON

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

-- | Set Vercel CDN + browser revalidation headers and cache tags.
-- | Call ONLY after data has succeeded so error responses are never cached.
setPublicCacheHeaders :: PublicCacheSpec -> ServerM Unit
setPublicCacheHeaders spec = do
  setResponseHeader "Vercel-CDN-Cache-Control"
    ( "public, s-maxage=" <> show spec.cdnMaxAge
        <> ", stale-while-revalidate="
        <> show spec.staleWhileRevalidate
    )
  setResponseHeader "Cache-Control" "public, max-age=0, must-revalidate"
  unless (null spec.tags) do
    setResponseHeader "Vercel-Cache-Tag" (String.joinWith "," spec.tags)

-- | Short TTL + `catalogue` tag for 404 pages so newly published records are not stuck behind a 404.
setNotFoundCacheHeaders :: ServerM Unit
setNotFoundCacheHeaders = setPublicCacheHeaders
  { cdnMaxAge: 60
  , staleWhileRevalidate: 300
  , tags: [ "catalogue" ]
  }

-- | Invalidate Vercel CDN cache entries via `/v1/edge-cache/invalidate-by-tags`.
-- | Reads `VERCEL_API_TOKEN`, `VERCEL_PROJECT_ID`, optional `VERCEL_TEAM_ID`,
-- | optional `VERCEL_CACHE_TARGET` (defaults to `"production"`), and optional
-- | `VERCEL_API_BASE_URL` (defaults to `"https://api.vercel.com"` for testing).
invalidateCacheTags :: Array String -> ServerM InvalidationResult
invalidateCacheTags tags
  | null tags = pure
      { ok: true
      , status: 0
      , tags
      , skipped: true
      , detail: "No cache tags provided."
      }
  | otherwise = do
      mToken <- getServerEnv "VERCEL_API_TOKEN"
      mProject <- getServerEnv "VERCEL_PROJECT_ID"
      case mToken, mProject of
        Just token, Just projectId | token /= "" && projectId /= "" -> do
          mTeam <- getServerEnv "VERCEL_TEAM_ID"
          baseUrl <- fromMaybe "https://api.vercel.com" <$> getServerEnv "VERCEL_API_BASE_URL"
          target <- fromMaybe "production" <$> getServerEnv "VERCEL_CACHE_TARGET"
          let
            enc = fromMaybe "" <<< encodeURIComponent
            teamQuery = case mTeam of
              Just team | team /= "" -> "&teamId=" <> enc team
              _ -> ""
            url = baseUrl <> "/v1/edge-cache/invalidate-by-tags?projectIdOrName="
              <> enc projectId
              <> teamQuery
            body = JSON.writeJSON { tags, target }
          response <- liftAff $ fetch url
            { method: POST
            , headers:
                { "Authorization": "Bearer " <> token
                , "Content-Type": "application/json"
                }
            , body
            }
          text <- liftAff response.text
          pure
            { ok: response.status >= 200 && response.status < 300
            , status: response.status
            , tags
            , skipped: false
            , detail: if text == "" then "ok" else text
            }
        _, _ -> pure
          { ok: false
          , status: 0
          , tags
          , skipped: true
          , detail: "VERCEL_API_TOKEN or VERCEL_PROJECT_ID is not set."
          }
