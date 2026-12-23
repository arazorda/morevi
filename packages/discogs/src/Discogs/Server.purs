-- | Server-only HTTP transport for Discogs API v2.
-- | Keeping server I/O in `*.Server` ensures the Vite plugin never bundles it into browser files.
-- | Never downloads image binaries; only calls Discogs JSON API endpoints.
module Discogs.Server
  ( HttpOutcome(..)
  , getFolderReleases
  , getFolders
  , getRelease
  ) where

import Prelude

import Control.Parallel (parOneOf)
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as CodeUnits
import Data.Time.Duration (Milliseconds(..))
import Discogs.Types (RateLimitInfo, parseHeaderInt)
import Effect.Aff (Aff, delay, message, try)
import Fetch (fetch)
import Fetch as Fetch
import JSURI (encodeURIComponent)

data HttpOutcome
  = HttpResponse
      { status :: Int
      , body :: String
      , rateLimit :: RateLimitInfo
      }
  | HttpTimeout
  | HttpNetworkError String

getFolders
  :: { apiBaseUrl :: String
     , token :: String
     , userAgent :: String
     , username :: String
     , timeoutMs :: Int
     }
  -> Aff HttpOutcome
getFolders { apiBaseUrl, token, userAgent, username, timeoutMs } =
  let
    encodedUser = fromMaybe username (encodeURIComponent username)
    url = stripTrailingSlash apiBaseUrl <> "/users/" <> encodedUser <> "/collection/folders"
  in
    getJson { url, token, userAgent, timeoutMs }

getFolderReleases
  :: { apiBaseUrl :: String
     , token :: String
     , userAgent :: String
     , username :: String
     , folderId :: Int
     , page :: Int
     , perPage :: Int
     , timeoutMs :: Int
     }
  -> Aff HttpOutcome
getFolderReleases { apiBaseUrl, token, userAgent, username, folderId, page, perPage, timeoutMs } =
  let
    encodedUser = fromMaybe username (encodeURIComponent username)
    url =
      stripTrailingSlash apiBaseUrl
        <> "/users/"
        <> encodedUser
        <> "/collection/folders/"
        <> show folderId
        <> "/releases?page="
        <> show page
        <> "&per_page="
        <> show perPage
        <> "&sort=added&sort_order=asc"
  in
    getJson { url, token, userAgent, timeoutMs }

getRelease
  :: { apiBaseUrl :: String
     , token :: String
     , userAgent :: String
     , releaseId :: Int
     , timeoutMs :: Int
     }
  -> Aff HttpOutcome
getRelease { apiBaseUrl, token, userAgent, releaseId, timeoutMs } =
  let
    url = stripTrailingSlash apiBaseUrl <> "/releases/" <> show releaseId
  in
    getJson { url, token, userAgent, timeoutMs }

getJson
  :: { url :: String
     , token :: String
     , userAgent :: String
     , timeoutMs :: Int
     }
  -> Aff HttpOutcome
getJson { url, token, userAgent, timeoutMs } =
  withTimeout timeoutMs do
    res <- fetch url
      { method: GET
      , headers:
          { "Authorization": "Discogs token=" <> token
          , "User-Agent": userAgent
          , "Accept": "application/vnd.discogs.v2.discogs+json"
          }
      }
    responseBody <- res.text
    let
      rateLimit =
        { limit: Fetch.lookup "x-discogs-ratelimit" res.headers >>= parseHeaderInt
        , remaining: Fetch.lookup "x-discogs-ratelimit-remaining" res.headers >>= parseHeaderInt
        , used: Fetch.lookup "x-discogs-ratelimit-used" res.headers >>= parseHeaderInt
        , retryAfterSeconds: Fetch.lookup "retry-after" res.headers >>= parseHeaderInt
        }
    pure
      { status: res.status
      , body: responseBody
      , rateLimit
      }

withTimeout
  :: Int
  -> Aff { status :: Int, body :: String, rateLimit :: RateLimitInfo }
  -> Aff HttpOutcome
withTimeout timeoutMs action =
  parOneOf
    [ Just <$> try action
    , Nothing <$ delay (Milliseconds (toNumber (max 1 timeoutMs)))
    ]
    <#> case _ of
      Nothing -> HttpTimeout
      Just (Left err) -> HttpNetworkError (message err)
      Just (Right res) -> HttpResponse res

stripTrailingSlash :: String -> String
stripTrailingSlash url =
  let
    len = CodeUnits.length url
  in
    if len > 0 && CodeUnits.drop (len - 1) url == "/" then
      stripTrailingSlash (CodeUnits.take (len - 1) url)
    else
      url
