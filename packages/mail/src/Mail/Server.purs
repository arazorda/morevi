-- | Server-only HTTP transport for Resend-compatible email delivery.
-- | Keeping server I/O in `*.Server` ensures the Vite plugin never bundles it into browser files.
module Mail.Server
  ( HttpOutcome(..)
  , postEmail
  ) where

import Prelude

import Control.Parallel (parOneOf)
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Data.Time.Duration (Milliseconds(..))
import Effect.Aff (Aff, delay, message, try)
import Fetch (fetch)
import Fetch as Fetch

data HttpOutcome
  = HttpResponse
      { status :: Int
      , body :: String
      , retryAfter :: Maybe String
      }
  | HttpTimeout
  | HttpNetworkError String

postEmail
  :: { apiBaseUrl :: String
     , apiKey :: String
     , idempotencyKey :: Maybe String
     , body :: String
     , timeoutMs :: Int
     }
  -> Aff HttpOutcome
postEmail { apiBaseUrl, apiKey, idempotencyKey, body, timeoutMs } =
  let
    url = stripTrailingSlash apiBaseUrl <> "/emails"
    auth = "Bearer " <> apiKey
  in
    withTimeout timeoutMs do
      res <- case idempotencyKey of
        Just key ->
          fetch url
            { method: POST
            , headers:
                { "Authorization": auth
                , "Content-Type": "application/json"
                , "Accept": "application/json"
                , "Idempotency-Key": key
                }
            , body
            }
        Nothing ->
          fetch url
            { method: POST
            , headers:
                { "Authorization": auth
                , "Content-Type": "application/json"
                , "Accept": "application/json"
                }
            , body
            }
      responseBody <- res.text
      pure
        { status: res.status
        , body: responseBody
        , retryAfter: Fetch.lookup "retry-after" res.headers
        }

withTimeout
  :: Int
  -> Aff { status :: Int, body :: String, retryAfter :: Maybe String }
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
