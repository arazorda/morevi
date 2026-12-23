-- | Server-only HTTP transport for WooCommerce REST API v3 (`/wp-json/wc/v3/*`).
-- | Uses HTTP Basic Auth (`consumerKey:consumerSecret`) with abortable request timeouts
-- | and stable `orderby=id&order=asc` pagination so mid-import cursors never shift.
module WordPress.Server
  ( HttpOutcome(..)
  , getCustomersPage
  , getOrdersPage
  , getProductsPage
  ) where

import Prelude

import Control.Parallel (parOneOf)
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), stripSuffix, trim)
import Data.Time.Duration (Milliseconds(..))
import Effect.Aff (Aff, delay, message, try)
import Fetch (fetch)
import Fetch.Internal.Headers as Headers
import Node.Buffer.Immutable (fromString, toString)
import Node.Encoding (Encoding(..))
import WordPress.Types (WpConfig, parseHeaderInt)

data HttpOutcome
  = HttpResponse
      { status :: Int
      , body :: String
      , totalPages :: Maybe Int
      , totalItems :: Maybe Int
      , retryAfterSeconds :: Maybe Int
      }
  | HttpTimeout
  | HttpNetworkError String

getProductsPage :: WpConfig -> { page :: Int, perPage :: Int } -> Aff HttpOutcome
getProductsPage cfg { page, perPage } =
  wcGet cfg
    ( "/wp-json/wc/v3/products?page=" <> show page
        <> "&per_page="
        <> show perPage
        <> "&orderby=id&order=asc&status=any"
    )

getCustomersPage :: WpConfig -> { page :: Int, perPage :: Int } -> Aff HttpOutcome
getCustomersPage cfg { page, perPage } =
  wcGet cfg
    ( "/wp-json/wc/v3/customers?page=" <> show page
        <> "&per_page="
        <> show perPage
        <> "&orderby=id&order=asc&role=all"
    )

getOrdersPage :: WpConfig -> { page :: Int, perPage :: Int } -> Aff HttpOutcome
getOrdersPage cfg { page, perPage } =
  wcGet cfg
    ( "/wp-json/wc/v3/orders?page=" <> show page
        <> "&per_page="
        <> show perPage
        <> "&orderby=id&order=asc&status=any"
    )

wcGet :: WpConfig -> String -> Aff HttpOutcome
wcGet cfg path =
  let
    url = stripTrailingSlashes (trim cfg.host) <> path
    basic = toString Base64 (fromString (trim cfg.consumerKey <> ":" <> trim cfg.consumerSecret) UTF8)
  in
    withTimeout cfg.timeoutMs do
      res <- fetch url
        { method: GET
        , headers:
            { "Authorization": "Basic " <> basic
            , "Accept": "application/json"
            }
        }
      body <- res.text
      let
        totalPages = Headers.lookup "x-wp-totalpages" res.headers >>= parseHeaderInt
        totalItems = Headers.lookup "x-wp-total" res.headers >>= parseHeaderInt
        retryAfterSeconds = Headers.lookup "retry-after" res.headers >>= parseHeaderInt
      pure
        { status: res.status
        , body
        , totalPages
        , totalItems
        , retryAfterSeconds
        }

withTimeout
  :: Int
  -> Aff
       { status :: Int
       , body :: String
       , totalPages :: Maybe Int
       , totalItems :: Maybe Int
       , retryAfterSeconds :: Maybe Int
       }
  -> Aff HttpOutcome
withTimeout timeoutMs action = do
  let clampedMs = if timeoutMs <= 0 then 15000 else timeoutMs
  outcome <- parOneOf
    [ Just <$> try action
    , Nothing <$ delay (Milliseconds (toNumber clampedMs))
    ]
  pure case outcome of
    Nothing -> HttpTimeout
    Just (Left err) -> HttpNetworkError (message err)
    Just (Right res) -> HttpResponse res

stripTrailingSlashes :: String -> String
stripTrailingSlashes s = case stripSuffix (Pattern "/") s of
  Just rest -> stripTrailingSlashes rest
  Nothing -> s
