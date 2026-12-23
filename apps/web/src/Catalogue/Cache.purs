-- | Pure CDN cache-header builders shared between public `GET` server functions
-- | (HTTP RPC responses) and public route `headers` / `NotFoundWith` (SSR HTML responses).
module Catalogue.Cache
  ( PublicCacheSpec
  , publicCacheHeaders
  , publicCacheHeadersObject
  , notFoundCacheHeaders
  ) where

import Prelude

import Data.Array (null)
import Data.String as String
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

type PublicCacheSpec =
  { cdnMaxAge :: Int
  , staleWhileRevalidate :: Int
  , tags :: Array String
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

-- | Same headers as a `Foreign.Object String` for route `headers` / `NotFoundWith`.
publicCacheHeadersObject :: PublicCacheSpec -> Object String
publicCacheHeadersObject = Object.fromFoldable <<< publicCacheHeaders

-- | Short TTL + `catalogue` tag for 404 pages so newly published records are not stuck behind a 404.
notFoundCacheHeaders :: Array (Tuple String String)
notFoundCacheHeaders = publicCacheHeaders
  { cdnMaxAge: 60
  , staleWhileRevalidate: 300
  , tags: [ "catalogue" ]
  }
