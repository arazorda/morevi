-- | Public `GET` server functions for catalogue and record pages.
-- | Rules from PLAN.md:
-- | 1. Never read cookies or session state.
-- | 2. Set `Vercel-CDN-Cache-Control`, `Cache-Control`, and `Vercel-Cache-Tag` ONLY after data succeeds.
-- | 3. Set short TTL + `catalogue` tag on 404 responses so newly published records are never stuck behind a 404.
module Functions.Catalogue
  ( getCatalogue
  , getRecord
  ) where

import Prelude

import Catalogue.Types (RecordDetail, RecordSummary)
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Server.Cache (publicCacheHeaders, setNotFoundCacheHeaders, setPublicCacheHeaders)
import Server.Database (findRecordBySlug, getDatabase, getPublicDatabase, listRecords)
import TanStack.Router (safeFromWire)
import TanStack.Start (GET(..), ServerFn, createPublicGetFn, createServerFn, throwServerNotFound)

-- | Public CDN-cached catalogue list using `createPublicGetFn` (`PublicServerM` statically
-- | forbids cookie/session/header reads and attaches CDN cache headers only on success).
getCatalogue :: ServerFn GET Unit (Array RecordSummary)
getCatalogue = createPublicGetFn
  { cacheHeaders: publicCacheHeaders
      { cdnMaxAge: 3600
      , staleWhileRevalidate: 86400
      , tags: [ "catalogue" ]
      }
  , handler: \_ -> do
      db <- getPublicDatabase
      liftAff (listRecords db)
  }

getRecord :: ServerFn GET { slug :: String } RecordDetail
getRecord = createServerFn GET
  { inputValidator: safeFromWire
  , handler: \{ data: { slug } } -> do
      db <- getDatabase
      mRecord <- liftAff (findRecordBySlug db slug)
      case mRecord of
        Just rec -> do
          setPublicCacheHeaders
            { cdnMaxAge: 3600
            , staleWhileRevalidate: 86400
            , tags: [ "product:" <> rec.id, "catalogue" ]
            }
          pure rec
        Nothing -> do
          setNotFoundCacheHeaders
          throwServerNotFound
  }
