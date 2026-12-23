-- | Public `GET` server functions for catalogue and record pages.
-- | Both run in `PublicServerM` via `createPublicGetFn`, which statically forbids cookie,
-- | session, and request-header reads at compile time and attaches CDN cache headers ONLY
-- | after data succeeds (and short-TTL `notFoundCacheHeaders` on 404).
module Functions.Catalogue
  ( getCatalogue
  , getRecord
  ) where

import Prelude

import Catalogue.Types (RecordDetail, RecordSummary)
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Server.Cache (notFoundCacheHeaders, publicCacheHeaders)
import Server.Database (findRecordBySlug, getDatabase, listRecords)
import TanStack.Router (safeFromWire)
import TanStack.Start (GET, ServerFn, createPublicGetFn, throwServerNotFound)

getCatalogue :: ServerFn GET Unit (Array RecordSummary)
getCatalogue = createPublicGetFn
  { cacheHeaders: \_ -> publicCacheHeaders
      { cdnMaxAge: 3600
      , staleWhileRevalidate: 86400
      , tags: [ "catalogue" ]
      }
  , handler: \_ -> do
      db <- getDatabase
      liftAff (listRecords db)
  }

getRecord :: ServerFn GET { slug :: String } RecordDetail
getRecord = createPublicGetFn
  { inputValidator: safeFromWire
  , cacheHeaders: \rec -> publicCacheHeaders
      { cdnMaxAge: 3600
      , staleWhileRevalidate: 86400
      , tags: [ "product:" <> rec.id, "catalogue" ]
      }
  , notFoundCacheHeaders
  , handler: \{ data: { slug } } -> do
      db <- getDatabase
      mRecord <- liftAff (findRecordBySlug db slug)
      case mRecord of
        Just rec -> pure rec
        Nothing -> throwServerNotFound
  }
