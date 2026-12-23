-- | Typed query search parameters (`?q=...&category=...`) for the catalogue route (`Routes.Index`).
module Routes.IndexSearch
  ( Search
  , searchCodec
  ) where

import Data.Maybe (Maybe)
import TanStack.Router (SearchCodec, optionalParam, recordSearchCodec, trimmedStringParam)

type Search =
  { q :: Maybe String
  , category :: Maybe String
  }

searchCodec :: SearchCodec Search
searchCodec = recordSearchCodec
  { q: optionalParam trimmedStringParam
  , category: optionalParam trimmedStringParam
  }
