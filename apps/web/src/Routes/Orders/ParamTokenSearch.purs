-- | Search params for `/orders/$token` (Bank of Georgia return URL passes `?reconcile=1`).
module Routes.Orders.ParamTokenSearch
  ( Search
  , searchCodec
  ) where

import Data.Maybe (Maybe)
import TanStack.Router (SearchCodec, optionalParam, recordSearchCodec, trimmedStringParam)

type Search =
  { reconcile :: Maybe String
  , status :: Maybe String
  }

searchCodec :: SearchCodec Search
searchCodec = recordSearchCodec
  { reconcile: optionalParam trimmedStringParam
  , status: optionalParam trimmedStringParam
  }
