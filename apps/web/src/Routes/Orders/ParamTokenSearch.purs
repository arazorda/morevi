-- | Search params for `/orders/$token` (Bank of Georgia return URL passes `?reconcile=1`).
module Routes.Orders.ParamTokenSearch
  ( Search
  , searchCodec
  ) where

import Data.Maybe (Maybe)
import TanStack.Router (SearchCodec, intParam, optionalParam, recordSearchCodec, trimmedStringParam)

type Search =
  { reconcile :: Maybe Int
  , status :: Maybe String
  }

searchCodec :: SearchCodec Search
searchCodec = recordSearchCodec
  { reconcile: optionalParam intParam
  , status: optionalParam trimmedStringParam
  }
