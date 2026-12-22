-- | Image resizing check (`/api/image-check`) verifying that `sharp` bundles and runs
-- | cleanly inside Nitro's Vercel preset.
module Routes.Api.ImageCheck (apiRoute) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Generated.Routes as Routes
import Server.Image (runSharpResizeCheck)
import TanStack.Start
  ( CompiledApiRouteSpec
  , HttpStatus(..)
  , defaultApiRoute
  , defineApiRoute
  , jsonResponse
  , withResponseHeader
  )

apiRoute :: CompiledApiRouteSpec
apiRoute = defineApiRoute Routes.apiImageCheck defaultApiRoute
  { get = Just \_ -> do
      result <- liftAff runSharpResizeCheck
      pure
        $ withResponseHeader "cache-control" "no-store"
        $ jsonResponse (if result.ok then StatusOK else StatusInternalServerError) result
  }
