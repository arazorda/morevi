module Router (routerOptions) where

import Data.Maybe (Maybe(..))
import I18n (locales)
import TanStack.Router
  ( CompiledRouterOptions
  , NotFoundMode(..)
  , PreloadStrategy(..)
  , defaultRouterOptions
  , defineRouterOptions
  , localeRouting
  )

routerOptions :: CompiledRouterOptions
routerOptions = defineRouterOptions
  ( defaultRouterOptions
      { defaultPreload = PreloadIntent
      , scrollRestoration = true
      , notFoundMode = NotFoundFuzzy
      , locales = Just (localeRouting locales)
      }
  )
