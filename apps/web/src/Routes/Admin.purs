-- | Lazy route shell for `/admin` and `/en/admin`.
-- | Uses `import lazy` so the admin dashboard stays out of the storefront's initial JS bundle.
module Routes.Admin (route) where

import Prelude

import Control.Promise (toAffE)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Aff (launchAff_, message, try)
import Effect.Class (liftEffect)
import Generated.Routes as Routes
import I18n (copy, locales)
import React.Basic (element)
import React.Basic.DOM as R
import React.Basic.Hooks (ReactComponent, reactComponent, useEffectOnce, useState')
import React.Basic.Hooks as React
import TanStack.Router
  ( CompiledRouteSpec
  , RouteApi
  , defaultRoute
  , defineRoute
  , emptyHeadMeta
  , localeOf
  , useLocale
  )
import lazy Admin.Dashboard as AdminDashboard

mkAdminPage :: RouteApi "/admin" () Unit () Unit -> Effect (ReactComponent {})
mkAdminPage _ = reactComponent "AdminLazyRoute" \_ -> React.do
  locale <- useLocale locales
  loaded /\ setLoaded <- useState' (Nothing :: Maybe { comp :: ReactComponent {} })
  loadErr /\ setLoadErr <- useState' (Nothing :: Maybe String)
  useEffectOnce do
    launchAff_ do
      res <- try do
        mkComp <- toAffE AdminDashboard.mkAdminDashboard
        liftEffect mkComp
      liftEffect case res of
        Right comp -> setLoaded (Just { comp })
        Left err -> setLoadErr (Just (message err))
    pure (pure unit)
  let text = copy locale
  pure case loaded of
    Just { comp } -> element comp {}
    Nothing ->
      R.div
        { className: "stack"
        , children:
            [ R.h1 { className: "page-title", children: [ R.text text.adminHeading ] }
            , R.section
                { className: "card"
                , children:
                    [ case loadErr of
                        Just err -> R.p { className: "alert alert-danger", children: [ R.text err ] }
                        Nothing -> R.p { className: "muted", children: [ R.text text.checkoutLoading ] }
                    ]
                }
            ]
        }

route :: CompiledRouteSpec
route = defineRoute Routes.admin defaultRoute
  { component = mkAdminPage
  , head = Just \{ localization } -> do
      let text = copy (localeOf locales localization)
      pure $ emptyHeadMeta { title = Just (text.adminHeading <> " — " <> text.siteName) }
  }
