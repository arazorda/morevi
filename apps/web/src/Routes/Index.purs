module Routes.Index (route) where

import Prelude

import Data.Array (null)
import Data.Either (Either(..))
import Data.Int (rem)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (throwError)
import Effect.Exception (error)
import Functions.Catalogue (getCatalogue)
import Generated.Routes as Routes
import I18n (copy, getSiteOrigin, locales)
import React.Basic.DOM as R
import React.Basic.Hooks (ReactComponent, reactComponent)
import React.Basic.Hooks as React
import Server.Database (RecordSummary)
import TanStack.Router
  ( CompiledRouteSpec
  , RouteApi
  , alternateLinks
  , canonicalLink
  , defaultRoute
  , defineRoute
  , emptyHeadMeta
  , linkWith
  , localeOf
  , localizedHref
  , useLoaderData
  , useLocale
  )
import TanStack.Start (callServerFn, serverFnToRouteOutcome)

formatGel :: Int -> String -> String
formatGel tetri currency =
  let
    lari = tetri / 100
    cents = tetri `rem` 100
    centsStr = if cents < 10 then "0" <> show cents else show cents
  in
    show lari <> "." <> centsStr <> " " <> currency

mkIndexPage :: RouteApi "/" () Unit () (Array RecordSummary) -> Effect (ReactComponent {})
mkIndexPage api = reactComponent "CataloguePage" \_ -> React.do
  records <- useLoaderData api
  locale <- useLocale locales
  let text = copy locale
  pure $ R.div_
    [ R.section
        { className: "card"
        , children:
            [ R.h1_ [ R.text text.catalogueHeading ]
            , R.p { className: "muted", children: [ R.text text.tagline ] }
            , if null records then
                R.p { className: "muted", children: [ R.text text.catalogueEmpty ] }
              else
                R.ul
                  { className: "record-list"
                  , children: records <#> \rec ->
                      R.li
                        { key: rec.slug
                        , className: "record-item"
                        , children:
                            [ R.div_
                                [ linkWith Routes.recordsSlug { slug: rec.slug } { className: "record-link" }
                                    [ R.text (rec.artist <> " — " <> rec.title) ]
                                , R.div { className: "muted", children: [ R.text (text.labelPrefix <> rec.label) ] }
                                ]
                            , R.span { className: "price", children: [ R.text (formatGel rec.priceTetri text.currency) ] }
                            ]
                        }
                  }
            ]
        }
    , R.section
        { className: "card"
        , children:
            [ R.h2_ [ R.text text.skeletonHeading ]
            , R.p { className: "muted", children: [ R.text text.skeletonNote ] }
            ]
        }
    ]

route :: CompiledRouteSpec
route = defineRoute Routes.index defaultRoute
  { component = mkIndexPage
  , loader = Just \_ -> do
      res <- callServerFn getCatalogue unit
      case serverFnToRouteOutcome res of
        Right outcome -> pure outcome
        Left err -> throwError (error (show err))
  , head = Just \{ localization } -> do
      origin <- getSiteOrigin
      let
        locale = localeOf locales localization
        text = copy locale
        canonicalUrl = origin <> localizedHref locales locale localization
      pure $ emptyHeadMeta
        { title = Just (text.catalogueHeading <> " — " <> text.siteName)
        , links = [ canonicalLink canonicalUrl ] <> alternateLinks locales { origin } localization
        }
  }
