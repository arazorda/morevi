module Routes.Root (route) where

import Prelude

import Client.Cart (cartCount, loadCart, subscribeCart)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Generated.Routes as Routes
import I18n (Locale(..), copy, getSiteOrigin, locales)
import React.Basic.DOM as R
import React.Basic.Hooks (ReactComponent, reactComponent, useEffectOnce, useState')
import React.Basic.Hooks as React
import TanStack.Router
  ( ActiveLinkProps
  , ActiveOptions
  , CompiledRouteSpec
  , PreloadStrategy(..)
  , activeLinkProps
  , activeOptions
  , alternateLinks
  , defaultRootRoute
  , defineRootRoute
  , emptyHeadMeta
  , headContent
  , linkWith
  , localeCode
  , localeOf
  , localizedHref
  , metaCharSet
  , metaName
  , outlet
  , scripts
  , useHydrated
  , useLocale
  , useLocalization
  )

navLinkProps
  :: { className :: String
     , activeProps :: ActiveLinkProps
     , activeOptions :: ActiveOptions
     , preload :: PreloadStrategy
     }
navLinkProps =
  { className: "nav-link"
  , activeProps: activeLinkProps { className: "nav-link nav-link-active" }
  , activeOptions: activeOptions { exact: true }
  , preload: PreloadIntent
  }

rootComponent :: Effect (ReactComponent {})
rootComponent = reactComponent "MoreviRoot" \_ -> React.do
  localization <- useLocalization
  hydrated <- useHydrated
  badgeCount /\ setBadgeCount <- useState' 0
  useEffectOnce do
    items <- loadCart
    setBadgeCount (cartCount items)
    subscribeCart (\next -> setBadgeCount (cartCount next))
  let
    locale = localeOf locales localization
    text = copy locale
    otherLocale = case locale of
      Georgian -> English
      English -> Georgian
    shownCount = if hydrated then badgeCount else 0
  pure $ R.html
    { lang: localeCode locales locale
    , children:
        [ R.head_ [ headContent ]
        , R.body_
            [ R.header
                { className: "site-header"
                , children:
                    [ R.div
                        { className: "header-inner"
                        , children:
                            [ linkWith Routes.index {} { className: "brand" }
                                [ R.span { className: "brand-dot" }
                                , R.text text.siteName
                                ]
                            , R.nav
                                { className: "site-nav"
                                , children:
                                    [ linkWith Routes.index {} navLinkProps [ R.text text.homeLink ]
                                    , linkWith Routes.cart {} navLinkProps
                                        [ R.text text.cartLink
                                        , if shownCount > 0 then
                                            R.span { className: "cart-badge", children: [ R.text (show shownCount) ] }
                                          else
                                            mempty
                                        ]
                                    , linkWith Routes.profile {} navLinkProps [ R.text text.profileLink ]
                                    , R.a
                                        { className: "nav-link"
                                        , href: localizedHref locales otherLocale localization
                                        , hrefLang: localeCode locales otherLocale
                                        , lang: localeCode locales otherLocale
                                        , children: [ R.text text.otherLanguage ]
                                        }
                                    ]
                                }
                            ]
                        }
                    ]
                }
            , R.main
                { className: "page-shell"
                , children: [ outlet ]
                }
            , R.footer
                { className: "site-footer"
                , children: [ R.text text.footerPickupNote ]
                }
            , scripts
            ]
        ]
    }

route :: CompiledRouteSpec
route = defineRootRoute Routes.root defaultRootRoute
  { component = \_ -> rootComponent
  , head = Just \{ localization } -> do
      origin <- getSiteOrigin
      let text = copy (localeOf locales localization)
      pure $ emptyHeadMeta
        { title = Just text.siteName
        , meta =
            [ metaCharSet "utf-8"
            , metaName "viewport" "width=device-width, initial-scale=1"
            , metaName "description" text.tagline
            ]
        , links = alternateLinks locales { origin } localization
        }
  , notFoundComponent = Just $ reactComponent "MoreviNotFound" \_ -> React.do
      text <- copy <$> useLocale locales
      pure $ R.section
        { className: "card"
        , children:
            [ R.h1_ [ R.text text.notFoundHeading ]
            , R.p { className: "muted", children: [ R.text text.notFoundBody ] }
            , R.p_ [ linkWith Routes.index {} { className: "record-link" } [ R.text text.backToCatalogue ] ]
            ]
        }
  }
