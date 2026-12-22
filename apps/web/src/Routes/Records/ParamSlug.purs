module Routes.Records.ParamSlug (route) where

import Prelude

import Data.Either (Either(..))
import Data.Int (rem)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (throwError)
import Effect.Exception (error)
import Functions.Catalogue (getRecord)
import Generated.Routes as Routes
import I18n (Locale(..), copy, getSiteOrigin, locales)
import React.Basic.DOM as R
import React.Basic.Hooks (ReactComponent, reactComponent)
import React.Basic.Hooks as React
import Server.Database (RecordDetail)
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
  , metaName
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

mkRecordPage :: RouteApi "/records/$slug" (slug :: String) Unit () RecordDetail -> Effect (ReactComponent {})
mkRecordPage api = reactComponent "RecordDetailPage" \_ -> React.do
  rec <- useLoaderData api
  locale <- useLocale locales
  let
    text = copy locale
    description = case locale of
      Georgian -> rec.descriptionKa
      English -> rec.descriptionEn
    stockText =
      if rec.stock > 0 then text.stockPrefix <> show rec.stock
      else text.outOfStock
  pure $ R.article
    { className: "card"
    , children:
        [ R.h1_ [ R.text (rec.artist <> " — " <> rec.title) ]
        , R.p { className: "muted", children: [ R.text (text.labelPrefix <> rec.label) ] }
        , R.p_ [ R.text description ]
        , R.p { className: "price", children: [ R.text (text.pricePrefix <> formatGel rec.priceTetri text.currency) ] }
        , R.p { className: "muted", children: [ R.text stockText ] }
        , R.p_ [ linkWith Routes.index {} { className: "record-link" } [ R.text text.backToCatalogue ] ]
        ]
    }

route :: CompiledRouteSpec
route = defineRoute Routes.recordsSlug defaultRoute
  { component = mkRecordPage
  , loader = Just \{ params } -> do
      res <- callServerFn getRecord { slug: params.slug }
      case serverFnToRouteOutcome res of
        Right outcome -> pure outcome
        Left err -> throwError (error (show err))
  , head = Just \{ loaderData, params, localization } -> do
      origin <- getSiteOrigin
      let
        locale = localeOf locales localization
        text = copy locale
        canonicalUrl = origin <> localizedHref locales locale localization
        pageTitle = case loaderData of
          Just rec -> rec.artist <> " — " <> rec.title <> " | " <> text.siteName
          Nothing -> params.slug <> " | " <> text.siteName
        descMeta = case loaderData of
          Just rec ->
            [ metaName "description" case locale of
                Georgian -> rec.descriptionKa
                English -> rec.descriptionEn
            ]
          Nothing -> []
      pure $ emptyHeadMeta
        { title = Just pageTitle
        , meta = descMeta
        , links = [ canonicalLink canonicalUrl ] <> alternateLinks locales { origin } localization
        }
  }
