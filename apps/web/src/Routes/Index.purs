module Routes.Index (route) where

import Prelude

import Catalogue.Cache (publicCacheHeadersObject)
import Catalogue.Types (CatalogueCategory, RecordSummary)
import Client.Cart (addToCart)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), contains, replaceAll, toLower, trim)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Aff (throwError)
import Effect.Exception (error)
import Foreign.Object as Object
import Functions.Catalogue (getCatalogue)
import Generated.Routes as Routes
import I18n (copy, formatGelLocalized, getSiteOrigin, locales, localizedCondition)
import React.Basic.DOM as R
import React.Basic.DOM.Events (targetValue)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (ReactComponent, reactComponent, useEffect, useState')
import React.Basic.Hooks as React
import Routes.IndexSearch (Search)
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
  , useSearch
  )
import TanStack.Start (callServerFn, serverFnToRouteOutcome)

collectUniqueCategories :: Array RecordSummary -> Array { slug :: String, name :: String, count :: Int }
collectUniqueCategories records =
  foldl addRecord [] records
  where
  addRecord acc rec = foldl addCat acc rec.categories
  addCat acc (cat :: CatalogueCategory) =
    if Array.any (\c -> c.slug == cat.slug) acc then
      map (\c -> if c.slug == cat.slug then c { count = c.count + 1 } else c) acc
    else
      Array.snoc acc { slug: cat.slug, name: cat.name, count: 1 }

foldDiacritics :: String -> String
foldDiacritics =
  toLower
    >>> replaceAll (Pattern "á") (Replacement "a")
    >>> replaceAll (Pattern "à") (Replacement "a")
    >>> replaceAll (Pattern "â") (Replacement "a")
    >>> replaceAll (Pattern "ä") (Replacement "a")
    >>> replaceAll (Pattern "ã") (Replacement "a")
    >>> replaceAll (Pattern "å") (Replacement "a")
    >>> replaceAll (Pattern "é") (Replacement "e")
    >>> replaceAll (Pattern "è") (Replacement "e")
    >>> replaceAll (Pattern "ê") (Replacement "e")
    >>> replaceAll (Pattern "ë") (Replacement "e")
    >>> replaceAll (Pattern "í") (Replacement "i")
    >>> replaceAll (Pattern "ì") (Replacement "i")
    >>> replaceAll (Pattern "î") (Replacement "i")
    >>> replaceAll (Pattern "ï") (Replacement "i")
    >>> replaceAll (Pattern "ó") (Replacement "o")
    >>> replaceAll (Pattern "ò") (Replacement "o")
    >>> replaceAll (Pattern "ô") (Replacement "o")
    >>> replaceAll (Pattern "ö") (Replacement "o")
    >>> replaceAll (Pattern "õ") (Replacement "o")
    >>> replaceAll (Pattern "ø") (Replacement "o")
    >>> replaceAll (Pattern "ú") (Replacement "u")
    >>> replaceAll (Pattern "ù") (Replacement "u")
    >>> replaceAll (Pattern "û") (Replacement "u")
    >>> replaceAll (Pattern "ü") (Replacement "u")
    >>> replaceAll (Pattern "ñ") (Replacement "n")
    >>> replaceAll (Pattern "ç") (Replacement "c")
    >>> replaceAll (Pattern "ý") (Replacement "y")
    >>> replaceAll (Pattern "ÿ") (Replacement "y")
    >>> replaceAll (Pattern "š") (Replacement "s")
    >>> replaceAll (Pattern "ž") (Replacement "z")
    >>> replaceAll (Pattern "č") (Replacement "c")
    >>> replaceAll (Pattern "ł") (Replacement "l")
    >>> replaceAll (Pattern "ß") (Replacement "ss")

matchesQuery :: String -> RecordSummary -> Boolean
matchesQuery raw rec =
  let
    needle = foldDiacritics (trim raw)
  in
    if needle == "" then
      true
    else
      let
        haystack = foldDiacritics (rec.artist <> " " <> rec.title <> " " <> rec.label <> " " <> rec.catno)
      in
        contains (Pattern needle) haystack

mkIndexPage :: RouteApi "/" () Search () (Array RecordSummary) -> Effect (ReactComponent {})
mkIndexPage api = reactComponent "CataloguePage" \_ -> React.do
  records <- useLoaderData api
  urlSearch <- useSearch api
  locale <- useLocale locales
  queryInput /\ setQueryInput <- useState' (fromMaybe "" urlSearch.q)
  selectedCategory /\ setSelectedCategory <- useState' urlSearch.category
  addedId /\ setAddedId <- useState' (Nothing :: Maybe String)
  useEffect (urlSearch.q /\ urlSearch.category) do
    setQueryInput (fromMaybe "" urlSearch.q)
    setSelectedCategory urlSearch.category
    pure (pure unit)
  let
    text = copy locale
    categories = collectUniqueCategories records
    activeCategory = selectedCategory
    filteredRecords = Array.filter
      ( \rec ->
          matchesQuery queryInput rec
            && case activeCategory of
              Nothing -> true
              Just slug -> Array.any (\c -> c.slug == slug) rec.categories
      )
      records
    hasFilters = trim queryInput /= "" || activeCategory /= Nothing

    handleAdd rec = do
      _ <- addToCart
        { productId: rec.id
        , slug: rec.slug
        , artist: rec.artist
        , title: rec.title
        , coverImageUrl: rec.coverImageUrl
        , priceTetri: rec.priceTetri
        , stock: rec.stock
        , quantity: 1
        }
      setAddedId (Just rec.id)
  pure $ R.div_
    [ R.div
        { className: "page-header"
        , children:
            [ R.div_
                [ R.h1 { className: "page-title", children: [ R.text text.catalogueHeading ] }
                , R.p { className: "muted", children: [ R.text text.catalogueSubheading ] }
                ]
            ]
        }
    , R.div
        { className: "search-bar"
        , children:
            [ R.input
                { type: "search"
                , className: "input search-input"
                , value: queryInput
                , placeholder: text.searchPlaceholder
                , onChange: handler targetValue \mVal ->
                    case mVal of
                      Just v -> setQueryInput v
                      Nothing -> pure unit
                }
            , if hasFilters then
                R.button
                  { type: "button"
                  , className: "btn btn-sm"
                  , onClick: handler_ do
                      setQueryInput ""
                      setSelectedCategory Nothing
                  , children: [ R.text text.clearFilters ]
                  }
              else
                mempty
            ]
        }
    , if Array.null categories then
        mempty
      else
        R.div
          { className: "chip-row"
          , children:
              [ R.button
                  { type: "button"
                  , className: if activeCategory == Nothing then "chip chip-active" else "chip"
                  , onClick: handler_ (setSelectedCategory Nothing)
                  , children: [ R.text (text.allCategories <> " (" <> show (Array.length records) <> ")") ]
                  }
              ]
                <> map
                  ( \cat ->
                      R.button
                        { key: cat.slug
                        , type: "button"
                        , className: if activeCategory == Just cat.slug then "chip chip-active" else "chip"
                        , onClick: handler_ (setSelectedCategory (Just cat.slug))
                        , children: [ R.text (cat.name <> " (" <> show cat.count <> ")") ]
                        }
                  )
                  categories
          }
    , if Array.null records then
        R.section { className: "card", children: [ R.p { className: "muted", children: [ R.text text.catalogueEmpty ] } ] }
      else if Array.null filteredRecords then
        R.section { className: "card", children: [ R.p { className: "muted", children: [ R.text text.catalogueNoMatches ] } ] }
      else
        R.div
          { className: "record-grid"
          , children: filteredRecords <#> \rec ->
              let
                inStock = rec.stock > 0
                isJustAdded = addedId == Just rec.id
                condText = localizedCondition locale rec.condition
              in
                R.article
                  { key: rec.slug
                  , className: "record-card"
                  , children:
                      [ linkWith Routes.recordsSlug { slug: rec.slug } { className: "cover-frame" }
                          [ if rec.coverImageUrl /= "" then
                              R.img
                                { src: rec.coverImageUrl
                                , alt: rec.artist <> " — " <> rec.title
                                , className: "cover-img"
                                }
                            else
                              R.div { className: "vinyl-placeholder" }
                          ]
                      , R.div
                          { className: "record-body"
                          , children:
                              [ linkWith Routes.recordsSlug { slug: rec.slug } { className: "record-link" }
                                  [ R.text (rec.artist <> " — " <> rec.title) ]
                              , R.div
                                  { className: "muted"
                                  , children:
                                      [ R.text
                                          ( text.labelPrefix
                                              <> rec.label
                                              <> if rec.catno /= "" then " · " <> rec.catno else ""
                                          )
                                      ]
                                  }
                              , R.div
                                  { className: "row"
                                  , children:
                                      [ if condText /= "" then
                                          R.span { className: "badge", children: [ R.text condText ] }
                                        else
                                          mempty
                                      , if rec.stock == 1 then
                                          R.span { className: "badge badge-warn", children: [ R.text text.lastCopy ] }
                                        else if not inStock then
                                          R.span { className: "badge badge-danger", children: [ R.text text.outOfStock ] }
                                        else
                                          mempty
                                      ]
                                  }
                              , R.div
                                  { className: "record-footer"
                                  , children:
                                      [ R.span { className: "price", children: [ R.text (formatGelLocalized locale rec.priceTetri) ] }
                                      , R.button
                                          { type: "button"
                                          , className: if isJustAdded then "btn btn-sm" else "btn btn-primary btn-sm"
                                          , disabled: not inStock
                                          , onClick: handler_ (handleAdd rec)
                                          , children: [ R.text (if not inStock then text.outOfStock else if isJustAdded then text.addedToCart else text.addToCart) ]
                                          }
                                      ]
                                  }
                              ]
                          }
                      ]
                  }
          }
    ]

route :: CompiledRouteSpec
route = defineRoute Routes.index defaultRoute
  { component = mkIndexPage
  -- Public CDN-cached catalogue list: filters live on the client so CDN hit rate stays high.
  , loader = Just \_ -> do
      res <- callServerFn getCatalogue unit
      case serverFnToRouteOutcome res of
        Right outcome -> pure outcome
        Left err -> throwError (error (show err))
  , headers = Just \{ loaderData } -> case loaderData of
      Just _ -> publicCacheHeadersObject
        { cdnMaxAge: 3600
        , staleWhileRevalidate: 86400
        , tags: [ "catalogue" ]
        }
      Nothing -> Object.empty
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
