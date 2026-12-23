module Routes.Records.ParamSlug (route) where

import Prelude

import Catalogue.Cache (publicCacheHeadersObject)
import Catalogue.Types (RecordDetail)
import Client.Api (extractYouTubeVideoId)
import Client.Cart (addToCart)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), stripSuffix)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Aff (throwError)
import Effect.Exception (error)
import Foreign.Object as Object
import Functions.Catalogue (getRecord)
import Generated.Routes as Routes
import I18n (Locale(..), copy, formatGelLocalized, getSiteOrigin, locales, localizedCondition)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (ReactComponent, reactComponent, useEffect, useState')
import React.Basic.Hooks as React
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

mkRecordPage :: RouteApi "/records/$slug" (slug :: String) Unit () RecordDetail -> Effect (ReactComponent {})
mkRecordPage api = reactComponent "RecordDetailPage" \_ -> React.do
  rec <- useLoaderData api
  locale <- useLocale locales
  let
    gallery =
      if Array.null rec.imageUrls then
        if rec.coverImageUrl /= "" then [ rec.coverImageUrl ] else []
      else
        rec.imageUrls
    defaultImg = fromMaybe rec.coverImageUrl (Array.head gallery)
  activeImage /\ setActiveImage <- useState' defaultImg
  activeVideoId /\ setActiveVideoId <- useState' (Nothing :: Maybe String)
  added /\ setAdded <- useState' false
  useEffect rec.id do
    setActiveImage defaultImg
    setActiveVideoId Nothing
    setAdded false
    pure (pure unit)
  let
    text = copy locale
    description = case locale of
      Georgian -> if rec.descriptionKa /= "" then rec.descriptionKa else rec.descriptionEn
      English -> if rec.descriptionEn /= "" then rec.descriptionEn else rec.descriptionKa
    inStock = rec.stock > 0
    stockBadge =
      if rec.stock == 1 then
        R.span { className: "badge badge-warn", children: [ R.text text.lastCopy ] }
      else if inStock then
        R.span { className: "badge badge-ok", children: [ R.text (text.stockPrefix <> show rec.stock) ] }
      else
        R.span { className: "badge badge-danger", children: [ R.text text.outOfStock ] }
    condText = localizedCondition locale rec.condition
    sleeveText = localizedCondition locale rec.sleeveCondition

    metaCell lbl val =
      if val == "" then mempty
      else
        R.div
          { className: "meta-item"
          , children:
              [ R.span { className: "meta-label", children: [ R.text lbl ] }
              , R.span_ [ R.text val ]
              ]
          }

    onAdd = do
      _ <- addToCart
        { productId: rec.id
        , slug: rec.slug
        , artist: rec.artist
        , title: rec.title
        , coverImageUrl: defaultImg
        , priceTetri: rec.priceTetri
        , stock: rec.stock
        , quantity: 1
        }
      setAdded true

  pure $ R.div_
    [ R.p_ [ linkWith Routes.index {} { className: "nav-link" } [ R.text text.backToCatalogue ] ]
    , R.article
        { className: "card"
        , children:
            [ R.div
                { className: "detail-grid"
                , children:
                    [ R.div_
                        [ R.div
                            { className: "cover-frame"
                            , children:
                                [ if activeImage /= "" then
                                    R.img
                                      { src: activeImage
                                      , alt: rec.artist <> " — " <> rec.title
                                      , className: "cover-img"
                                      }
                                  else
                                    R.div { className: "vinyl-placeholder" }
                                ]
                            }
                        , if Array.length gallery > 1 then
                            R.div
                              { className: "thumb-row"
                              , children: gallery <#> \imgUrl ->
                                  R.button
                                    { key: imgUrl
                                    , type: "button"
                                    , className: if activeImage == imgUrl then "thumb-btn thumb-btn-active" else "thumb-btn"
                                    , onClick: handler_ (setActiveImage imgUrl)
                                    , children:
                                        [ R.img { src: imgUrl, alt: rec.title, className: "cover-img" } ]
                                    }
                              }
                          else
                            mempty
                        ]
                    , R.div
                        { className: "stack"
                        , children:
                            [ R.h1 { className: "page-title", children: [ R.text (rec.artist <> " — " <> rec.title) ] }
                            , R.div
                                { className: "row"
                                , children:
                                    [ R.span { className: "price", children: [ R.text (formatGelLocalized locale rec.priceTetri) ] }
                                    , stockBadge
                                    ]
                                }
                            , R.div
                                { className: "row"
                                , children:
                                    [ R.button
                                        { type: "button"
                                        , className: "btn btn-primary"
                                        , disabled: not inStock
                                        , onClick: handler_ onAdd
                                        , children: [ R.text (if not inStock then text.outOfStock else if added then text.addedToCart else text.addToCart) ]
                                        }
                                    , if added then
                                        linkWith Routes.cart {} { className: "btn" } [ R.text text.cartLink ]
                                      else
                                        mempty
                                    ]
                                }
                            , R.div
                                { className: "meta-grid"
                                , children:
                                    [ metaCell (fromMaybe text.labelPrefix (stripSuffix (Pattern ": ") text.labelPrefix)) rec.label
                                    , metaCell text.catnoLabel rec.catno
                                    , metaCell text.yearLabel (fromMaybe "" (map show rec.year))
                                    , metaCell text.countryLabel rec.country
                                    , metaCell text.formatLabel rec.format
                                    , metaCell text.conditionLabelText condText
                                    , metaCell text.sleeveConditionLabel sleeveText
                                    ]
                                }
                            , if not (Array.null rec.categories) then
                                R.div
                                  { className: "chip-row"
                                  , children: rec.categories <#> \cat ->
                                      R.span { key: cat.slug, className: "badge", children: [ R.text cat.name ] }
                                  }
                              else
                                mempty
                            , if description /= "" then R.p_ [ R.text description ] else mempty
                            ]
                        }
                    ]
                }
            ]
        }
    , if Array.null rec.tracks then
        mempty
      else
        R.section
          { className: "card"
          , children:
              [ R.h2_ [ R.text text.tracklistHeading ]
              , R.table
                  { className: "tracklist"
                  , children:
                      [ R.tbody_
                          ( Array.mapWithIndex
                              ( \idx tr ->
                                  if tr.trackType == Just "heading" then
                                    R.tr
                                      { key: show idx
                                      , className: "track-heading"
                                      , children: [ R.td { colSpan: 4, children: [ R.text tr.title ] } ]
                                      }
                                  else
                                    let
                                      mVid = tr.youtubeUrl >>= extractYouTubeVideoId
                                      isOpen = mVid /= Nothing && mVid == activeVideoId
                                    in
                                      R.tr
                                        { key: show idx
                                        , children:
                                            [ R.td_ [ R.text tr.position ]
                                            , R.td_ [ R.text tr.title ]
                                            , R.td { className: "muted", children: [ R.text tr.duration ] }
                                            , R.td_
                                                [ case mVid of
                                                    Just vid ->
                                                      R.button
                                                        { type: "button"
                                                        , className: "btn btn-sm"
                                                        , onClick: handler_ (setActiveVideoId (if isOpen then Nothing else Just vid))
                                                        , children: [ R.text (if isOpen then text.hidePreview else text.previewVideo) ]
                                                        }
                                                    Nothing ->
                                                      case tr.youtubeUrl of
                                                        Just url | url /= "" ->
                                                          R.a
                                                            { href: url
                                                            , target: "_blank"
                                                            , rel: "noopener noreferrer"
                                                            , className: "btn btn-sm"
                                                            , children: [ R.text text.previewVideo ]
                                                            }
                                                        _ -> mempty
                                                ]
                                            ]
                                        }
                              )
                              rec.tracks
                          )
                      ]
                  }
              , case activeVideoId of
                  Nothing -> mempty
                  Just vid ->
                    R.iframe
                      { className: "video-embed"
                      , src: "https://www.youtube-nocookie.com/embed/" <> vid
                      , title: rec.title
                      , allow: "accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture"
                      }
              ]
          }
    ]

route :: CompiledRouteSpec
route = defineRoute Routes.recordsSlug defaultRoute
  { component = mkRecordPage
  , loader = Just \{ params } -> do
      res <- callServerFn getRecord { slug: params.slug }
      case serverFnToRouteOutcome res of
        Right outcome -> pure outcome
        Left err -> throwError (error (show err))
  , headers = Just \{ loaderData } -> case loaderData of
      Just rec -> publicCacheHeadersObject
        { cdnMaxAge: 3600
        , staleWhileRevalidate: 86400
        , tags: [ "product:" <> rec.id, "catalogue" ]
        }
      Nothing -> Object.empty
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
