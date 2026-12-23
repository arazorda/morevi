-- | Customer order status & Bank of Georgia return page (`/orders/$token` and `/en/orders/$token`).
-- | Reconciles with Bank of Georgia when `?reconcile=1` is present or when refreshing status.
module Routes.Orders.ParamToken (route) where

import Prelude

import Client.Api (OrderDto, fetchOrderByToken)
import Client.Cart (clearCart)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Generated.Routes as Routes
import I18n (copy, formatGelLocalized, locales, localizedOrderState)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (ReactComponent, reactComponent, useEffect, useState')
import React.Basic.Hooks as React
import Routes.Orders.ParamTokenSearch (Search)
import TanStack.Router
  ( CompiledRouteSpec
  , RouteApi
  , defaultRoute
  , defineRoute
  , emptyHeadMeta
  , linkWith
  , localeOf
  , useLocale
  , useParams
  , useSearch
  )

stateBadgeClass :: String -> String
stateBadgeClass = case _ of
  "paid" -> "badge badge-ok"
  "ready" -> "badge badge-ok"
  "picked_up" -> "badge badge-ok"
  "awaiting_bank_order" -> "badge badge-warn"
  "awaiting_payment" -> "badge badge-warn"
  "refund_wanted" -> "badge badge-warn"
  "refund_requested" -> "badge badge-warn"
  "refund_done" -> "badge"
  _ -> "badge badge-danger"

mkOrderPage :: RouteApi "/orders/$token" (token :: String) Search () Unit -> Effect (ReactComponent {})
mkOrderPage api = reactComponent "OrderStatusPage" \_ -> React.do
  params <- useParams api
  search <- useSearch api
  locale <- useLocale locales
  loading /\ setLoading <- useState' true
  order /\ setOrder <- useState' (Nothing :: Maybe OrderDto)
  errMsg /\ setErrMsg <- useState' (Nothing :: Maybe String)
  let
    text = copy locale
    shouldReconcile = search.reconcile == Just "1"

    loadOrder :: Boolean -> Effect Unit
    loadOrder doReconcile = do
      setLoading true
      setErrMsg Nothing
      launchAff_ do
        res <- fetchOrderByToken { token: params.token, reconcile: doReconcile }
        liftEffect do
          setLoading false
          case res of
            Left err -> setErrMsg (Just (if err.code == "order_not_found" then text.orderNotFound else err.message))
            Right o -> do
              setOrder (Just o)
              when (o.state == "paid" || o.state == "ready" || o.state == "picked_up") clearCart

  useEffect (params.token /\ shouldReconcile) do
    loadOrder shouldReconcile
    pure (pure unit)

  pure $ R.div_
    [ R.p_ [ linkWith Routes.index {} { className: "nav-link" } [ R.text text.backToCatalogue ] ]
    , R.section
        { className: "card stack"
        , children:
            [ R.div
                { className: "row-between"
                , children:
                    [ R.h1 { className: "page-title", children: [ R.text text.orderHeading ] }
                    , R.button
                        { type: "button"
                        , className: "btn btn-sm"
                        , disabled: loading
                        , onClick: handler_ (loadOrder true)
                        , children: [ R.text text.orderRefresh ]
                        }
                    ]
                }
            , if loading && order == Nothing then
                R.p { className: "muted", children: [ R.text text.orderCheckingBank ] }
              else case errMsg of
                Just msg -> R.div { className: "notice notice-danger", children: [ R.text msg ] }
                Nothing -> case order of
                  Nothing -> R.p { className: "muted", children: [ R.text text.orderNotFound ] }
                  Just o ->
                    R.div
                      { className: "stack"
                      , children:
                          [ R.div
                              { className: "meta-grid"
                              , children:
                                  [ R.div
                                      { className: "meta-item"
                                      , children:
                                          [ R.span { className: "meta-label", children: [ R.text text.orderNumberLabel ] }
                                          , R.strong_ [ R.text o.orderNumber ]
                                          ]
                                      }
                                  , R.div
                                      { className: "meta-item"
                                      , children:
                                          [ R.span { className: "meta-label", children: [ R.text text.orderStatusLabel ] }
                                          , R.span { className: stateBadgeClass o.state, children: [ R.text (localizedOrderState locale o.state) ] }
                                          ]
                                      }
                                  , R.div
                                      { className: "meta-item"
                                      , children:
                                          [ R.span { className: "meta-label", children: [ R.text text.totalLabel ] }
                                          , R.span { className: "price", children: [ R.text (formatGelLocalized locale o.totalTetri) ] }
                                          ]
                                      }
                                  ]
                              }
                          , case o.paymentUrl of
                              Just url | url /= "" ->
                                R.div
                                  { className: "notice notice-warn row-between"
                                  , children:
                                      [ R.span_ [ R.text text.stateAwaitingPayment ]
                                      , R.a { href: url, className: "btn btn-primary btn-sm", children: [ R.text text.continuePaying ] }
                                      ]
                                  }
                              _ -> mempty
                          , if o.state == "paid" || o.state == "ready" then
                              R.p { className: "notice notice-ok", children: [ R.text text.orderPickupHint ] }
                            else
                              mempty
                          , R.h2_ [ R.text text.orderItemsHeading ]
                          , R.table
                              { className: "table"
                              , children:
                                  [ R.tbody_
                                      ( o.lines <#> \l ->
                                          R.tr
                                            { key: l.productId
                                            , children:
                                                [ R.td_ [ R.text l.productId ]
                                                , R.td_ [ R.text ("× " <> show l.quantity) ]
                                                , R.td { className: "price", children: [ R.text (formatGelLocalized locale (l.unitPriceTetri * l.quantity)) ] }
                                                ]
                                            }
                                      )
                                  ]
                              }
                          ]
                      }
            ]
        }
    ]

route :: CompiledRouteSpec
route = defineRoute Routes.ordersToken defaultRoute
  { component = mkOrderPage
  , head = Just \{ localization } -> do
      let text = copy (localeOf locales localization)
      pure $ emptyHeadMeta { title = Just (text.orderHeading <> " — " <> text.siteName) }
  }
