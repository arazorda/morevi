-- | Shopping cart & Bank of Georgia checkout page (`/cart` and `/en/cart`).
-- | Cart lives in the browser (`localStorage`); server verifies prices and stock atomically on checkout.
module Routes.Cart (route) where

import Prelude

import Client.Api (CheckoutOutcomeDto(..), navigateExternal, submitCheckout)
import Client.Cart (CartEntry, cartTotalTetri, clearCart, loadCart, removeFromCart, setCartQuantity, subscribeCart)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (trim)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Generated.Routes as Routes
import I18n (Copy, copy, formatGelLocalized, localeToLangCode, locales)
import React.Basic.DOM as R
import React.Basic.DOM.Events (nativeEvent, targetValue)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (ReactComponent, reactComponent, useEffectOnce, useState')
import React.Basic.Hooks as React
import Web.Event.Event as Event
import TanStack.Router
  ( CompiledRouteSpec
  , RouteApi
  , defaultRoute
  , defineRoute
  , emptyHeadMeta
  , linkWith
  , localeOf
  , navigateTo
  , useHydrated
  , useLocale
  , useNavigate
  )

checkoutErrorMessage :: Copy -> { code :: String, message :: String } -> String
checkoutErrorMessage text err = case err.code of
  "price_changed" -> text.errPriceChanged
  "out_of_stock" -> text.errOutOfStock
  "product_unavailable" -> text.errUnavailable
  "invalid_email" -> text.errInvalidEmail
  "bank_unavailable" -> text.errBankUnavailable
  _ -> err.message

mkCartPage :: RouteApi "/cart" () Unit () Unit -> Effect (ReactComponent {})
mkCartPage _ = reactComponent "CartPage" \_ -> React.do
  locale <- useLocale locales
  hydrated <- useHydrated
  navigate <- useNavigate
  items /\ setItems <- useState' ([] :: Array CartEntry)
  email /\ setEmail <- useState' ""
  submitting /\ setSubmitting <- useState' false
  errMsg /\ setErrMsg <- useState' (Nothing :: Maybe String)
  resumeUrl /\ setResumeUrl <- useState' (Nothing :: Maybe String)
  useEffectOnce do
    loaded <- loadCart
    setItems loaded
    subscribeCart setItems
  let
    text = copy locale
    visibleItems = if hydrated then items else []
    totalTetri = cartTotalTetri visibleItems

    onSubmit = handler nativeEvent \ev -> do
      Event.preventDefault ev
      when (not submitting && not (Array.null visibleItems)) do
        if trim email == "" then
          setErrMsg (Just text.errInvalidEmail)
        else do
          setSubmitting true
          setErrMsg Nothing
          setResumeUrl Nothing
          let
            lines = map
              (\i -> { productId: i.productId, unitPriceTetri: i.priceTetri, quantity: i.quantity })
              visibleItems
          launchAff_ do
            res <- submitCheckout
              { customerEmail: trim email
              , language: localeToLangCode locale
              , lines
              }
            liftEffect do
              setSubmitting false
              case res of
                Left err ->
                  setErrMsg (Just (checkoutErrorMessage text err))
                Right (CheckoutRedirect r) -> do
                  if r.resumed then
                    setResumeUrl (Just r.paymentUrl)
                  else
                    navigateExternal r.paymentUrl
                Right (CheckoutAlreadySettled o) -> do
                  clearCart
                  launchAff_ (navigateTo navigate Routes.ordersToken { token: o.accessToken })

  pure $ R.div_
    [ R.h1 { className: "page-title", children: [ R.text text.cartHeading ] }
    , if Array.null visibleItems then
        R.section
          { className: "card"
          , children:
              [ R.p { className: "muted", children: [ R.text text.cartEmpty ] }
              , R.p_ [ linkWith Routes.index {} { className: "btn btn-primary" } [ R.text text.backToCatalogue ] ]
              ]
          }
      else
        R.div
          { className: "stack"
          , children:
              [ R.section
                  { className: "card"
                  , children:
                      [ R.table
                          { className: "table"
                          , children:
                              [ R.tbody_
                                  ( visibleItems <#> \item ->
                                      R.tr
                                        { key: item.productId
                                        , children:
                                            [ R.td_
                                                [ linkWith Routes.recordsSlug { slug: item.slug } { className: "record-link" }
                                                    [ R.text (item.artist <> " — " <> item.title) ]
                                                ]
                                            , R.td { className: "price", children: [ R.text (formatGelLocalized locale item.priceTetri) ] }
                                            , R.td_
                                                [ R.div
                                                    { className: "row"
                                                    , children:
                                                        [ R.button
                                                            { type: "button"
                                                            , className: "btn btn-sm"
                                                            , onClick: handler_ (void (setCartQuantity item.productId (item.quantity - 1)))
                                                            , children: [ R.text "−" ]
                                                            }
                                                        , R.span_ [ R.text (show item.quantity) ]
                                                        , R.button
                                                            { type: "button"
                                                            , className: "btn btn-sm"
                                                            , disabled: item.quantity >= item.stock
                                                            , onClick: handler_ (void (setCartQuantity item.productId (item.quantity + 1)))
                                                            , children: [ R.text "+" ]
                                                            }
                                                        ]
                                                    }
                                                ]
                                            , R.td_
                                                [ R.button
                                                    { type: "button"
                                                    , className: "btn btn-sm btn-danger"
                                                    , onClick: handler_ (void (removeFromCart item.productId))
                                                    , children: [ R.text text.removeItem ]
                                                    }
                                                ]
                                            ]
                                        }
                                  )
                              ]
                          }
                      , R.div
                          { className: "row-between"
                          , children:
                              [ R.span { className: "muted", children: [ R.text text.pickupMethodLabel ] }
                              , R.span { className: "badge badge-ok", children: [ R.text text.pickupFree ] }
                              ]
                          }
                      , R.div
                          { className: "row-between"
                          , children:
                              [ R.strong_ [ R.text text.totalLabel ]
                              , R.span { className: "price", children: [ R.text (formatGelLocalized locale totalTetri) ] }
                              ]
                          }
                      ]
                  }
              , R.section
                  { className: "card"
                  , children:
                      [ R.form
                          { className: "stack"
                          , onSubmit
                          , children:
                              [ R.div
                                  { className: "field"
                                  , children:
                                      [ R.label { htmlFor: "checkout-email", children: [ R.text text.emailLabel ] }
                                      , R.input
                                          { id: "checkout-email"
                                          , type: "email"
                                          , required: true
                                          , className: "input"
                                          , value: email
                                          , placeholder: text.emailPlaceholder
                                          , onChange: handler targetValue \mVal ->
                                              case mVal of
                                                Just v -> setEmail v
                                                Nothing -> pure unit
                                          }
                                      ]
                                  }
                              , R.p { className: "muted", children: [ R.text text.checkoutNote ] }
                              , case errMsg of
                                  Nothing -> mempty
                                  Just msg -> R.div { className: "notice notice-danger", children: [ R.text msg ] }
                              , case resumeUrl of
                                  Nothing -> mempty
                                  Just url ->
                                    R.div
                                      { className: "notice notice-warn row-between"
                                      , children:
                                          [ R.span_ [ R.text text.stateAwaitingPayment ]
                                          , R.a { href: url, className: "btn btn-primary btn-sm", children: [ R.text text.continuePaying ] }
                                          ]
                                      }
                              , R.div_
                                  [ R.button
                                      { type: "submit"
                                      , className: "btn btn-primary"
                                      , disabled: submitting
                                      , children: [ R.text (if submitting then text.checkoutLoading else text.payWithBog) ]
                                      }
                                  ]
                              ]
                          }
                      ]
                  }
              ]
          }
    ]

route :: CompiledRouteSpec
route = defineRoute Routes.cart defaultRoute
  { component = mkCartPage
  , head = Just \{ localization } -> do
      let text = copy (localeOf locales localization)
      pure $ emptyHeadMeta { title = Just (text.cartHeading <> " — " <> text.siteName) }
  }
