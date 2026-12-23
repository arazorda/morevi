-- | Passwordless OTP login & customer order history page (`/profile` and `/en/profile`).
module Routes.Profile (route) where

import Prelude

import Client.Api (AuthMeDto, authLogout, authMe, authRequestCode, authVerifyCode)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (trim)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Generated.Routes as Routes
import I18n (copy, formatGelLocalized, localeToLangCode, locales, localizedOrderState)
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
  , useLocale
  )

mkProfilePage :: RouteApi "/profile" () Unit () Unit -> Effect (ReactComponent {})
mkProfilePage _ = reactComponent "ProfilePage" \_ -> React.do
  locale <- useLocale locales
  loading /\ setLoading <- useState' true
  profile /\ setProfile <- useState' (Nothing :: Maybe AuthMeDto)
  email /\ setEmail <- useState' ""
  code /\ setCode <- useState' ""
  codeSent /\ setCodeSent <- useState' false
  busy /\ setBusy <- useState' false
  errMsg /\ setErrMsg <- useState' (Nothing :: Maybe String)
  let
    text = copy locale

    refreshMe :: Effect Unit
    refreshMe = do
      setLoading true
      launchAff_ do
        res <- authMe
        liftEffect do
          setLoading false
          case res of
            Right p -> setProfile (Just p)
            Left err -> setErrMsg (Just err.message)

    onSendCode = handler nativeEvent \ev -> do
      Event.preventDefault ev
      when (not busy && trim email /= "") do
        setBusy true
        setErrMsg Nothing
        launchAff_ do
          res <- authRequestCode { email: trim email, language: localeToLangCode locale }
          liftEffect do
            setBusy false
            case res of
              Right _ -> setCodeSent true
              Left err -> setErrMsg (Just err.message)

    onVerifyCode = handler nativeEvent \ev -> do
      Event.preventDefault ev
      when (not busy && trim email /= "" && trim code /= "") do
        setBusy true
        setErrMsg Nothing
        launchAff_ do
          res <- authVerifyCode { email: trim email, code: trim code }
          liftEffect do
            setBusy false
            case res of
              Right _ -> do
                setCode ""
                setCodeSent false
                refreshMe
              Left err -> setErrMsg (Just err.message)

    onLogout = do
      setBusy true
      launchAff_ do
        _ <- authLogout
        liftEffect do
          setBusy false
          refreshMe

  useEffectOnce do
    refreshMe
    pure (pure unit)

  pure $ R.div
    { className: "stack"
    , children:
        [ R.h1 { className: "page-title", children: [ R.text text.profileHeading ] }
        , case errMsg of
            Nothing -> mempty
            Just msg -> R.div { className: "notice notice-danger", children: [ R.text msg ] }
        , if loading && profile == Nothing then
            R.section { className: "card", children: [ R.p { className: "muted", children: [ R.text "..." ] } ] }
          else case profile of
            Just p | p.authenticated ->
              R.div
                { className: "stack"
                , children:
                    [ R.section
                        { className: "card row-between"
                        , children:
                            [ R.span_ [ R.text (text.signedInAs <> fromMaybe "" p.email) ]
                            , R.div
                                { className: "row"
                                , children:
                                    [ if p.isAdmin then
                                        linkWith Routes.admin {} { className: "btn btn-primary btn-sm" } [ R.text text.openAdmin ]
                                      else
                                        mempty
                                    , R.button
                                        { type: "button"
                                        , className: "btn btn-sm"
                                        , disabled: busy
                                        , onClick: handler_ onLogout
                                        , children: [ R.text text.logoutBtn ]
                                        }
                                    ]
                                }
                            ]
                        }
                    , R.section
                        { className: "card"
                        , children:
                            [ R.h2_ [ R.text text.yourOrdersHeading ]
                            , if Array.null p.orders then
                                R.p { className: "muted", children: [ R.text text.noOrdersYet ] }
                              else
                                R.table
                                  { className: "table"
                                  , children:
                                      [ R.tbody_
                                          ( p.orders <#> \o ->
                                              R.tr
                                                { key: o.id
                                                , children:
                                                    [ R.td_ [ R.strong_ [ R.text o.orderNumber ] ]
                                                    , R.td_ [ R.span { className: "badge", children: [ R.text (localizedOrderState locale o.state) ] } ]
                                                    , R.td { className: "price", children: [ R.text (formatGelLocalized locale o.totalTetri) ] }
                                                    , R.td_
                                                        [ linkWith Routes.ordersToken { token: o.accessToken } { className: "btn btn-sm" }
                                                            [ R.text text.openOrder ]
                                                        ]
                                                    ]
                                                }
                                          )
                                      ]
                                  }
                            ]
                        }
                    , if Array.null p.legacyOrders then
                        mempty
                      else
                        R.section
                          { className: "card"
                          , children:
                              [ R.h2_ [ R.text text.legacyOrdersHeading ]
                              , R.table
                                  { className: "table"
                                  , children:
                                      [ R.tbody_
                                          ( p.legacyOrders <#> \lo ->
                                              R.tr
                                                { key: lo.id
                                                , children:
                                                    [ R.td_ [ R.strong_ [ R.text lo.orderNumber ] ]
                                                    , R.td_ [ R.span { className: "badge", children: [ R.text lo.status ] } ]
                                                    , R.td { className: "price", children: [ R.text (formatGelLocalized locale lo.totalTetri) ] }
                                                    ]
                                                }
                                          )
                                      ]
                                  }
                              ]
                          }
                    ]
                }
            _ ->
              R.section
                { className: "card stack"
                , children:
                    [ R.p { className: "muted", children: [ R.text text.loginIntro ] }
                    , R.form
                        { className: "stack"
                        , onSubmit: if codeSent then onVerifyCode else onSendCode
                        , children:
                            [ R.div
                                { className: "field"
                                , children:
                                    [ R.label { htmlFor: "login-email", children: [ R.text text.emailLabel ] }
                                    , R.input
                                        { id: "login-email"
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
                            , if not codeSent then
                                R.div_
                                  [ R.button
                                      { type: "submit"
                                      , className: "btn btn-primary"
                                      , disabled: busy
                                      , children: [ R.text text.sendCodeBtn ]
                                      }
                                  ]
                              else
                                R.div
                                  { className: "stack"
                                  , children:
                                      [ R.div { className: "notice notice-ok", children: [ R.text text.codeSentNotice ] }
                                      , R.div
                                          { className: "field"
                                          , children:
                                              [ R.label { htmlFor: "login-code", children: [ R.text text.codeLabel ] }
                                              , R.input
                                                  { id: "login-code"
                                                  , type: "text"
                                                  , required: true
                                                  , className: "input"
                                                  , value: code
                                                  , placeholder: text.codePlaceholder
                                                  , onChange: handler targetValue \mVal ->
                                                      case mVal of
                                                        Just v -> setCode v
                                                        Nothing -> pure unit
                                                  }
                                              ]
                                          }
                                      , R.div
                                          { className: "row"
                                          , children:
                                              [ R.button
                                                  { type: "submit"
                                                  , className: "btn btn-primary"
                                                  , disabled: busy
                                                  , children: [ R.text text.verifyCodeBtn ]
                                                  }
                                              , R.button
                                                  { type: "button"
                                                  , className: "btn"
                                                  , disabled: busy
                                                  , onClick: handler_ (setCodeSent false)
                                                  , children: [ R.text text.sendCodeBtn ]
                                                  }
                                              ]
                                          }
                                      ]
                                  }
                            ]
                        }
                    ]
                }
        ]
    }

route :: CompiledRouteSpec
route = defineRoute Routes.profile defaultRoute
  { component = mkProfilePage
  , head = Just \{ localization } -> do
      let text = copy (localeOf locales localization)
      pure $ emptyHeadMeta { title = Just (text.profileHeading <> " — " <> text.siteName) }
  }
