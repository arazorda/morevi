-- | Bilingual admin dashboard (`/admin` and `/en/admin`) for orders, shop alerts & failed
-- | outbox visibility, in-shop sales ("sold in the shop"), Discogs collection imports, and
-- | draft review/editing/publishing.
module Routes.Admin (route) where

import Prelude

import Client.Api
  ( AdminAlertsDto
  , AdminOrderDto
  , AdminProductDto
  , AuthMeDto
  , DiscogsFolderDto
  , DiscogsRunDto
  , DraftProductDto
  , SoldInShopOutcomeDto(..)
  , adminCancelImportRun
  , adminCancelOrder
  , adminCancelWpRun
  , adminFetchAlerts
  , adminFetchDiscogsFolders
  , adminFetchDiscogsRuns
  , adminFetchDrafts
  , adminFetchOrders
  , adminFetchProducts
  , adminFetchWpRuns
  , adminMarkOrderPickedUp
  , adminMarkOrderReady
  , adminPublishDraft
  , adminSoldInShop
  , adminStartDiscogsImport
  , adminStartWpImport
  , adminUpdateDraft
  , authMe
  )
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, split, trim)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Generated.Routes as Routes
import I18n (Copy, Locale, copy, formatGelLocalized, locales, localizedOrderState)
import Morevi.Discogs (RecordCondition(..), conditionCode)
import Morevi.Money (Money(..), formatGel, parseGel, toTetri)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, targetChecked, targetValue)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (ReactComponent, reactComponent, useEffectOnce, useState')
import React.Basic.Hooks as React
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

data AdminTab
  = TabOrders
  | TabAlerts
  | TabShopSales
  | TabDiscogs
  | TabWordPress
  | TabDrafts

derive instance Eq AdminTab

type DraftFormState =
  { id :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , yearStr :: String
  , condition :: String
  , priceGelStr :: String
  , stockStr :: String
  , coverImageUrl :: String
  , descriptionKa :: String
  , descriptionEn :: String
  , categoriesCsv :: String
  , imageUrls :: Array String
  }

allConditions :: Array String
allConditions = map conditionCode
  [ Mint
  , NearMint
  , VeryGoodPlus
  , VeryGood
  , GoodPlus
  , Good
  , Fair
  , Poor
  ]

draftToForm :: DraftProductDto -> DraftFormState
draftToForm d =
  { id: d.id
  , artist: d.artist
  , title: d.title
  , label: d.label
  , catno: d.catno
  , yearStr: fromMaybe "" (map show d.year)
  , condition: d.condition
  , priceGelStr: formatGel (Money d.priceTetri)
  , stockStr: show d.stock
  , coverImageUrl: d.coverImageUrl
  , descriptionKa: d.descriptionKa
  , descriptionEn: d.descriptionEn
  , categoriesCsv: joinWith ", " (map _.name d.categories)
  , imageUrls: d.imageUrls
  }

mkAdminPage :: RouteApi "/admin" () Unit () Unit -> Effect (ReactComponent {})
mkAdminPage _ = reactComponent "AdminDashboardPage" \_ -> React.do
  locale <- useLocale locales
  authState /\ setAuthState <- useState' (Nothing :: Maybe AuthMeDto)
  tab /\ setTab <- useState' TabOrders
  busy /\ setBusy <- useState' false
  notice /\ setNotice <- useState' (Nothing :: Maybe { kind :: String, text :: String })
  orders /\ setOrders <- useState' ([] :: Array AdminOrderDto)
  restockOnCancel /\ setRestockOnCancel <- useState' true
  alerts /\ setAlerts <- useState' (Nothing :: Maybe AdminAlertsDto)
  products /\ setProducts <- useState' ([] :: Array AdminProductDto)
  folders /\ setFolders <- useState' ([] :: Array DiscogsFolderDto)
  runs /\ setRuns <- useState' ([] :: Array DiscogsRunDto)
  wpInfo /\ setWpInfo <- useState' ({ configured: false, host: "", runs: ([] :: Array DiscogsRunDto) })
  drafts /\ setDrafts <- useState' ([] :: Array DraftProductDto)
  editing /\ setEditing <- useState' (Nothing :: Maybe DraftFormState)
  let
    text = copy locale

    setOk msg = setNotice (Just { kind: "ok", text: msg })
    setWarn msg = setNotice (Just { kind: "warn", text: msg })
    setErr msg = setNotice (Just { kind: "danger", text: msg })

    loadTab :: AdminTab -> Effect Unit
    loadTab targetTab = do
      setBusy true
      launchAff_ do
        case targetTab of
          TabOrders -> do
            res <- adminFetchOrders Nothing
            liftEffect do
              setBusy false
              case res of
                Right xs -> setOrders xs
                Left err -> setErr err.message
          TabAlerts -> do
            res <- adminFetchAlerts
            liftEffect do
              setBusy false
              case res of
                Right a -> setAlerts (Just a)
                Left err -> setErr err.message
          TabShopSales -> do
            res <- adminFetchProducts
            liftEffect do
              setBusy false
              case res of
                Right xs -> setProducts xs
                Left err -> setErr err.message
          TabDiscogs -> do
            fRes <- adminFetchDiscogsFolders
            rRes <- adminFetchDiscogsRuns
            liftEffect do
              setBusy false
              case fRes of
                Right f -> setFolders f.folders
                Left err -> setWarn err.message
              case rRes of
                Right r -> setRuns r.runs
                Left err -> setErr err.message
          TabWordPress -> do
            res <- adminFetchWpRuns
            liftEffect do
              setBusy false
              case res of
                Right r -> setWpInfo { configured: r.configured, host: r.host, runs: r.runs }
                Left err -> setErr err.message
          TabDrafts -> do
            res <- adminFetchDrafts
            liftEffect do
              setBusy false
              case res of
                Right r -> setDrafts r.drafts
                Left err -> setErr err.message

    switchTab :: AdminTab -> Effect Unit
    switchTab next = do
      setTab next
      setNotice Nothing
      loadTab next

  useEffectOnce do
    launchAff_ do
      res <- authMe
      liftEffect case res of
        Right me -> do
          setAuthState (Just me)
          when (me.authenticated && me.isAdmin) (loadTab TabOrders)
        Left err -> setErr err.message
    pure (pure unit)

  pure $ R.div
    { className: "stack"
    , children:
        [ R.div
            { className: "row-between"
            , children:
                [ R.h1 { className: "page-title", children: [ R.text text.adminHeading ] }
                , case authState of
                    Just me | me.authenticated && me.isAdmin ->
                      R.button
                        { type: "button"
                        , className: "btn btn-sm"
                        , disabled: busy
                        , onClick: handler_ (loadTab tab)
                        , children: [ R.text text.refreshBtn ]
                        }
                    _ -> mempty
                ]
            }
        , case notice of
            Nothing -> mempty
            Just n -> R.div { className: "notice notice-" <> n.kind, children: [ R.text n.text ] }
        , case authState of
            Nothing ->
              R.section { className: "card", children: [ R.p { className: "muted", children: [ R.text "..." ] } ] }
            Just me
              | not me.authenticated ->
                  R.section
                    { className: "card stack"
                    , children:
                        [ R.p_ [ R.text text.adminLoginRequired ]
                        , R.div_ [ linkWith Routes.profile {} { className: "btn btn-primary" } [ R.text text.profileLink ] ]
                        ]
                    }
              | not me.isAdmin ->
                  R.section
                    { className: "card"
                    , children: [ R.div { className: "notice notice-danger", children: [ R.text text.adminForbidden ] } ]
                    }
              | otherwise ->
                  R.div
                    { className: "stack"
                    , children:
                        [ R.div
                            { className: "tabs"
                            , children:
                                [ tabBtn TabOrders text.tabOrders tab switchTab
                                , tabBtn TabAlerts text.tabAlerts tab switchTab
                                , tabBtn TabShopSales text.tabShopSales tab switchTab
                                , tabBtn TabDiscogs text.tabDiscogs tab switchTab
                                , tabBtn TabWordPress text.tabWordPress tab switchTab
                                , tabBtn TabDrafts text.tabDrafts tab switchTab
                                ]
                            }
                        , case tab of
                            TabOrders ->
                              renderOrdersTab locale text busy restockOnCancel setRestockOnCancel orders
                                { onReady: \oid -> do
                                    setBusy true
                                    launchAff_ do
                                      res <- adminMarkOrderReady oid
                                      liftEffect do
                                        case res of
                                          Right _ -> do
                                            setOk (text.markReadyBtn <> ": " <> oid)
                                            loadTab TabOrders
                                          Left err -> do
                                            setBusy false
                                            setErr err.message
                                , onPickup: \oid -> do
                                    setBusy true
                                    launchAff_ do
                                      res <- adminMarkOrderPickedUp oid
                                      liftEffect do
                                        case res of
                                          Right _ -> do
                                            setOk (text.markPickedUpBtn <> ": " <> oid)
                                            loadTab TabOrders
                                          Left err -> do
                                            setBusy false
                                            setErr err.message
                                , onCancel: \oid -> do
                                    setBusy true
                                    launchAff_ do
                                      res <- adminCancelOrder { orderId: oid, restock: restockOnCancel }
                                      liftEffect do
                                        case res of
                                          Right _ -> do
                                            setOk (text.cancelOrderBtn <> ": " <> oid)
                                            loadTab TabOrders
                                          Left err -> do
                                            setBusy false
                                            setErr err.message
                                }
                            TabAlerts ->
                              renderAlertsTab locale text alerts
                            TabShopSales ->
                              renderShopSalesTab locale text busy products \pid -> do
                                setBusy true
                                launchAff_ do
                                  res <- adminSoldInShop { productId: pid, quantity: 1 }
                                  liftEffect case res of
                                    Right (SoldInShopOk r) -> do
                                      let
                                        msg =
                                          "Stock: " <> show r.remainingStock
                                            <>
                                              if r.activeOnlineReservations > 0 then
                                                " (" <> text.onlineReservedPrefix <> show r.activeOnlineReservations <> ")"
                                              else
                                                ""
                                      if r.activeOnlineReservations > 0 then setWarn msg else setOk msg
                                      loadTab TabShopSales
                                    Right (SoldInShopWarn w) -> do
                                      setBusy false
                                      setWarn
                                        ( text.onlineReservedPrefix
                                            <> show w.reservedOnline
                                            <> " / "
                                            <> text.stockPrefix
                                            <> show w.availableStock
                                        )
                                    Left err -> do
                                      setBusy false
                                      setErr err.message
                            TabDiscogs ->
                              renderDiscogsTab text busy folders runs
                                { onStart: \fid -> do
                                    setBusy true
                                    launchAff_ do
                                      res <- adminStartDiscogsImport { folderId: fid }
                                      liftEffect case res of
                                        Right run -> do
                                          setOk ("Import " <> run.id <> " (" <> run.state <> ", +" <> show run.createdCount <> ")")
                                          loadTab TabDiscogs
                                        Left err -> do
                                          setBusy false
                                          setErr err.message
                                , onCancelRun: \rid -> do
                                    setBusy true
                                    launchAff_ do
                                      res <- adminCancelImportRun { runId: rid, reason: "Cancelled in admin UI" }
                                      liftEffect case res of
                                        Right _ -> do
                                          setOk ("Cancelled " <> rid)
                                          loadTab TabDiscogs
                                        Left err -> do
                                          setBusy false
                                          setErr err.message
                                }
                            TabWordPress ->
                              renderWordPressTab text busy wpInfo
                                { onStart: do
                                    setBusy true
                                    launchAff_ do
                                      res <- adminStartWpImport
                                      liftEffect case res of
                                        Right run -> do
                                          setOk ("WordPress " <> run.id <> " (" <> run.state <> ", +" <> show run.createdCount <> ")")
                                          loadTab TabWordPress
                                        Left err -> do
                                          setBusy false
                                          setErr err.message
                                , onCancelRun: \rid -> do
                                    setBusy true
                                    launchAff_ do
                                      res <- adminCancelWpRun { runId: rid, reason: "Cancelled in admin UI" }
                                      liftEffect case res of
                                        Right _ -> do
                                          setOk ("Cancelled " <> rid)
                                          loadTab TabWordPress
                                        Left err -> do
                                          setBusy false
                                          setErr err.message
                                }
                            TabDrafts ->
                              renderDraftsTab locale text busy drafts editing setEditing
                                { onSave: \form -> do
                                    case parseGel (trim form.priceGelStr) of
                                      Nothing -> setErr "Invalid GEL price (e.g. 79.99)"
                                      Just money ->
                                        let
                                          stockVal = fromMaybe 0 (Int.fromString (trim form.stockStr))
                                          mYear = Int.fromString (trim form.yearStr)
                                          cats = Array.filter (_ /= "") (map trim (split (Pattern ",") form.categoriesCsv))
                                        in
                                          do
                                            setBusy true
                                            launchAff_ do
                                              res <- adminUpdateDraft form.id
                                                { artist: form.artist
                                                , title: form.title
                                                , label: form.label
                                                , catno: form.catno
                                                , year: mYear
                                                , clearYear: trim form.yearStr == ""
                                                , condition: form.condition
                                                , priceTetri: toTetri money
                                                , stock: stockVal
                                                , coverImageUrl: form.coverImageUrl
                                                , descriptionKa: form.descriptionKa
                                                , descriptionEn: form.descriptionEn
                                                , categories: cats
                                                }
                                              liftEffect case res of
                                                Right updated -> do
                                                  setEditing (Just (draftToForm updated))
                                                  setOk (text.saveDraftBtn <> ": " <> updated.title)
                                                  loadTab TabDrafts
                                                Left err -> do
                                                  setBusy false
                                                  setErr err.message
                                , onPublish: \pid -> do
                                    setBusy true
                                    launchAff_ do
                                      res <- adminPublishDraft pid
                                      liftEffect case res of
                                        Right _ -> do
                                          setEditing Nothing
                                          setOk (text.publishDraftBtn <> ": " <> pid)
                                          loadTab TabDrafts
                                        Left err -> do
                                          setBusy false
                                          setErr err.message
                                }
                        ]
                    }
        ]
    }

tabBtn :: AdminTab -> String -> AdminTab -> (AdminTab -> Effect Unit) -> JSX
tabBtn target label current onSelect =
  R.button
    { type: "button"
    , className: if target == current then "chip chip-active" else "chip"
    , onClick: handler_ (onSelect target)
    , children: [ R.text label ]
    }

renderOrdersTab
  :: Locale
  -> Copy
  -> Boolean
  -> Boolean
  -> (Boolean -> Effect Unit)
  -> Array AdminOrderDto
  -> { onReady :: String -> Effect Unit
     , onPickup :: String -> Effect Unit
     , onCancel :: String -> Effect Unit
     }
  -> JSX
renderOrdersTab locale text busy restockOnCancel setRestockOnCancel orders actions =
  R.section
    { className: "card stack"
    , children:
        [ R.label
            { className: "row muted"
            , children:
                [ R.input
                    { type: "checkbox"
                    , checked: restockOnCancel
                    , onChange: handler targetChecked \mChecked ->
                        case mChecked of
                          Just c -> setRestockOnCancel c
                          Nothing -> pure unit
                    }
                , R.text text.restockCheckbox
                ]
            }
        , if Array.null orders then
            R.p { className: "muted", children: [ R.text text.noOrdersYet ] }
          else
            R.table
              { className: "table"
              , children:
                  [ R.tbody_
                      ( orders <#> \o ->
                          R.tr
                            { key: o.id
                            , children:
                                [ R.td_
                                    [ R.strong_ [ R.text o.orderNumber ]
                                    , R.div { className: "muted", children: [ R.text o.customerEmail ] }
                                    ]
                                , R.td_ [ R.span { className: "badge", children: [ R.text (localizedOrderState locale o.state) ] } ]
                                , R.td { className: "price", children: [ R.text (formatGelLocalized locale o.totalTetri) ] }
                                , R.td_
                                    [ R.div
                                        { className: "row"
                                        , children:
                                            [ if o.state == "paid" then
                                                R.button
                                                  { type: "button"
                                                  , className: "btn btn-primary btn-sm"
                                                  , disabled: busy
                                                  , onClick: handler_ (actions.onReady o.id)
                                                  , children: [ R.text text.markReadyBtn ]
                                                  }
                                              else
                                                mempty
                                            , if o.state == "ready" then
                                                R.button
                                                  { type: "button"
                                                  , className: "btn btn-primary btn-sm"
                                                  , disabled: busy
                                                  , onClick: handler_ (actions.onPickup o.id)
                                                  , children: [ R.text text.markPickedUpBtn ]
                                                  }
                                              else
                                                mempty
                                            , if o.state == "paid" || o.state == "ready" then
                                                R.button
                                                  { type: "button"
                                                  , className: "btn btn-danger btn-sm"
                                                  , disabled: busy
                                                  , onClick: handler_ (actions.onCancel o.id)
                                                  , children: [ R.text text.cancelOrderBtn ]
                                                  }
                                              else
                                                mempty
                                            , linkWith Routes.ordersToken { token: o.accessToken } { className: "btn btn-sm" }
                                                [ R.text text.openOrder ]
                                            ]
                                        }
                                    ]
                                ]
                            }
                      )
                  ]
              }
        ]
    }

renderAlertsTab :: Locale -> Copy -> Maybe AdminAlertsDto -> JSX
renderAlertsTab locale text mAlerts = case mAlerts of
  Nothing -> R.section { className: "card", children: [ R.p { className: "muted", children: [ R.text "..." ] } ] }
  Just a ->
    R.div
      { className: "stack"
      , children:
          [ R.section
              { className: "card"
              , children:
                  [ R.h2_ [ R.text (text.alertsHeading <> " (" <> show (Array.length a.alerts) <> ")") ]
                  , if Array.null a.alerts then
                      R.p { className: "notice notice-ok", children: [ R.text text.allClear ] }
                    else
                      R.table
                        { className: "table"
                        , children:
                            [ R.tbody_
                                ( a.alerts <#> \al ->
                                    R.tr
                                      { key: al.orderId <> ":" <> al.kind
                                      , children:
                                          [ R.td_ [ R.strong_ [ R.text al.orderNumber ] ]
                                          , R.td_ [ R.span { className: "badge badge-danger", children: [ R.text al.kind ] } ]
                                          , R.td_ [ R.span { className: "muted", children: [ R.text al.sendState ] } ]
                                          ]
                                      }
                                )
                            ]
                        }
                  ]
              }
          , R.section
              { className: "card"
              , children:
                  [ R.h2_ [ R.text (text.failedOutboxHeading <> " (" <> show (Array.length a.failedOutbox) <> ")") ]
                  , if Array.null a.failedOutbox then
                      R.p { className: "notice notice-ok", children: [ R.text text.allClear ] }
                    else
                      R.table
                        { className: "table"
                        , children:
                            [ R.tbody_
                                ( a.failedOutbox <#> \item ->
                                    R.tr
                                      { key: item.id
                                      , children:
                                          [ R.td_ [ R.strong_ [ R.text item.orderNumber ] ]
                                          , R.td_ [ R.text item.recipient ]
                                          , R.td_ [ R.span { className: "badge badge-danger", children: [ R.text item.kind ] } ]
                                          , R.td_ [ R.text ("attempts: " <> show item.attempts) ]
                                          ]
                                      }
                                )
                            ]
                        }
                  ]
              }
          , R.section
              { className: "card"
              , children:
                  [ R.h2_ [ R.text (text.stuckOrdersHeading <> " (" <> show (Array.length a.stuckOrders) <> ")") ]
                  , if Array.null a.stuckOrders then
                      R.p { className: "notice notice-ok", children: [ R.text text.allClear ] }
                    else
                      R.table
                        { className: "table"
                        , children:
                            [ R.tbody_
                                ( a.stuckOrders <#> \o ->
                                    R.tr
                                      { key: o.id
                                      , children:
                                          [ R.td_ [ R.strong_ [ R.text o.orderNumber ] ]
                                          , R.td_ [ R.text o.customerEmail ]
                                          , R.td_ [ R.span { className: "badge badge-warn", children: [ R.text (localizedOrderState locale o.state) ] } ]
                                          , R.td { className: "price", children: [ R.text (formatGelLocalized locale o.totalTetri) ] }
                                          ]
                                      }
                                )
                            ]
                        }
                  ]
              }
          ]
      }

renderShopSalesTab
  :: Locale
  -> Copy
  -> Boolean
  -> Array AdminProductDto
  -> (String -> Effect Unit)
  -> JSX
renderShopSalesTab locale text busy products onSold =
  R.section
    { className: "card"
    , children:
        [ if Array.null products then
            R.p { className: "muted", children: [ R.text text.catalogueEmpty ] }
          else
            R.table
              { className: "table"
              , children:
                  [ R.tbody_
                      ( products <#> \p ->
                          R.tr
                            { key: p.id
                            , children:
                                [ R.td_
                                    [ R.strong_ [ R.text (p.artist <> " — " <> p.title) ]
                                    , R.div { className: "muted", children: [ R.text p.label ] }
                                    ]
                                , R.td { className: "price", children: [ R.text (formatGelLocalized locale p.priceTetri) ] }
                                , R.td_
                                    [ R.div
                                        { className: "row"
                                        , children:
                                            [ R.span { className: "badge", children: [ R.text (text.stockPrefix <> show p.stock) ] }
                                            , if p.reservedOnline > 0 then
                                                R.span
                                                  { className: "badge badge-warn"
                                                  , children: [ R.text (text.onlineReservedPrefix <> show p.reservedOnline) ]
                                                  }
                                              else
                                                mempty
                                            ]
                                        }
                                    ]
                                , R.td_
                                    [ R.button
                                        { type: "button"
                                        , className: "btn btn-sm"
                                        , disabled: busy
                                        , onClick: handler_ (onSold p.id)
                                        , children: [ R.text text.soldInShopBtn ]
                                        }
                                    ]
                                ]
                            }
                      )
                  ]
              }
        ]
    }

renderDiscogsTab
  :: Copy
  -> Boolean
  -> Array DiscogsFolderDto
  -> Array DiscogsRunDto
  -> { onStart :: Int -> Effect Unit, onCancelRun :: String -> Effect Unit }
  -> JSX
renderDiscogsTab text busy folders runs actions =
  R.div
    { className: "stack"
    , children:
        [ R.section
            { className: "card"
            , children:
                [ R.h2_ [ R.text text.discogsFoldersHeading ]
                , R.table
                    { className: "table"
                    , children:
                        [ R.tbody_
                            ( folders <#> \f ->
                                R.tr
                                  { key: show f.id
                                  , children:
                                      [ R.td_ [ R.strong_ [ R.text f.name ] ]
                                      , R.td_ [ R.span { className: "muted", children: [ R.text ("#" <> show f.id <> " · " <> show f.count) ] } ]
                                      , R.td_
                                          [ R.button
                                              { type: "button"
                                              , className: "btn btn-primary btn-sm"
                                              , disabled: busy
                                              , onClick: handler_ (actions.onStart f.id)
                                              , children: [ R.text text.startImportBtn ]
                                              }
                                          ]
                                      ]
                                  }
                            )
                        ]
                    }
                ]
            }
        , R.section
            { className: "card"
            , children:
                [ R.h2_ [ R.text text.discogsRunsHeading ]
                , R.table
                    { className: "table"
                    , children:
                        [ R.tbody_
                            ( runs <#> \r ->
                                R.tr
                                  { key: r.id
                                  , children:
                                      [ R.td_
                                          [ R.strong_ [ R.text (r.username <> " / #" <> show r.folderId) ]
                                          , if r.lastError /= "" then
                                              R.div { className: "muted", children: [ R.text r.lastError ] }
                                            else
                                              mempty
                                          ]
                                      , R.td_ [ R.span { className: "badge", children: [ R.text r.state ] } ]
                                      , R.td_ [ R.text ("+" <> show r.createdCount <> " / skip " <> show r.skippedCount) ]
                                      , R.td_
                                          [ if r.state == "running" then
                                              R.button
                                                { type: "button"
                                                , className: "btn btn-danger btn-sm"
                                                , disabled: busy
                                                , onClick: handler_ (actions.onCancelRun r.id)
                                                , children: [ R.text text.cancelRunBtn ]
                                                }
                                            else
                                              mempty
                                          ]
                                      ]
                                  }
                            )
                        ]
                    }
                ]
            }
        ]
    }

renderWordPressTab
  :: Copy
  -> Boolean
  -> { configured :: Boolean, host :: String, runs :: Array DiscogsRunDto }
  -> { onStart :: Effect Unit, onCancelRun :: String -> Effect Unit }
  -> JSX
renderWordPressTab text busy wpInfo actions =
  R.div
    { className: "stack"
    , children:
        [ R.section
            { className: "card stack"
            , children:
                [ R.div
                    { className: "row-between"
                    , children:
                        [ R.div_
                            [ R.h2_ [ R.text text.wordpressHeading ]
                            , R.p { className: "muted", children: [ R.text (if wpInfo.configured then wpInfo.host else text.wordpressNotConfigured) ] }
                            ]
                        , R.button
                            { type: "button"
                            , className: "btn btn-primary btn-sm"
                            , disabled: busy || not wpInfo.configured
                            , onClick: handler_ actions.onStart
                            , children: [ R.text text.startImportBtn ]
                            }
                        ]
                    }
                ]
            }
        , R.section
            { className: "card"
            , children:
                [ R.h2_ [ R.text text.discogsRunsHeading ]
                , R.table
                    { className: "table"
                    , children:
                        [ R.tbody_
                            ( wpInfo.runs <#> \r ->
                                R.tr
                                  { key: r.id
                                  , children:
                                      [ R.td_
                                          [ R.strong_ [ R.text r.username ]
                                          , if r.lastError /= "" then
                                              R.div { className: "muted", children: [ R.text r.lastError ] }
                                            else
                                              mempty
                                          ]
                                      , R.td_ [ R.span { className: "badge", children: [ R.text r.state ] } ]
                                      , R.td_ [ R.text ("+" <> show r.createdCount <> " / skip " <> show r.skippedCount) ]
                                      , R.td_
                                          [ if r.state == "running" then
                                              R.button
                                                { type: "button"
                                                , className: "btn btn-danger btn-sm"
                                                , disabled: busy
                                                , onClick: handler_ (actions.onCancelRun r.id)
                                                , children: [ R.text text.cancelRunBtn ]
                                                }
                                            else
                                              mempty
                                          ]
                                      ]
                                  }
                            )
                        ]
                    }
                ]
            }
        ]
    }

renderDraftsTab
  :: Locale
  -> Copy
  -> Boolean
  -> Array DraftProductDto
  -> Maybe DraftFormState
  -> (Maybe DraftFormState -> Effect Unit)
  -> { onSave :: DraftFormState -> Effect Unit, onPublish :: String -> Effect Unit }
  -> JSX
renderDraftsTab locale text busy drafts editing setEditing actions =
  R.div
    { className: "stack"
    , children:
        [ case editing of
            Nothing -> mempty
            Just form ->
              let
                onSubmit = handler preventDefault \_ -> actions.onSave form
                fieldInput lbl val onChange =
                  R.div
                    { className: "field"
                    , children:
                        [ R.label_ [ R.text lbl ]
                        , R.input
                            { type: "text"
                            , className: "input"
                            , value: val
                            , onChange: handler targetValue \mVal ->
                                case mVal of
                                  Just v -> onChange v
                                  Nothing -> pure unit
                            }
                        ]
                    }
              in
                R.section
                  { className: "card"
                  , children:
                      [ R.form
                          { className: "stack"
                          , onSubmit
                          , children:
                              [ R.div
                                  { className: "row-between"
                                  , children:
                                      [ R.h2_ [ R.text (form.artist <> " — " <> form.title) ]
                                      , R.button
                                          { type: "button"
                                          , className: "btn btn-sm"
                                          , onClick: handler_ (setEditing Nothing)
                                          , children: [ R.text "×" ]
                                          }
                                      ]
                                  }
                              , R.div
                                  { className: "form-grid"
                                  , children:
                                      [ fieldInput "Artist" form.artist (\v -> setEditing (Just (form { artist = v })))
                                      , fieldInput "Title" form.title (\v -> setEditing (Just (form { title = v })))
                                      , fieldInput "Label" form.label (\v -> setEditing (Just (form { label = v })))
                                      , fieldInput text.catnoLabel form.catno (\v -> setEditing (Just (form { catno = v })))
                                      , fieldInput text.yearLabel form.yearStr (\v -> setEditing (Just (form { yearStr = v })))
                                      , R.div
                                          { className: "field"
                                          , children:
                                              [ R.label_ [ R.text text.conditionLabelText ]
                                              , R.select
                                                  { className: "select"
                                                  , value: form.condition
                                                  , onChange: handler targetValue \mVal ->
                                                      case mVal of
                                                        Just v -> setEditing (Just (form { condition = v }))
                                                        Nothing -> pure unit
                                                  , children: allConditions <#> \c -> R.option { key: c, value: c, children: [ R.text c ] }
                                                  }
                                              ]
                                          }
                                      , fieldInput ("Price (" <> text.currency <> ")") form.priceGelStr (\v -> setEditing (Just (form { priceGelStr = v })))
                                      , fieldInput "Stock" form.stockStr (\v -> setEditing (Just (form { stockStr = v })))
                                      , fieldInput "Cover URL" form.coverImageUrl (\v -> setEditing (Just (form { coverImageUrl = v })))
                                      , fieldInput text.categoriesInputHint form.categoriesCsv (\v -> setEditing (Just (form { categoriesCsv = v })))
                                      ]
                                  }
                              , if Array.length form.imageUrls > 1 then
                                  R.div
                                    { className: "thumb-row"
                                    , children: form.imageUrls <#> \u ->
                                        R.button
                                          { key: u
                                          , type: "button"
                                          , className: if form.coverImageUrl == u then "thumb-btn thumb-btn-active" else "thumb-btn"
                                          , onClick: handler_ (setEditing (Just (form { coverImageUrl = u })))
                                          , children: [ R.img { src: u, alt: form.title, className: "cover-img" } ]
                                          }
                                    }
                                else
                                  mempty
                              , R.div
                                  { className: "form-grid"
                                  , children:
                                      [ R.div
                                          { className: "field"
                                          , children:
                                              [ R.label_ [ R.text "Description (KA)" ]
                                              , R.textarea
                                                  { className: "textarea"
                                                  , rows: 3
                                                  , value: form.descriptionKa
                                                  , onChange: handler targetValue \mVal ->
                                                      case mVal of
                                                        Just v -> setEditing (Just (form { descriptionKa = v }))
                                                        Nothing -> pure unit
                                                  }
                                              ]
                                          }
                                      , R.div
                                          { className: "field"
                                          , children:
                                              [ R.label_ [ R.text "Description (EN)" ]
                                              , R.textarea
                                                  { className: "textarea"
                                                  , rows: 3
                                                  , value: form.descriptionEn
                                                  , onChange: handler targetValue \mVal ->
                                                      case mVal of
                                                        Just v -> setEditing (Just (form { descriptionEn = v }))
                                                        Nothing -> pure unit
                                                  }
                                              ]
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
                                          , children: [ R.text text.saveDraftBtn ]
                                          }
                                      , R.button
                                          { type: "button"
                                          , className: "btn"
                                          , disabled: busy
                                          , onClick: handler_ (actions.onPublish form.id)
                                          , children: [ R.text text.publishDraftBtn ]
                                          }
                                      ]
                                  }
                              ]
                          }
                      ]
                  }
        , R.section
            { className: "card"
            , children:
                [ R.h2_ [ R.text (text.draftsHeading <> " (" <> show (Array.length drafts) <> ")") ]
                , if Array.null drafts then
                    R.p { className: "muted", children: [ R.text text.noDrafts ] }
                  else
                    R.table
                      { className: "table"
                      , children:
                          [ R.tbody_
                              ( drafts <#> \d ->
                                  R.tr
                                    { key: d.id
                                    , children:
                                        [ R.td_
                                            [ R.strong_ [ R.text (d.artist <> " — " <> d.title) ]
                                            , R.div { className: "muted", children: [ R.text (d.label <> (if d.catno /= "" then " · " <> d.catno else "") <> (if d.discogsNotes /= "" then " · note: " <> d.discogsNotes else "")) ] }
                                            , if d.existingSameReleaseCount > 0 then
                                                R.div { className: "badge badge-warn", children: [ R.text text.sameReleaseWarning ] }
                                              else
                                                mempty
                                            ]
                                        , R.td_
                                            [ R.span { className: "price", children: [ R.text (formatGelLocalized locale d.priceTetri) ] }
                                            , if d.priceTetri <= 0 then
                                                R.div { className: "muted", children: [ R.text text.priceRequiredHint ] }
                                              else
                                                mempty
                                            ]
                                        , R.td_ [ R.span { className: "badge", children: [ R.text (text.stockPrefix <> show d.stock) ] } ]
                                        , R.td_
                                            [ R.div
                                                { className: "row"
                                                , children:
                                                    [ R.button
                                                        { type: "button"
                                                        , className: "btn btn-sm"
                                                        , onClick: handler_ (setEditing (Just (draftToForm d)))
                                                        , children: [ R.text text.openOrder ]
                                                        }
                                                    , R.button
                                                        { type: "button"
                                                        , className: "btn btn-primary btn-sm"
                                                        , disabled: busy || d.priceTetri <= 0
                                                        , onClick: handler_ (actions.onPublish d.id)
                                                        , children: [ R.text text.publishDraftBtn ]
                                                        }
                                                    ]
                                                }
                                            ]
                                        ]
                                    }
                              )
                          ]
                      }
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
