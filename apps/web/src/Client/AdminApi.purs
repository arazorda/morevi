-- | Browser HTTP client for Morevi admin JSON API routes (orders, alerts, in-shop sales,
-- | Discogs/WordPress imports, and draft publishing). Kept separate from `Client.Api` so
-- | `Admin.Dashboard`'s lazy chunk keeps admin endpoints out of the storefront bundle.
module Client.AdminApi
  ( AdminAlertRowDto
  , AdminAlertsDto
  , AdminOutboxRowDto
  , AdminProductDto
  , CategorySummaryDto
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
  ) where

import Prelude

import Catalogue.Types (CatalogueCategory, CatalogueTrack)
import Client.Api (AdminOrderDto, OrderDto, getJson, patchJson, postJson)
import Data.Either (Either)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff (Aff)
import Morevi.Discogs (trimAscii)

type AdminAlertRowDto =
  { orderId :: String
  , orderNumber :: String
  , kind :: String
  , sendState :: String
  , createdAt :: Number
  }

type AdminOutboxRowDto =
  { id :: String
  , orderId :: String
  , orderNumber :: String
  , recipient :: String
  , language :: String
  , kind :: String
  , state :: String
  , attempts :: Int
  , createdAt :: Number
  }

type AdminAlertsDto =
  { alerts :: Array AdminAlertRowDto
  , failedOutbox :: Array AdminOutboxRowDto
  , stuckOrders :: Array OrderDto
  }

type AdminProductDto =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , priceTetri :: Int
  , stock :: Int
  , reservedOnline :: Int
  , coverImageUrl :: String
  , status :: String
  }

type DiscogsFolderDto =
  { id :: Int
  , name :: String
  , count :: Int
  }

type DiscogsRunDto =
  { id :: String
  , source :: String
  , username :: String
  , folderId :: Int
  , state :: String
  , processedCount :: Int
  , createdCount :: Int
  , skippedCount :: Int
  , lastError :: String
  , startedAt :: Number
  , updatedAt :: Number
  }

type CategorySummaryDto =
  { id :: String
  , slug :: String
  , name :: String
  , activeCount :: Int
  , draftCount :: Int
  }

type DraftProductDto =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , year :: Maybe Int
  , country :: String
  , format :: String
  , condition :: String
  , sleeveCondition :: String
  , priceTetri :: Int
  , stock :: Int
  , descriptionKa :: String
  , descriptionEn :: String
  , coverImageUrl :: String
  , imageUrls :: Array String
  , tracks :: Array CatalogueTrack
  , videos :: Array { uri :: String, title :: String }
  , categories :: Array CatalogueCategory
  , discogsNotes :: String
  , discogsReleaseId :: Maybe Int
  , discogsInstanceId :: Maybe Int
  , discogsFolderId :: Maybe Int
  , existingSameReleaseCount :: Int
  , status :: String
  , createdAt :: Number
  , updatedAt :: Number
  }

data SoldInShopOutcomeDto
  = SoldInShopOk { remainingStock :: Int, activeOnlineReservations :: Int }
  | SoldInShopWarn { availableStock :: Int, reservedOnline :: Int }

type RawSoldInShopResponse =
  { warning :: Boolean
  , remainingStock :: Maybe Int
  , activeOnlineReservations :: Maybe Int
  , availableStock :: Maybe Int
  , reservedOnline :: Maybe Int
  }

adminFetchOrders :: Maybe String -> Aff (Either { code :: String, message :: String } (Array AdminOrderDto))
adminFetchOrders mState = do
  let
    url = case mState of
      Just st | trimAscii st /= "" -> "/api/admin/orders?limit=100&state=" <> trimAscii st
      _ -> "/api/admin/orders?limit=100"
  res :: Either _ { orders :: Array AdminOrderDto } <- getJson url
  pure (map _.orders res)

adminMarkOrderReady :: String -> Aff (Either { code :: String, message :: String } OrderDto)
adminMarkOrderReady orderId = do
  res :: Either _ { order :: OrderDto } <- postJson ("/api/admin/orders/" <> orderId <> "/ready") {}
  pure (map _.order res)

adminMarkOrderPickedUp :: String -> Aff (Either { code :: String, message :: String } OrderDto)
adminMarkOrderPickedUp orderId = do
  res :: Either _ { order :: OrderDto } <- postJson ("/api/admin/orders/" <> orderId <> "/pickup") {}
  pure (map _.order res)

adminCancelOrder :: { orderId :: String, restock :: Boolean } -> Aff (Either { code :: String, message :: String } OrderDto)
adminCancelOrder { orderId, restock } = do
  res :: Either _ { order :: OrderDto } <- postJson ("/api/admin/orders/" <> orderId <> "/cancel") { restock }
  pure (map _.order res)

adminFetchAlerts :: Aff (Either { code :: String, message :: String } AdminAlertsDto)
adminFetchAlerts = getJson "/api/admin/alerts"

adminFetchProducts :: Aff (Either { code :: String, message :: String } (Array AdminProductDto))
adminFetchProducts = do
  res :: Either _ { products :: Array AdminProductDto } <- getJson "/api/admin/products?limit=200"
  pure (map _.products res)

adminSoldInShop :: { productId :: String, quantity :: Int } -> Aff (Either { code :: String, message :: String } SoldInShopOutcomeDto)
adminSoldInShop { productId, quantity } = do
  res :: Either _ RawSoldInShopResponse <- postJson ("/api/admin/products/" <> productId <> "/sold-in-shop") { quantity }
  pure $ res <#> \r ->
    if r.warning then
      SoldInShopWarn
        { availableStock: fromMaybe 0 r.availableStock
        , reservedOnline: fromMaybe 0 r.reservedOnline
        }
    else
      SoldInShopOk
        { remainingStock: fromMaybe 0 r.remainingStock
        , activeOnlineReservations: fromMaybe 0 r.activeOnlineReservations
        }

adminFetchDiscogsFolders :: Aff (Either { code :: String, message :: String } { username :: String, folders :: Array DiscogsFolderDto })
adminFetchDiscogsFolders = getJson "/api/admin/discogs/folders"

adminFetchDiscogsRuns :: Aff (Either { code :: String, message :: String } { activeRun :: Maybe DiscogsRunDto, runs :: Array DiscogsRunDto })
adminFetchDiscogsRuns = getJson "/api/admin/discogs/runs?limit=20"

adminStartDiscogsImport :: { folderId :: Int } -> Aff (Either { code :: String, message :: String } DiscogsRunDto)
adminStartDiscogsImport payload = do
  res :: Either _ { run :: DiscogsRunDto } <- postJson "/api/admin/discogs/import" payload
  pure (map _.run res)

adminCancelImportRun :: { runId :: String, reason :: String } -> Aff (Either { code :: String, message :: String } DiscogsRunDto)
adminCancelImportRun { runId, reason } = do
  res :: Either _ { run :: DiscogsRunDto } <- postJson ("/api/admin/discogs/runs/" <> runId <> "/cancel") { reason }
  pure (map _.run res)

adminFetchWpRuns :: Aff (Either { code :: String, message :: String } { configured :: Boolean, host :: String, activeRun :: Maybe DiscogsRunDto, runs :: Array DiscogsRunDto })
adminFetchWpRuns = getJson "/api/admin/wordpress/runs?limit=20"

adminStartWpImport :: Aff (Either { code :: String, message :: String } DiscogsRunDto)
adminStartWpImport = do
  res :: Either _ { run :: DiscogsRunDto } <- postJson "/api/admin/wordpress/import" {}
  pure (map _.run res)

adminCancelWpRun :: { runId :: String, reason :: String } -> Aff (Either { code :: String, message :: String } DiscogsRunDto)
adminCancelWpRun { runId, reason } = do
  res :: Either _ { run :: DiscogsRunDto } <- postJson ("/api/admin/wordpress/runs/" <> runId <> "/cancel") { reason }
  pure (map _.run res)

adminFetchDrafts :: Aff (Either { code :: String, message :: String } { drafts :: Array DraftProductDto, categories :: Array CategorySummaryDto })
adminFetchDrafts = getJson "/api/admin/drafts?limit=100"

adminUpdateDraft
  :: String
  -> { artist :: String
     , title :: String
     , label :: String
     , catno :: String
     , year :: Maybe Int
     , clearYear :: Boolean
     , condition :: String
     , priceTetri :: Int
     , stock :: Int
     , coverImageUrl :: String
     , descriptionKa :: String
     , descriptionEn :: String
     , categories :: Array String
     }
  -> Aff (Either { code :: String, message :: String } DraftProductDto)
adminUpdateDraft productId payload = do
  res :: Either _ { draft :: DraftProductDto } <- patchJson ("/api/admin/drafts/" <> productId) payload
  pure (map _.draft res)

adminPublishDraft :: String -> Aff (Either { code :: String, message :: String } Unit)
adminPublishDraft productId = do
  res :: Either _ { ok :: Boolean } <- postJson ("/api/admin/drafts/" <> productId <> "/publish") {}
  pure (void res)
