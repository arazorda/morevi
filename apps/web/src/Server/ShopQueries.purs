-- | Shared database query contract matching `Turso.Shop` 1-to-1 so `apps/web` API routes
-- | stay decoupled from concrete SQL and can plug in `Turso.Shop` or an in-memory test DB.
module Server.ShopQueries
  ( OrderEmailContext
  , SessionRecord
  , AdminAlertsOverview
  , UpsertProductInput
  , LegacyOrderSummary
  , AdminProductSummary
  , ShopQueries
  ) where

import Prelude

import Data.Maybe (Maybe)
import Effect.Aff (Aff)
import Morevi.Money (Money)
import Morevi.Shop.Types (AlertRecord, OrderRecord, OutboxItem)
import Morevi.Time (Timestamp)

type OrderEmailContext =
  { items :: Array { title :: String, quantity :: Int, unitPrice :: Money, lineTotal :: Money }
  , total :: Money
  }

type SessionRecord =
  { id :: String
  , email :: String
  , isAdmin :: Boolean
  , expiresAt :: Timestamp
  }

type AdminAlertsOverview =
  { alerts :: Array AlertRecord
  , failedOutbox :: Array OutboxItem
  , stuckOrders :: Array OrderRecord
  }

type UpsertProductInput =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , priceTetri :: Int
  , stock :: Int
  , descriptionKa :: String
  , descriptionEn :: String
  , status :: String
  }

type LegacyOrderSummary =
  { id :: String
  , orderNumber :: String
  , status :: String
  , totalTetri :: Int
  , currency :: String
  , itemsJson :: String
  , createdAt :: Timestamp
  }

type AdminProductSummary =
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

type ShopQueries =
  { findOrderByAccessToken :: String -> Aff (Maybe OrderRecord)
  , listOrdersByCustomerEmail :: String -> Aff (Array OrderRecord)
  , listLegacyOrdersByCustomerEmail :: String -> Aff (Array LegacyOrderSummary)
  , listAdminOrders :: { limit :: Int, state :: Maybe String } -> Aff (Array OrderRecord)
  , listAdminActiveProducts :: { limit :: Int } -> Aff (Array AdminProductSummary)
  , findOrderEmailContext :: String -> Aff (Maybe OrderEmailContext)
  , createSession :: { id :: String, tokenHash :: String, email :: String, createdAt :: Timestamp, expiresAt :: Timestamp } -> Aff Unit
  , findSessionByTokenHash :: { tokenHash :: String, now :: Timestamp } -> Aff (Maybe SessionRecord)
  , deleteSessionByTokenHash :: String -> Aff Unit
  , isAdminEmail :: String -> Aff Boolean
  , listAdminAlertsOverview :: Timestamp -> Aff AdminAlertsOverview
  , pruneExpiredAuth :: Timestamp -> Aff { deletedSessions :: Int, deletedLoginCodes :: Int }
  , upsertProduct :: UpsertProductInput -> Aff Unit
  , addAdminEmail :: String -> Aff Unit
  }
