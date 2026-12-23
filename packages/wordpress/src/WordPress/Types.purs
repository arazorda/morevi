-- | Domain types, WooCommerce REST API v3 JSON decoders, and resumable multi-stage
-- | (`products` -> `customers` -> `orders`) import cursor state.
module WordPress.Types
  ( WpCategory
  , WpChunkBudget
  , WpChunkResult
  , WpChunkStopReason(..)
  , WpConfig
  , WpCustomer
  , WpError(..)
  , WpImage
  , WpImportCursor
  , WpImportStage(..)
  , WpOrder
  , WpOrderItem
  , WpPage
  , WpProduct
  , classifyHttpStatus
  , decodeCustomersPage
  , decodeImportCursor
  , decodeOrdersPage
  , decodeProductsPage
  , defaultChunkBudget
  , defaultConfig
  , encodeImportCursor
  , initImportCursor
  , isRetryableError
  , parseHeaderInt
  , parseStageCode
  , stageCode
  , validateConfig
  ) where

import Prelude

import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, stripPrefix, stripSuffix, trim)
import Data.String as String
import Foreign (renderForeignError)
import Yoga.JSON (class ReadForeign, readJSON, writeJSON)

type WpConfig =
  { host :: String
  , consumerKey :: String
  , consumerSecret :: String
  , timeoutMs :: Int
  }

defaultConfig :: { host :: String, consumerKey :: String, consumerSecret :: String } -> WpConfig
defaultConfig { host, consumerKey, consumerSecret } =
  { host: stripTrailingSlashes (trim host)
  , consumerKey: trim consumerKey
  , consumerSecret: trim consumerSecret
  , timeoutMs: 15000
  }

stripTrailingSlashes :: String -> String
stripTrailingSlashes s = case stripSuffix (Pattern "/") s of
  Just rest -> stripTrailingSlashes rest
  Nothing -> s

data WpError
  = WpRateLimited
      { retryAfterSeconds :: Maybe Int
      , body :: String
      }
  | WpUnauthorized
      { status :: Int
      , body :: String
      }
  | WpNotFound
      { body :: String
      }
  | WpHttpError
      { status :: Int
      , retryable :: Boolean
      , body :: String
      }
  | WpDecodeError String
  | WpTimeout
  | WpNetworkError String
  | WpInvalidConfig String

derive instance Eq WpError

instance Show WpError where
  show = case _ of
    WpRateLimited r -> "(WpRateLimited " <> show r <> ")"
    WpUnauthorized r -> "(WpUnauthorized " <> show r <> ")"
    WpNotFound r -> "(WpNotFound " <> show r <> ")"
    WpHttpError r -> "(WpHttpError " <> show r <> ")"
    WpDecodeError msg -> "(WpDecodeError " <> show msg <> ")"
    WpTimeout -> "WpTimeout"
    WpNetworkError msg -> "(WpNetworkError " <> show msg <> ")"
    WpInvalidConfig msg -> "(WpInvalidConfig " <> show msg <> ")"

isRetryableError :: WpError -> Boolean
isRetryableError = case _ of
  WpRateLimited _ -> true
  WpHttpError { retryable } -> retryable
  WpTimeout -> true
  WpNetworkError _ -> true
  WpUnauthorized _ -> false
  WpNotFound _ -> false
  WpDecodeError _ -> false
  WpInvalidConfig _ -> false

hasHttpScheme :: String -> Boolean
hasHttpScheme s =
  stripPrefix (Pattern "https://") s /= Nothing
    || stripPrefix (Pattern "http://") s /= Nothing

validateConfig :: WpConfig -> Either WpError Unit
validateConfig cfg
  | trim cfg.host == "" = Left (WpInvalidConfig "WP_HOST must not be empty")
  | not (hasHttpScheme (trim cfg.host)) = Left (WpInvalidConfig "WP_HOST must start with http:// or https://")
  | trim cfg.consumerKey == "" = Left (WpInvalidConfig "WP_KEY must not be empty")
  | trim cfg.consumerSecret == "" = Left (WpInvalidConfig "WP_SECRET must not be empty")
  | otherwise = Right unit

classifyHttpStatus :: Int -> Maybe Int -> String -> WpError
classifyHttpStatus status retryAfterSeconds body
  | status == 429 = WpRateLimited { retryAfterSeconds, body }
  | status == 401 || status == 403 = WpUnauthorized { status, body }
  | status == 404 = WpNotFound { body }
  | status == 408 || (status >= 500 && status <= 599) = WpHttpError { status, retryable: true, body }
  | otherwise = WpHttpError { status, retryable: false, body }

parseHeaderInt :: String -> Maybe Int
parseHeaderInt raw = case Int.fromString (trim raw) of
  Just n | n >= 0 -> Just n
  _ -> Nothing

type WpCategory =
  { id :: Int
  , name :: String
  , slug :: String
  }

type WpImage =
  { src :: String
  , alt :: String
  }

type WpProduct =
  { id :: Int
  , name :: String
  , slug :: String
  , permalink :: Maybe String
  , status :: String
  , shortDescription :: String
  , description :: String
  , price :: String
  , regularPrice :: String
  , manageStock :: Boolean
  , stockQuantity :: Maybe Int
  , stockStatus :: String
  , images :: Array WpImage
  , categories :: Array WpCategory
  , dateCreated :: Maybe String
  }

type WpCustomer =
  { id :: Int
  , email :: String
  , firstName :: String
  , lastName :: String
  , phone :: String
  , dateCreated :: Maybe String
  }

type WpOrderItem =
  { name :: String
  , quantity :: Int
  , total :: String
  , productId :: Maybe Int
  , sku :: String
  }

type WpOrder =
  { id :: Int
  , number :: String
  , status :: String
  , currency :: String
  , total :: String
  , customerEmail :: String
  , customerName :: String
  , customerPhone :: String
  , items :: Array WpOrderItem
  , dateCreated :: Maybe String
  }

type WpPage a =
  { items :: Array a
  , totalPages :: Maybe Int
  , totalItems :: Maybe Int
  }

data WpImportStage
  = WpStageProducts
  | WpStageCustomers
  | WpStageOrders
  | WpStageDone

derive instance Eq WpImportStage

instance Show WpImportStage where
  show = stageCode

stageCode :: WpImportStage -> String
stageCode = case _ of
  WpStageProducts -> "products"
  WpStageCustomers -> "customers"
  WpStageOrders -> "orders"
  WpStageDone -> "done"

parseStageCode :: String -> Maybe WpImportStage
parseStageCode = case _ of
  "products" -> Just WpStageProducts
  "customers" -> Just WpStageCustomers
  "orders" -> Just WpStageOrders
  "done" -> Just WpStageDone
  _ -> Nothing

type WpImportCursor =
  { stage :: WpImportStage
  , nextPage :: Int
  , perPage :: Int
  , totalPages :: Maybe Int
  }

type SerializedWpCursor =
  { stage :: String
  , nextPage :: Int
  , perPage :: Int
  , totalPages :: Maybe Int
  }

initImportCursor :: { perPage :: Int } -> WpImportCursor
initImportCursor { perPage } =
  { stage: WpStageProducts
  , nextPage: 1
  , perPage: clamp 1 100 perPage
  , totalPages: Nothing
  }

encodeImportCursor :: WpImportCursor -> String
encodeImportCursor c = writeJSON
  ( { stage: stageCode c.stage
    , nextPage: c.nextPage
    , perPage: c.perPage
    , totalPages: c.totalPages
    } :: SerializedWpCursor
  )

decodeImportCursor :: String -> Either String WpImportCursor
decodeImportCursor raw = do
  s :: SerializedWpCursor <- decodeJson "wordpress cursor" raw
  stage <- case parseStageCode s.stage of
    Just st -> Right st
    Nothing -> Left ("unknown wordpress import stage: " <> s.stage)
  if s.nextPage < 1 then
    Left "wordpress cursor nextPage must be >= 1"
  else if s.perPage < 1 || s.perPage > 100 then
    Left "wordpress cursor perPage must be between 1 and 100"
  else
    Right
      { stage
      , nextPage: s.nextPage
      , perPage: s.perPage
      , totalPages: s.totalPages
      }

type WpChunkBudget =
  { maxPages :: Int
  , maxDurationMs :: Int
  }

-- | Safe default per cron tick: 4 paginated WooCommerce requests (~200 records) and
-- | a 3-minute budget (safely inside a 5-minute serverless function timeout).
defaultChunkBudget :: WpChunkBudget
defaultChunkBudget =
  { maxPages: 4
  , maxDurationMs: 180000
  }

data WpChunkStopReason
  = WpChunkCompleted
  | WpChunkPageBudgetReached
  | WpChunkTimeBudgetReached
  | WpChunkError WpError

derive instance Eq WpChunkStopReason

instance Show WpChunkStopReason where
  show = case _ of
    WpChunkCompleted -> "WpChunkCompleted"
    WpChunkPageBudgetReached -> "WpChunkPageBudgetReached"
    WpChunkTimeBudgetReached -> "WpChunkTimeBudgetReached"
    WpChunkError err -> "(WpChunkError " <> show err <> ")"

type WpChunkResult =
  { products :: Array WpProduct
  , customers :: Array WpCustomer
  , orders :: Array WpOrder
  , nextCursor :: WpImportCursor
  , requestsMade :: Int
  , stopReason :: WpChunkStopReason
  }

-- | Raw WooCommerce REST v3 decoders

type RawWpImage =
  { src :: Maybe String
  , alt :: Maybe String
  }

type RawWpCategory =
  { id :: Int
  , name :: String
  , slug :: Maybe String
  }

type RawWpProduct =
  { id :: Int
  , name :: String
  , slug :: String
  , permalink :: Maybe String
  , status :: Maybe String
  , short_description :: Maybe String
  , description :: Maybe String
  , price :: Maybe String
  , regular_price :: Maybe String
  , manage_stock :: Maybe Boolean
  , stock_quantity :: Maybe Int
  , stock_status :: Maybe String
  , images :: Maybe (Array RawWpImage)
  , categories :: Maybe (Array RawWpCategory)
  , date_created_gmt :: Maybe String
  , date_created :: Maybe String
  }

decodeProductsPage :: String -> Either String (Array WpProduct)
decodeProductsPage body = do
  rows :: Array RawWpProduct <- decodeJson "woocommerce products" body
  Right (map toProduct rows)
  where
  toProduct r =
    { id: r.id
    , name: r.name
    , slug: r.slug
    , permalink: nonEmpty r.permalink
    , status: fromMaybe "publish" (nonEmpty r.status)
    , shortDescription: fromMaybe "" r.short_description
    , description: fromMaybe "" r.description
    , price: fromMaybe "" r.price
    , regularPrice: fromMaybe "" r.regular_price
    , manageStock: fromMaybe false r.manage_stock
    , stockQuantity: r.stock_quantity
    , stockStatus: fromMaybe "instock" (nonEmpty r.stock_status)
    , images: Array.mapMaybe toImage (fromMaybe [] r.images)
    , categories: map toCategory (fromMaybe [] r.categories)
    , dateCreated: case nonEmpty r.date_created_gmt of
        Just d -> Just d
        Nothing -> nonEmpty r.date_created
    }

  toImage img = case nonEmpty img.src of
    Nothing -> Nothing
    Just src -> Just { src, alt: fromMaybe "" img.alt }

  toCategory c =
    { id: c.id
    , name: c.name
    , slug: fromMaybe "" c.slug
    }

type RawWpBilling =
  { first_name :: Maybe String
  , last_name :: Maybe String
  , email :: Maybe String
  , phone :: Maybe String
  }

type RawWpCustomer =
  { id :: Int
  , email :: Maybe String
  , first_name :: Maybe String
  , last_name :: Maybe String
  , billing :: Maybe RawWpBilling
  , date_created_gmt :: Maybe String
  , date_created :: Maybe String
  }

decodeCustomersPage :: String -> Either String (Array WpCustomer)
decodeCustomersPage body = do
  rows :: Array RawWpCustomer <- decodeJson "woocommerce customers" body
  Right (map toCustomer rows)
  where
  toCustomer r =
    let
      bFirst = r.billing >>= _.first_name >>= (nonEmpty <<< Just)
      bLast = r.billing >>= _.last_name >>= (nonEmpty <<< Just)
      bPhone = r.billing >>= _.phone >>= (nonEmpty <<< Just)
      bEmail = r.billing >>= _.email >>= (nonEmpty <<< Just)
    in
      { id: r.id
      , email: fromMaybe ""
          ( case nonEmpty r.email of
              Just e -> Just e
              Nothing -> bEmail
          )
      , firstName: fromMaybe ""
          ( case nonEmpty r.first_name of
              Just f -> Just f
              Nothing -> bFirst
          )
      , lastName: fromMaybe ""
          ( case nonEmpty r.last_name of
              Just l -> Just l
              Nothing -> bLast
          )
      , phone: fromMaybe "" bPhone
      , dateCreated: case nonEmpty r.date_created_gmt of
          Just d -> Just d
          Nothing -> nonEmpty r.date_created
      }

type RawWpOrderItem =
  { name :: String
  , quantity :: Int
  , total :: Maybe String
  , product_id :: Maybe Int
  , sku :: Maybe String
  }

type RawWpOrder =
  { id :: Int
  , number :: Maybe String
  , status :: Maybe String
  , currency :: Maybe String
  , total :: Maybe String
  , billing :: Maybe RawWpBilling
  , line_items :: Maybe (Array RawWpOrderItem)
  , date_created_gmt :: Maybe String
  , date_created :: Maybe String
  }

decodeOrdersPage :: String -> Either String (Array WpOrder)
decodeOrdersPage body = do
  rows :: Array RawWpOrder <- decodeJson "woocommerce orders" body
  Right (map toOrder rows)
  where
  toOrder r =
    let
      bEmail = fromMaybe "" (r.billing >>= _.email >>= (nonEmpty <<< Just))
      bFirst = fromMaybe "" (r.billing >>= _.first_name >>= (nonEmpty <<< Just))
      bLast = fromMaybe "" (r.billing >>= _.last_name >>= (nonEmpty <<< Just))
      bPhone = fromMaybe "" (r.billing >>= _.phone >>= (nonEmpty <<< Just))
      fullName = trim (bFirst <> " " <> bLast)
    in
      { id: r.id
      , number: fromMaybe (show r.id) (nonEmpty r.number)
      , status: fromMaybe "unknown" (nonEmpty r.status)
      , currency: fromMaybe "GEL" (nonEmpty r.currency)
      , total: fromMaybe "0.00" r.total
      , customerEmail: bEmail
      , customerName: fullName
      , customerPhone: bPhone
      , items: map toItem (fromMaybe [] r.line_items)
      , dateCreated: case nonEmpty r.date_created_gmt of
          Just d -> Just d
          Nothing -> nonEmpty r.date_created
      }

  toItem item =
    { name: item.name
    , quantity: item.quantity
    , total: fromMaybe "0.00" item.total
    , productId: item.product_id
    , sku: fromMaybe "" item.sku
    }

nonEmpty :: Maybe String -> Maybe String
nonEmpty = case _ of
  Just s ->
    let
      t = trim s
    in
      if String.length t == 0 then Nothing else Just t
  Nothing -> Nothing

decodeJson :: forall a. ReadForeign a => String -> String -> Either String a
decodeJson label raw =
  lmap (\errs -> label <> " decode error: " <> joinWith "; " (map renderForeignError (Array.fromFoldable errs))) (readJSON raw)
