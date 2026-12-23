-- | WooCommerce REST API v3 client for Phase 5 WordPress migration.
-- | Fetches products, customers, and historical orders in bounded, resumable chunks.
module WordPress
  ( module Types
  , fetchCustomersPage
  , fetchImportChunk
  , fetchOrdersPage
  , fetchProductsPage
  ) where

import Prelude

import Data.Array as Array
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Now (now)
import WordPress.Server (HttpOutcome(..))
import WordPress.Server as Server
import WordPress.Types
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
  ) as Types
import WordPress.Types
  ( WpChunkBudget
  , WpChunkResult
  , WpChunkStopReason(..)
  , WpConfig
  , WpCustomer
  , WpError(..)
  , WpImportCursor
  , WpImportStage(..)
  , WpOrder
  , WpPage
  , WpProduct
  , classifyHttpStatus
  , decodeCustomersPage
  , decodeOrdersPage
  , decodeProductsPage
  , validateConfig
  )

fetchProductsPage :: WpConfig -> { page :: Int, perPage :: Int } -> Aff (Either WpError (WpPage WpProduct))
fetchProductsPage cfg req = case validateConfig cfg of
  Left err -> pure (Left err)
  Right _ ->
    parsePage decodeProductsPage <$> Server.getProductsPage cfg
      { page: max 1 req.page
      , perPage: clamp 1 100 req.perPage
      }

fetchCustomersPage :: WpConfig -> { page :: Int, perPage :: Int } -> Aff (Either WpError (WpPage WpCustomer))
fetchCustomersPage cfg req = case validateConfig cfg of
  Left err -> pure (Left err)
  Right _ ->
    parsePage decodeCustomersPage <$> Server.getCustomersPage cfg
      { page: max 1 req.page
      , perPage: clamp 1 100 req.perPage
      }

fetchOrdersPage :: WpConfig -> { page :: Int, perPage :: Int } -> Aff (Either WpError (WpPage WpOrder))
fetchOrdersPage cfg req = case validateConfig cfg of
  Left err -> pure (Left err)
  Right _ ->
    parsePage decodeOrdersPage <$> Server.getOrdersPage cfg
      { page: max 1 req.page
      , perPage: clamp 1 100 req.perPage
      }

-- | Advances a resumable WordPress import by at most `budget.maxPages` pages and
-- | `budget.maxDurationMs` milliseconds, stepping `products` -> `customers` -> `orders` -> `done`.
fetchImportChunk :: WpConfig -> WpChunkBudget -> WpImportCursor -> Aff WpChunkResult
fetchImportChunk cfg budget startCursor = case validateConfig cfg of
  Left err ->
    pure
      { products: []
      , customers: []
      , orders: []
      , nextCursor: startCursor
      , requestsMade: 0
      , stopReason: WpChunkError err
      }
  Right _ -> do
    startedMs <- nowMs
    go startedMs
      { products: []
      , customers: []
      , orders: []
      , cursor: startCursor
      , requestsMade: 0
      }
  where
  maxPages = max 1 budget.maxPages
  maxDur = toNumber (max 1 budget.maxDurationMs)

  go startedMs acc = do
    if acc.cursor.stage == WpStageDone then
      pure (finish acc WpChunkCompleted)
    else if acc.requestsMade >= maxPages then
      pure (finish acc WpChunkPageBudgetReached)
    else do
      elapsed <- (_ - startedMs) <$> nowMs
      if acc.requestsMade > 0 && elapsed >= maxDur then
        pure (finish acc WpChunkTimeBudgetReached)
      else
        case acc.cursor.stage of
          WpStageDone -> pure (finish acc WpChunkCompleted)
          WpStageProducts -> do
            res <- fetchProductsPage cfg { page: acc.cursor.nextPage, perPage: acc.cursor.perPage }
            case res of
              Left err -> pure (finish acc (WpChunkError err))
              Right page ->
                let
                  nextCur = advanceCursor acc.cursor (Array.length page.items) page.totalPages
                  nextAcc = acc
                    { products = acc.products <> page.items
                    , cursor = nextCur
                    , requestsMade = acc.requestsMade + 1
                    }
                in
                  go startedMs nextAcc
          WpStageCustomers -> do
            res <- fetchCustomersPage cfg { page: acc.cursor.nextPage, perPage: acc.cursor.perPage }
            case res of
              Left err -> pure (finish acc (WpChunkError err))
              Right page ->
                let
                  nextCur = advanceCursor acc.cursor (Array.length page.items) page.totalPages
                  nextAcc = acc
                    { customers = acc.customers <> page.items
                    , cursor = nextCur
                    , requestsMade = acc.requestsMade + 1
                    }
                in
                  go startedMs nextAcc
          WpStageOrders -> do
            res <- fetchOrdersPage cfg { page: acc.cursor.nextPage, perPage: acc.cursor.perPage }
            case res of
              Left err -> pure (finish acc (WpChunkError err))
              Right page ->
                let
                  nextCur = advanceCursor acc.cursor (Array.length page.items) page.totalPages
                  nextAcc = acc
                    { orders = acc.orders <> page.items
                    , cursor = nextCur
                    , requestsMade = acc.requestsMade + 1
                    }
                in
                  go startedMs nextAcc

  finish acc stopReason =
    { products: acc.products
    , customers: acc.customers
    , orders: acc.orders
    , nextCursor: acc.cursor
    , requestsMade: acc.requestsMade
    , stopReason
    }

advanceCursor :: WpImportCursor -> Int -> Maybe Int -> WpImportCursor
advanceCursor cur fetchedCount totalPages =
  let
    stageFinished =
      fetchedCount == 0
        || fetchedCount < cur.perPage
        || case totalPages of
          Just tp -> cur.nextPage >= tp
          Nothing -> false
  in
    if stageFinished then
      { stage: nextStage cur.stage
      , nextPage: 1
      , perPage: cur.perPage
      , totalPages: Nothing
      }
    else
      cur
        { nextPage = cur.nextPage + 1
        , totalPages = totalPages
        }

nextStage :: WpImportStage -> WpImportStage
nextStage = case _ of
  WpStageProducts -> WpStageCustomers
  WpStageCustomers -> WpStageOrders
  WpStageOrders -> WpStageDone
  WpStageDone -> WpStageDone

parsePage :: forall a. (String -> Either String (Array a)) -> HttpOutcome -> Either WpError (WpPage a)
parsePage decoder = case _ of
  HttpTimeout -> Left WpTimeout
  HttpNetworkError msg -> Left (WpNetworkError msg)
  HttpResponse res
    | res.status >= 200 && res.status < 300 ->
        case decoder res.body of
          Left err -> Left (WpDecodeError err)
          Right items ->
            Right
              { items
              , totalPages: res.totalPages
              , totalItems: res.totalItems
              }
    | otherwise ->
        Left (classifyHttpStatus res.status res.retryAfterSeconds res.body)

nowMs :: Aff Number
nowMs = liftEffect (unwrap <<< unInstant <$> now)
