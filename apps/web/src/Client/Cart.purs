-- | Browser-side shopping cart persisted in `localStorage` and synchronized across components
-- | and tabs via window events. SSR-safe: never throws when called outside a browser window.
module Client.Cart
  ( CartEntry
  , addToCart
  , cartCount
  , cartTotalTetri
  , clearCart
  , loadCart
  , removeFromCart
  , saveCart
  , setCartQuantity
  , subscribeCart
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (sum)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (try)
import Web.Event.CustomEvent as CustomEvent
import Web.Event.Event (EventType(..))
import Web.Event.EventTarget (addEventListener, dispatchEvent, eventListener, removeEventListener)
import Web.HTML (window)
import Web.HTML.Window as Window
import Web.Storage.Storage as Storage
import Yoga.JSON as JSON

type CartEntry =
  { productId :: String
  , slug :: String
  , artist :: String
  , title :: String
  , coverImageUrl :: String
  , priceTetri :: Int
  , stock :: Int
  , quantity :: Int
  }

cartStorageKey :: String
cartStorageKey = "morevi_cart_v1"

cartEventType :: EventType
cartEventType = EventType "morevi-cart-updated"

storageEventType :: EventType
storageEventType = EventType "storage"

loadCart :: Effect (Array CartEntry)
loadCart = do
  res <- try do
    win <- window
    storage <- Window.localStorage win
    mRaw <- Storage.getItem cartStorageKey storage
    pure case mRaw of
      Nothing -> []
      Just raw -> case JSON.readJSON raw of
        Right (items :: Array CartEntry) -> Array.filter (\i -> i.quantity > 0 && i.productId /= "") items
        Left _ -> []
  pure case res of
    Right items -> items
    Left _ -> []

saveCart :: Array CartEntry -> Effect Unit
saveCart items = do
  void $ try do
    win <- window
    storage <- Window.localStorage win
    Storage.setItem cartStorageKey (JSON.writeJSON items) storage
    ev <- CustomEvent.new cartEventType
    void $ dispatchEvent (CustomEvent.toEvent ev) (Window.toEventTarget win)

addToCart :: CartEntry -> Effect (Array CartEntry)
addToCart entry = do
  current <- loadCart
  let
    maxStock = max 1 entry.stock
    updated =
      if Array.any (\i -> i.productId == entry.productId) current then
        map
          ( \i ->
              if i.productId == entry.productId then
                i
                  { priceTetri = entry.priceTetri
                  , stock = entry.stock
                  , coverImageUrl = entry.coverImageUrl
                  , quantity = min maxStock (i.quantity + max 1 entry.quantity)
                  }
              else
                i
          )
          current
      else
        Array.snoc current (entry { quantity = min maxStock (max 1 entry.quantity) })
  saveCart updated
  pure updated

setCartQuantity :: String -> Int -> Effect (Array CartEntry)
setCartQuantity productId qty = do
  current <- loadCart
  let
    updated =
      if qty <= 0 then
        Array.filter (\i -> i.productId /= productId) current
      else
        map
          ( \i ->
              if i.productId == productId then
                i { quantity = min (max 1 i.stock) qty }
              else
                i
          )
          current
  saveCart updated
  pure updated

removeFromCart :: String -> Effect (Array CartEntry)
removeFromCart productId = setCartQuantity productId 0

clearCart :: Effect Unit
clearCart = saveCart []

cartCount :: Array CartEntry -> Int
cartCount = sum <<< map _.quantity

cartTotalTetri :: Array CartEntry -> Int
cartTotalTetri = sum <<< map (\i -> i.priceTetri * i.quantity)

subscribeCart :: (Array CartEntry -> Effect Unit) -> Effect (Effect Unit)
subscribeCart onUpdate = do
  res <- try do
    win <- window
    let target = Window.toEventTarget win
    listener <- eventListener \_ -> loadCart >>= onUpdate
    addEventListener cartEventType listener false target
    addEventListener storageEventType listener false target
    pure do
      void $ try do
        removeEventListener cartEventType listener false target
        removeEventListener storageEventType listener false target
  pure case res of
    Right unsubscribe -> unsubscribe
    Left _ -> pure unit
