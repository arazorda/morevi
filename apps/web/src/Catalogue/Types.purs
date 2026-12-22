-- | Shared catalogue record shapes used across loaders, routes, and server queries.
module Catalogue.Types
  ( RecordSummary
  , RecordDetail
  ) where

type RecordSummary =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , priceTetri :: Int
  , stock :: Int
  }

type RecordDetail =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , priceTetri :: Int
  , stock :: Int
  , descriptionKa :: String
  , descriptionEn :: String
  }
