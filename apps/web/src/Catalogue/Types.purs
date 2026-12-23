-- | Shared catalogue record shapes used across loaders, routes, and server queries.
module Catalogue.Types
  ( CatalogueCategory
  , CatalogueTrack
  , RecordSummary
  , RecordDetail
  ) where

import Data.Maybe (Maybe)

type CatalogueCategory =
  { slug :: String
  , name :: String
  }

type CatalogueTrack =
  { position :: String
  , title :: String
  , duration :: String
  , trackType :: Maybe String
  , youtubeUrl :: Maybe String
  }

type RecordSummary =
  { id :: String
  , slug :: String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , year :: Maybe Int
  , condition :: String
  , priceTetri :: Int
  , stock :: Int
  , coverImageUrl :: String
  , categories :: Array CatalogueCategory
  }

type RecordDetail =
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
  , categories :: Array CatalogueCategory
  }
