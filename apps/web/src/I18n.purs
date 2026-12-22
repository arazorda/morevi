-- | Languages of Morevi: Georgian at `/` and English at `/en`, sharing one route tree.
-- | All UI copy lives in one record type so a missing translation is a compile error.
module I18n
  ( Locale(..)
  , Copy
  , locales
  , getSiteOrigin
  , copy
  ) where

import Prelude

import Data.Maybe (fromMaybe)
import Effect (Effect)
import TanStack.Router (Locales, defineLocales)
import TanStack.Start (getPublicEnv)
import Type.Proxy (Proxy(..))

data Locale = Georgian | English

locales :: Locales Locale
locales = defineLocales
  { code: case _ of
      Georgian -> "ka"
      English -> "en"
  , default: Georgian
  , prefixed: [ English ]
  }

getSiteOrigin :: Effect String
getSiteOrigin = fromMaybe "https://morevi.ge" <$> getPublicEnv (Proxy :: Proxy "VITE_SITE_ORIGIN")

type Copy =
  { siteName :: String
  , tagline :: String
  , catalogueHeading :: String
  , catalogueEmpty :: String
  , homeLink :: String
  , sampleRecordLink :: String
  , missingRecordLink :: String
  , otherLanguage :: String
  , labelPrefix :: String
  , pricePrefix :: String
  , stockPrefix :: String
  , outOfStock :: String
  , backToCatalogue :: String
  , notFoundHeading :: String
  , notFoundBody :: String
  , skeletonHeading :: String
  , skeletonNote :: String
  , currency :: String
  }

copy :: Locale -> Copy
copy = case _ of
  Georgian ->
    { siteName: "მორევი"
    , tagline: "ვინილის ფირფიტების მაღაზია · Phase 0b სკელეტი"
    , catalogueHeading: "კატალოგი"
    , catalogueEmpty: "კატალოგი ჯერ ცარიელია — გაუშვით /api/turso-check საწყისი მონაცემების შესავსებად."
    , homeLink: "კატალოგი"
    , sampleRecordLink: "ნიმუში ფირფიტა"
    , missingRecordLink: "404 ნიმუში"
    , otherLanguage: "English"
    , labelPrefix: "ლეიბლი: "
    , pricePrefix: "ფასი: "
    , stockPrefix: "მარაგში: "
    , outOfStock: "ამოიწურა"
    , backToCatalogue: "კატალოგში დაბრუნება"
    , notFoundHeading: "404 — ვერ მოიძებნა"
    , notFoundBody: "მოთხოვნილი გვერდი ან ფირფიტა არ არსებობს."
    , skeletonHeading: "სისტემის შემოწმებები"
    , skeletonNote: "საჯარო გვერდები კეშირდება Vercel CDN-ზე ტეგებით და ქუქებს არ კითხულობს."
    , currency: "₾"
    }
  English ->
    { siteName: "Morevi"
    , tagline: "Vinyl record shop · Phase 0b walking skeleton"
    , catalogueHeading: "Catalogue"
    , catalogueEmpty: "Catalogue is empty — run POST /api/turso-check to initialize sample records."
    , homeLink: "Catalogue"
    , sampleRecordLink: "Sample record"
    , missingRecordLink: "404 sample"
    , otherLanguage: "ქართული"
    , labelPrefix: "Label: "
    , pricePrefix: "Price: "
    , stockPrefix: "In stock: "
    , outOfStock: "Sold out"
    , backToCatalogue: "Back to catalogue"
    , notFoundHeading: "404 — Not Found"
    , notFoundBody: "The requested page or record does not exist."
    , skeletonHeading: "Skeleton checks"
    , skeletonNote: "Public pages are cached on Vercel's CDN with cache tags and never read cookies."
    , currency: "GEL"
    }
