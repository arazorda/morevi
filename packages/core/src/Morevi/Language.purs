-- | Languages supported by Morevi: Georgian (`Ka` at `/`) and English (`En` at `/en`).
-- | All translated text uses `Bilingual` so a missing translation does not compile.
module Morevi.Language
  ( Bilingual
  , Language(..)
  , bankLocale
  , defaultLanguage
  , inLanguage
  , languageCode
  , mapBilingual
  , otherLanguage
  , parseLanguageCode
  , pathPrefix
  , sameInBoth
  ) where

import Prelude

import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))

data Language
  = Ka
  | En

derive instance Eq Language
derive instance Ord Language
derive instance Generic Language _

instance Show Language where
  show Ka = "Ka"
  show En = "En"

-- | Total bilingual record: both Georgian and English values are required.
type Bilingual a =
  { ka :: a
  , en :: a
  }

defaultLanguage :: Language
defaultLanguage = Ka

otherLanguage :: Language -> Language
otherLanguage Ka = En
otherLanguage En = Ka

inLanguage :: forall a. Language -> Bilingual a -> a
inLanguage Ka text = text.ka
inLanguage En text = text.en

mapBilingual :: forall a b. (a -> b) -> Bilingual a -> Bilingual b
mapBilingual f text = { ka: f text.ka, en: f text.en }

sameInBoth :: forall a. a -> Bilingual a
sameInBoth value = { ka: value, en: value }

languageCode :: Language -> String
languageCode Ka = "ka"
languageCode En = "en"

parseLanguageCode :: String -> Maybe Language
parseLanguageCode = case _ of
  "ka" -> Just Ka
  "en" -> Just En
  _ -> Nothing

pathPrefix :: Language -> String
pathPrefix Ka = ""
pathPrefix En = "/en"

bankLocale :: Language -> String
bankLocale = languageCode
