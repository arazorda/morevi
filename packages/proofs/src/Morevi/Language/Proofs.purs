module Morevi.Language.Proofs where

import Data.Maybe (Maybe(..))
import Morevi.Language (Language(..), inLanguage, languageCode, otherLanguage, parseLanguageCode, sameInBoth)
import Proof (Theorem, qed, theorem, (===))

languageCodeRoundTrip :: Language -> Theorem
languageCodeRoundTrip lang = theorem (parseLanguageCode (languageCode lang) === Just lang) case lang of
  Ka -> qed
  En -> qed

otherLanguageInvolutive :: Language -> Theorem
otherLanguageInvolutive lang = theorem (otherLanguage (otherLanguage lang) === lang) case lang of
  Ka -> qed
  En -> qed

inLanguageSame :: forall a. Language -> a -> Theorem
inLanguageSame lang value = theorem (inLanguage lang (sameInBoth value) === value) case lang of
  Ka -> qed
  En -> qed
