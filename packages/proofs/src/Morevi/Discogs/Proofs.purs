-- | Lean theorems for pure Discogs note parsing, pricing, condition/status round-trips,
-- | draft publishability guards, and disambiguation suffix cleanup.
module Morevi.Discogs.Proofs where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Morevi.Discogs
  ( CollectionNoteInput
  , DiscogsDraftSource
  , ParsedNotes
  , ProductStatus(..)
  , PublishError(..)
  , RecordCondition(..)
  , applyMinusOneTetri
  , canPublishDraft
  , candidateSlugs
  , collectImageUrls
  , conditionCode
  , defaultParsedNotes
  , extractCategories
  , firstQuantityToken
  , formatCleanArtists
  , isHttpUrl
  , mapDiscogsItemToDraft
  , matchTrackVideos
  , parseCollectionNotes
  , parseCollectionNotesFrom
  , parseCondition
  , parsePriceAndQuantity
  , parsePriceToken
  , parseProductStatus
  , parseQuantityToken
  , productStatusCode
  , splitSpaceTokens
  , stepCollectionNote
  , stripDisambiguationSuffix
  , trimAscii
  )
import Morevi.Money (Money(..), free, isValid, maxLari, toTetri)
import Morevi.Money as Money
import Morevi.Money.Internal (parseNat)
import Proof (Theorem, by, holds, qed, theorem, (===), (==>))

conditionCodeRoundTrip :: RecordCondition -> Theorem
conditionCodeRoundTrip cond =
  theorem (parseCondition (conditionCode cond) === Just cond) case cond of
    Mint -> qed
    NearMint -> qed
    VeryGoodPlus -> qed
    VeryGood -> qed
    GoodPlus -> qed
    Good -> qed
    Fair -> qed
    Poor -> qed

productStatusRoundTrip :: ProductStatus -> Theorem
productStatusRoundTrip st =
  theorem (parseProductStatus (productStatusCode st) === Just st) case st of
    ProductDraft -> qed
    ProductActive -> qed
    ProductArchived -> qed

minusOneTetriValidAndPositive :: Int -> Money -> Theorem
minusOneTetriValidAndPositive lari m =
  theorem
    ( applyMinusOneTetri lari === Just m
        ==> holds (isValid m && toTetri m > 0 && toTetri m == lari * 100 - 1)
    )
    case lari >= 1 && lari <= maxLari of
      false -> qed
      true -> case m of
        Money _ -> qed

minusOneTetriRejectsNonPositive :: Int -> Theorem
minusOneTetriRejectsNonPositive lari =
  theorem
    (holds (lari <= 0) ==> (applyMinusOneTetri lari === Nothing))
    qed

minusOneTetriInRangeExact :: Int -> Theorem
minusOneTetriInRangeExact lari =
  theorem
    ( holds (lari >= 1 && lari <= maxLari)
        ==> (applyMinusOneTetri lari === Just (Money (lari * 100 - 1)))
    )
    qed

zeroPriceCannotPublish :: String -> Theorem
zeroPriceCannotPublish title =
  theorem
    (holds (canPublishDraft { status: ProductDraft, title, price: free } /= Right unit))
    qed

nonDraftCannotPublish :: ProductStatus -> String -> Money -> Theorem
nonDraftCannotPublish status title price =
  theorem
    ( holds (status /= ProductDraft)
        ==> (canPublishDraft { status, title, price } === Left (PublishNotDraft status))
    )
    case status of
      ProductDraft -> qed
      ProductActive -> qed
      ProductArchived -> qed

parseQuantityTokenPositive :: String -> Int -> Theorem
parseQuantityTokenPositive token q =
  theorem
    (parseQuantityToken token === Just q ==> holds (q >= 1))
    qed

parsePriceTokenValidAndPositive :: String -> Money -> Theorem
parsePriceTokenValidAndPositive token m =
  theorem
    (parsePriceToken token === Just m ==> holds (isValid m && toTetri m > 0))
    case parseNat maxLari (CodeUnits.toCharArray (trimAscii token)) of
      Just lari -> by [ minusOneTetriValidAndPositive lari m ]
      Nothing -> case Money.parseGel (trimAscii token) of
        Nothing -> qed
        Just parsed -> case isValid parsed && toTetri parsed > 0 of
          true -> qed
          false -> qed

firstQuantityPositive :: Array String -> Theorem
firstQuantityPositive ts =
  theorem
    (holds (firstQuantityToken ts >= 1))
    case Array.uncons ts of
      Nothing -> qed
      Just { head, tail } -> case parseQuantityToken head of
        Just q -> by [ parseQuantityTokenPositive head q ]
        Nothing -> by [ firstQuantityPositive tail ]

parsePriceAndQuantityPriceValid :: String -> Money -> Theorem
parsePriceAndQuantityPriceValid raw m =
  theorem
    ((parsePriceAndQuantity raw).price === Just m ==> holds (isValid m && toTetri m > 0))
    case Array.uncons (splitSpaceTokens raw) of
      Nothing -> qed
      Just { head } -> by [ parsePriceTokenValidAndPositive head m ]

parsePriceAndQuantityQtyPositive :: String -> Theorem
parsePriceAndQuantityQtyPositive raw =
  theorem
    (holds ((parsePriceAndQuantity raw).quantity >= 1))
    (by [ firstQuantityPositive (splitSpaceTokens raw) ])

stepCollectionNotePreservesInvariants :: ParsedNotes -> CollectionNoteInput -> Theorem
stepCollectionNotePreservesInvariants acc note =
  theorem
    ( holds (isValid acc.price && acc.quantity >= 1)
        ==> holds
          ( let
              res = stepCollectionNote acc note
            in
              isValid res.price && res.quantity >= 1
          )
    )
    case note.fieldId == 1 of
      true -> qed
      false -> case note.fieldId == 2 of
        true -> qed
        false -> case note.fieldId == 3 of
          false -> qed
          true -> case trimAscii note.value == "" of
            true -> qed
            false -> case (parsePriceAndQuantity (trimAscii note.value)).price of
              Nothing -> by [ parsePriceAndQuantityQtyPositive (trimAscii note.value) ]
              Just p -> by
                [ parsePriceAndQuantityPriceValid (trimAscii note.value) p
                , parsePriceAndQuantityQtyPositive (trimAscii note.value)
                ]

parseCollectionNotesFromPreservesInvariants :: Array CollectionNoteInput -> ParsedNotes -> Theorem
parseCollectionNotesFromPreservesInvariants notes acc =
  theorem
    ( holds (isValid acc.price && acc.quantity >= 1)
        ==> holds
          ( let
              res = parseCollectionNotesFrom acc notes
            in
              isValid res.price && res.quantity >= 1
          )
    )
    case Array.uncons notes of
      Nothing -> qed
      Just { head, tail } ->
        by
          [ parseCollectionNotesFromPreservesInvariants tail (stepCollectionNote acc head)
          , stepCollectionNotePreservesInvariants acc head
          ]

parseCollectionNotesPreservesInvariants :: Array CollectionNoteInput -> Theorem
parseCollectionNotesPreservesInvariants notes =
  theorem
    ( let
        parsed = parseCollectionNotes notes
      in
        holds (isValid parsed.price && parsed.quantity >= 1)
    )
    (by [ parseCollectionNotesFromPreservesInvariants notes defaultParsedNotes ])

draftAlwaysStartsDraftAndValid :: DiscogsDraftSource -> Theorem
draftAlwaysStartsDraftAndValid src =
  theorem
    ( let
        draft = mapDiscogsItemToDraft src
      in
        holds (draft.status == ProductDraft && isValid draft.price && draft.stock >= 1)
    )
    (by [ parseCollectionNotesPreservesInvariants src.notes ])

-- | Focused concrete examples checked by Lean.
noteExamples :: Boolean
noteExamples =
  parsePriceAndQuantity "80" == { price: Just (Money 7999), quantity: 1 }
    && parsePriceAndQuantity "80 x2" == { price: Just (Money 7999), quantity: 2 }
    && parsePriceAndQuantity "120 note X3" == { price: Just (Money 11999), quantity: 3 }
    && parsePriceAndQuantity "79.99 x4" == { price: Just (Money 7999), quantity: 4 }
    && parsePriceAndQuantity "0" == { price: Nothing, quantity: 1 }
    && parsePriceAndQuantity "sealed" == { price: Nothing, quantity: 1 }
    && parsePriceAndQuantity "x2" == { price: Nothing, quantity: 2 }
    && parsePriceAndQuantity "" == { price: Nothing, quantity: 1 }

noteExamplesHold :: Theorem
noteExamplesHold = theorem (holds noteExamples) qed

disambiguationExamples :: Boolean
disambiguationExamples =
  stripDisambiguationSuffix "Aphex Twin (2)" == "Aphex Twin"
    && stripDisambiguationSuffix "Warp Records (12)" == "Warp Records"
    && stripDisambiguationSuffix "808 State" == "808 State"
    && stripDisambiguationSuffix "Artist (Live)" == "Artist (Live)"
    && stripDisambiguationSuffix "(2)" == "(2)"
    &&
      formatCleanArtists
        [ { name: "Move D (2)", anv: Nothing, join: Just "&" }
        , { name: "Benjamin Brunn", anv: Nothing, join: Nothing }
        ] == "Move D & Benjamin Brunn"

disambiguationExamplesHold :: Theorem
disambiguationExamplesHold = theorem (holds disambiguationExamples) qed

trackAndImageExamples :: Boolean
trackAndImageExamples =
  matchTrackVideos
    [ { position: "", title: "Side A", duration: "", trackType: Just "heading" }
    , { position: "A1", title: "Hunter", duration: "4:15", trackType: Just "track" }
    , { position: "A2", title: "I", duration: "1:00", trackType: Just "track" }
    , { position: "A3", title: "Unmatched", duration: "3:00", trackType: Just "track" }
    ]
    [ { uri: "javascript:alert(1)", title: "Björk - Hunter" }
    , { uri: "https://www.youtube.com/watch?v=hunter123", title: "Björk - HUNTER (Official)" }
    ]
    ==
      [ { position: "", title: "Side A", duration: "", trackType: Just "heading", youtubeUrl: Nothing }
      , { position: "A1", title: "Hunter", duration: "4:15", trackType: Just "track", youtubeUrl: Just "https://www.youtube.com/watch?v=hunter123" }
      , { position: "A2", title: "I", duration: "1:00", trackType: Just "track", youtubeUrl: Nothing }
      , { position: "A3", title: "Unmatched", duration: "3:00", trackType: Just "track", youtubeUrl: Nothing }
      ]
    &&
      collectImageUrls
        { images:
            [ { imageType: "secondary", uri: "https://img.example/2.jpg" }
            , { imageType: "primary", uri: "javascript:alert(1)" }
            , { imageType: "primary", uri: "https://img.example/1.jpg" }
            , { imageType: "secondary", uri: "https://img.example/1.jpg" }
            ]
        , coverImage: Just "https://img.example/fallback.jpg"
        , thumb: Nothing
        } == [ "https://img.example/1.jpg", "https://img.example/2.jpg" ]
    && isHttpUrl "https://morevi.ge/cover.jpg"
    && isHttpUrl "HTTP://example.com/a"
    && not (isHttpUrl "javascript:alert(1)")
    && not (isHttpUrl "data:image/svg+xml,<svg/>")
    && not (isHttpUrl "https://")
    && not (isHttpUrl "")

trackAndImageExamplesHold :: Theorem
trackAndImageExamplesHold = theorem (holds trackAndImageExamples) qed

categoryAndSlugExamples :: Boolean
categoryAndSlugExamples =
  extractCategories [ "Electronic", "Jazz" ] [ "electronic", "IDM", "House" ]
    ==
      [ { name: "Electronic", slug: "electronic" }
      , { name: "Jazz", slug: "jazz" }
      , { name: "IDM", slug: "idm" }
      , { name: "House", slug: "house" }
      ]
    && candidateSlugs { artist: "Björk", title: "Homogenic", releaseId: 101, instanceId: 9001 }
      == { primary: "bjork-homogenic", fallbackRelease: "bjork-homogenic-101", fallbackInstance: "bjork-homogenic-101-9001" }
    && candidateSlugs { artist: "", title: "???", releaseId: 101, instanceId: 9001 }
      == { primary: "record-101", fallbackRelease: "record-101-9001", fallbackInstance: "record-101-9001" }

categoryAndSlugExamplesHold :: Theorem
categoryAndSlugExamplesHold = theorem (holds categoryAndSlugExamples) qed
