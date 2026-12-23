-- | Pure domain rules for importing Discogs collection items into Morevi draft products:
-- | Goldmine conditions, `field_id = 3` price/quantity note parsing (including the `-0.01` GEL rule),
-- | Discogs artist/label disambiguation suffix cleanup, YouTube video matching, cover/gallery
-- | selection, slug generation, category extraction, and draft publishability checks.
-- | Zero effects or npm imports so Lean proofs verify all core invariants directly.
module Morevi.Discogs
  ( CollectionNoteInput
  , DiscogsArtistInput
  , DiscogsDraftSource
  , DiscogsFormatInput
  , DiscogsLabelInput
  , DraftCategory
  , DraftProduct
  , DraftTrack
  , ParsedNotes
  , ProductStatus(..)
  , PublishError(..)
  , RawImageInput
  , RawTrackInput
  , RawVideoInput
  , RecordCondition(..)
  , SlugCandidates
  , applyMinusOneTetri
  , canPublishDraft
  , candidateSlugs
  , collectImageUrls
  , conditionCode
  , conditionLabel
  , defaultCondition
  , defaultParsedNotes
  , extractCategories
  , firstQuantityToken
  , formatCleanArtists
  , formatReleaseFormats
  , isHttpUrl
  , mapDiscogsItemToDraft
  , matchTrackVideos
  , maxNoteQuantity
  , parseCollectionNotes
  , parseCollectionNotesFrom
  , parseCondition
  , parsePriceAndQuantity
  , parsePriceToken
  , parseProductStatus
  , parseQuantityToken
  , productStatusCode
  , selectCoverImage
  , slugify
  , splitSpaceTokens
  , stepCollectionNote
  , stripDisambiguationChars
  , stripDisambiguationSuffix
  , trimAscii
  ) where

import Prelude

import Data.Array as Array
import Data.Char as Char
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as CodeUnits
import Data.String.Common as String
import Morevi.Language (Bilingual)
import Morevi.Money (Money(..))
import Morevi.Money as Money
import Morevi.Money.Internal (charDigit, parseNat)

-- | Standard 8 Goldmine / Discogs vinyl grades used in collection `field_id = 1` (media)
-- | and `field_id = 2` (sleeve).
data RecordCondition
  = Mint
  | NearMint
  | VeryGoodPlus
  | VeryGood
  | GoodPlus
  | Good
  | Fair
  | Poor

derive instance Eq RecordCondition
derive instance Ord RecordCondition

instance Show RecordCondition where
  show = conditionCode

defaultCondition :: RecordCondition
defaultCondition = Mint

conditionCode :: RecordCondition -> String
conditionCode = case _ of
  Mint -> "Mint (M)"
  NearMint -> "Near Mint (NM or M-)"
  VeryGoodPlus -> "Very Good Plus (VG+)"
  VeryGood -> "Very Good (VG)"
  GoodPlus -> "Good Plus (G+)"
  Good -> "Good (G)"
  Fair -> "Fair (F)"
  Poor -> "Poor (P)"

parseConditionExact :: String -> Maybe RecordCondition
parseConditionExact = case _ of
  "Mint (M)" -> Just Mint
  "Near Mint (NM or M-)" -> Just NearMint
  "Very Good Plus (VG+)" -> Just VeryGoodPlus
  "Very Good (VG)" -> Just VeryGood
  "Good Plus (G+)" -> Just GoodPlus
  "Good (G)" -> Just Good
  "Fair (F)" -> Just Fair
  "Poor (P)" -> Just Poor
  _ -> Nothing

parseCondition :: String -> Maybe RecordCondition
parseCondition raw = case parseConditionExact raw of
  Just c -> Just c
  Nothing -> parseConditionExact (trimAscii raw)

-- | Bilingual storefront labels matching the shop's Georgian condition wording.
conditionLabel :: RecordCondition -> Bilingual String
conditionLabel = case _ of
  Mint -> { ka: "ახალი (M)", en: "Mint (M)" }
  NearMint -> { ka: "ახალივით (NM)", en: "Near Mint (NM or M-)" }
  VeryGoodPlus -> { ka: "კარგი (VG+)", en: "Very Good Plus (VG+)" }
  VeryGood -> { ka: "კარგი (VG)", en: "Very Good (VG)" }
  GoodPlus -> { ka: "კარგი (G+)", en: "Good Plus (G+)" }
  Good -> { ka: "კარგი (G)", en: "Good (G)" }
  Fair -> { ka: "კარგი (F)", en: "Fair (F)" }
  Poor -> { ka: "კარგი (P)", en: "Poor (P)" }

data ProductStatus
  = ProductDraft
  | ProductActive
  | ProductArchived

derive instance Eq ProductStatus
derive instance Ord ProductStatus

instance Show ProductStatus where
  show = case _ of
    ProductDraft -> "ProductDraft"
    ProductActive -> "ProductActive"
    ProductArchived -> "ProductArchived"

productStatusCode :: ProductStatus -> String
productStatusCode = case _ of
  ProductDraft -> "draft"
  ProductActive -> "active"
  ProductArchived -> "archived"

parseProductStatusExact :: String -> Maybe ProductStatus
parseProductStatusExact = case _ of
  "draft" -> Just ProductDraft
  "active" -> Just ProductActive
  "archived" -> Just ProductArchived
  _ -> Nothing

parseProductStatus :: String -> Maybe ProductStatus
parseProductStatus raw = case parseProductStatusExact raw of
  Just st -> Just st
  Nothing -> parseProductStatusExact (trimAscii raw)

data PublishError
  = PublishNotDraft ProductStatus
  | PublishTitleRequired
  | PublishPriceRequired

derive instance Eq PublishError

instance Show PublishError where
  show = case _ of
    PublishNotDraft st -> "PublishNotDraft (" <> show st <> ")"
    PublishTitleRequired -> "PublishTitleRequired"
    PublishPriceRequired -> "PublishPriceRequired"

-- | Enforces that only drafts with a non-empty title and a positive valid price can go live.
-- | Discogs drafts with missing/unparseable price notes start at `Money.free` (0.00 GEL) and
-- | therefore stay blocked until an admin enters a real price.
canPublishDraft :: { status :: ProductStatus, title :: String, price :: Money } -> Either PublishError Unit
canPublishDraft { status, title, price }
  | status /= ProductDraft = Left (PublishNotDraft status)
  | trimAscii title == "" = Left PublishTitleRequired
  | not (Money.isValid price) || Money.toTetri price <= 0 = Left PublishPriceRequired
  | otherwise = Right unit

maxNoteQuantity :: Int
maxNoteQuantity = 10000

-- | Applies the Morevi `.99` pricing rule to a positive integer GEL note:
-- | `"80"` -> `79.99` GEL (`Money 7999`). Returns `Nothing` for `<= 0` or `> maxLari`.
applyMinusOneTetri :: Int -> Maybe Money
applyMinusOneTetri lari
  | lari >= 1 && lari <= Money.maxLari = Just (Money (lari * 100 - 1))
  | otherwise = Nothing

-- | Parses a price token from Discogs `field_id = 3`:
-- | - Positive integer GEL (e.g. `"80"`) applies `-0.01` (`79.99` GEL / `Money 7999`).
-- | - Explicit decimal GEL (e.g. `"79.99"`) parses exact tetri if `> 0`.
-- | - `0`, negative, or non-numeric strings return `Nothing`.
parsePriceToken :: String -> Maybe Money
parsePriceToken token =
  let
    trimmed = trimAscii token
  in
    case parseNat Money.maxLari (CodeUnits.toCharArray trimmed) of
      Just lari -> applyMinusOneTetri lari
      Nothing -> case Money.parseGel trimmed of
        Just m ->
          if Money.isValid m && Money.toTetri m > 0 then Just m
          else Nothing
        Nothing -> Nothing

-- | Parses an optional quantity token such as `"x2"` or `"X3"` (positive integer up to `maxNoteQuantity`).
parseQuantityToken :: String -> Maybe Int
parseQuantityToken token = case Array.uncons (CodeUnits.toCharArray (trimAscii token)) of
  Just { head, tail } | head == 'x' || head == 'X' ->
    case parseNat maxNoteQuantity tail of
      Just q | q >= 1 -> Just q
      _ -> Nothing
  _ -> Nothing

-- | Parses Discogs `field_id = 3` text (`"<lari> [x<qty>]"`).
-- | Always returns `quantity >= 1`, and any `Just price` is guaranteed valid and strictly positive.
parsePriceAndQuantity :: String -> { price :: Maybe Money, quantity :: Int }
parsePriceAndQuantity raw =
  let
    tokens = splitSpaceTokens raw
    price = case Array.uncons tokens of
      Nothing -> Nothing
      Just { head } -> parsePriceToken head
    quantity = firstQuantityToken tokens
  in
    { price, quantity }

firstQuantityToken :: Array String -> Int
firstQuantityToken ts = case Array.uncons ts of
  Nothing -> 1
  Just { head, tail } -> case parseQuantityToken head of
    Just q -> q
    Nothing -> firstQuantityToken tail

type CollectionNoteInput =
  { fieldId :: Int
  , value :: String
  }

type ParsedNotes =
  { condition :: RecordCondition
  , sleeveCondition :: Maybe RecordCondition
  , price :: Money
  , quantity :: Int
  , rawPriceNote :: Maybe String
  }

defaultParsedNotes :: ParsedNotes
defaultParsedNotes =
  { condition: defaultCondition
  , sleeveCondition: Nothing
  , price: Money.free
  , quantity: 1
  , rawPriceNote: Nothing
  }

stepCollectionNote :: ParsedNotes -> CollectionNoteInput -> ParsedNotes
stepCollectionNote acc note =
  if note.fieldId == 1 then
    case parseCondition note.value of
      Just c -> acc { condition = c }
      Nothing -> acc
  else if note.fieldId == 2 then
    case parseCondition note.value of
      Just c -> acc { sleeveCondition = Just c }
      Nothing -> acc
  else if note.fieldId == 3 then
    let
      trimmed = trimAscii note.value
    in
      if trimmed == "" then
        acc
      else
        let
          parsed = parsePriceAndQuantity trimmed
        in
          acc
            { price = case parsed.price of
                Just p -> p
                Nothing -> Money.free
            , quantity = parsed.quantity
            , rawPriceNote = Just trimmed
            }
  else
    acc

parseCollectionNotesFrom :: ParsedNotes -> Array CollectionNoteInput -> ParsedNotes
parseCollectionNotesFrom acc notes = case Array.uncons notes of
  Nothing -> acc
  Just { head, tail } -> parseCollectionNotesFrom (stepCollectionNote acc head) tail

-- | Parses Discogs collection custom notes (`field_id = 1` media condition, `field_id = 2`
-- | optional sleeve condition, `field_id = 3` price/quantity).
parseCollectionNotes :: Array CollectionNoteInput -> ParsedNotes
parseCollectionNotes = parseCollectionNotesFrom defaultParsedNotes

-- | Strips ONLY Discogs' trailing disambiguation suffix `" (N)"` (whitespace + `(` + 1+ ASCII
-- | digits + `)`) from an artist or label name while keeping legitimate numbers intact
-- | (e.g. `"Aphex Twin (2)"` -> `"Aphex Twin"`, `"808 State"` -> `"808 State"`).
stripDisambiguationSuffix :: String -> String
stripDisambiguationSuffix raw =
  CodeUnits.fromCharArray (stripDisambiguationChars (trimAsciiChars (CodeUnits.toCharArray raw)))

stripDisambiguationChars :: Array Char -> Array Char
stripDisambiguationChars chars =
  let
    rev = Array.reverse chars
  in
    case Array.uncons rev of
      Just { head: ')', tail: afterClose } ->
        case consumeDigits 0 afterClose of
          { count, rest } | count >= 1 ->
            case Array.uncons rest of
              Just { head: '(', tail: afterOpen } ->
                case consumeSpaces 0 afterOpen of
                  { spaceCount, prefixRev }
                    | spaceCount >= 1 && not (Array.null prefixRev) ->
                        Array.reverse prefixRev
                  _ -> chars
              _ -> chars
          _ -> chars
      _ -> chars
  where
  consumeDigits :: Int -> Array Char -> { count :: Int, rest :: Array Char }
  consumeDigits count cs = case Array.uncons cs of
    Just { head, tail } | isAsciiDigit head -> consumeDigits (count + 1) tail
    _ -> { count, rest: cs }

  consumeSpaces :: Int -> Array Char -> { spaceCount :: Int, prefixRev :: Array Char }
  consumeSpaces count cs = case Array.uncons cs of
    Just { head, tail } | isAsciiSpace head -> consumeSpaces (count + 1) tail
    _ -> { spaceCount: count, prefixRev: cs }

type DiscogsArtistInput =
  { name :: String
  , anv :: Maybe String
  , join :: Maybe String
  }

type DiscogsLabelInput =
  { name :: String
  , catno :: Maybe String
  }

type DiscogsFormatInput =
  { name :: String
  , qty :: Maybe String
  , text :: Maybe String
  , descriptions :: Array String
  }

type RawTrackInput =
  { position :: String
  , title :: String
  , duration :: String
  , trackType :: Maybe String
  }

type RawImageInput =
  { imageType :: String
  , uri :: String
  }

type RawVideoInput =
  { uri :: String
  , title :: String
  }

type DraftTrack =
  { position :: String
  , title :: String
  , duration :: String
  , trackType :: Maybe String
  , youtubeUrl :: Maybe String
  }

type DraftCategory =
  { name :: String
  , slug :: String
  }

type SlugCandidates =
  { primary :: String
  , fallbackRelease :: String
  , fallbackInstance :: String
  }

type DiscogsDraftSource =
  { releaseId :: Int
  , instanceId :: Int
  , folderId :: Int
  , title :: String
  , year :: Maybe Int
  , country :: Maybe String
  , artists :: Array DiscogsArtistInput
  , labels :: Array DiscogsLabelInput
  , formats :: Array DiscogsFormatInput
  , genres :: Array String
  , styles :: Array String
  , notes :: Array CollectionNoteInput
  , tracklist :: Array RawTrackInput
  , images :: Array RawImageInput
  , coverImage :: Maybe String
  , thumb :: Maybe String
  , videos :: Array RawVideoInput
  }

type DraftProduct =
  { status :: ProductStatus
  , slugCandidates :: SlugCandidates
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , year :: Maybe Int
  , country :: String
  , format :: String
  , condition :: RecordCondition
  , sleeveCondition :: Maybe RecordCondition
  , price :: Money
  , stock :: Int
  , descriptionKa :: String
  , descriptionEn :: String
  , coverImageUrl :: String
  , imageUrls :: Array String
  , tracks :: Array DraftTrack
  , videos :: Array RawVideoInput
  , categories :: Array DraftCategory
  , discogsNotes :: String
  , discogsReleaseId :: Int
  , discogsInstanceId :: Int
  , discogsFolderId :: Int
  }

-- | Formats Discogs artist credits using `anv` when present, stripping trailing `(N)`
-- | disambiguation suffixes and joining with Discogs join separators.
formatCleanArtists :: Array DiscogsArtistInput -> String
formatCleanArtists artists = trimAscii (go "" artists)
  where
  go :: String -> Array DiscogsArtistInput -> String
  go acc remaining = case Array.uncons remaining of
    Nothing -> acc
    Just { head: artist, tail } ->
      let
        display = case artist.anv >>= nonEmptyAscii of
          Just anv -> stripDisambiguationSuffix anv
          Nothing -> stripDisambiguationSuffix artist.name
        nextAcc = acc <> display
      in
        if Array.null tail then
          nextAcc
        else
          let
            sep = case artist.join >>= nonEmptyAscii of
              Just "," -> ", "
              Just j -> " " <> j <> " "
              Nothing -> ", "
          in
            go (nextAcc <> sep) tail

formatReleaseFormats :: Array DiscogsFormatInput -> String
formatReleaseFormats fmts = String.joinWith "; " (Array.mapMaybe renderOne fmts)
  where
  renderOne f =
    let
      baseName = trimAscii f.name
      qtyPrefix = case f.qty >>= nonEmptyAscii of
        Just q | q /= "1" -> q <> "x "
        _ -> ""
      headPart = if baseName == "" then "" else qtyPrefix <> baseName
      extra = Array.filter (_ /= "") (map trimAscii f.descriptions <> Array.catMaybes [ f.text >>= nonEmptyAscii ])
      parts = Array.filter (_ /= "") ([ headPart ] <> extra)
    in
      if Array.null parts then Nothing else Just (String.joinWith ", " parts)

-- | Returns true iff the trimmed URL starts with `https://` or `http://` (case-insensitive)
-- | and has at least one host character after the scheme, blocking `javascript:` / `data:` URLs.
isHttpUrl :: String -> Boolean
isHttpUrl raw =
  let
    chars = map toLowerAsciiChar (trimAsciiChars (CodeUnits.toCharArray raw))
  in
    hasPrefixWithRest [ 'h', 't', 't', 'p', 's', ':', '/', '/' ] chars
      || hasPrefixWithRest [ 'h', 't', 't', 'p', ':', '/', '/' ] chars
  where
  hasPrefixWithRest prefix target = case Array.uncons prefix of
    Nothing -> not (Array.null target)
    Just { head: ph, tail: pt } -> case Array.uncons target of
      Nothing -> false
      Just { head: th, tail: tt } -> ph == th && hasPrefixWithRest pt tt

safeHttpUrl :: String -> Maybe String
safeHttpUrl raw =
  let
    t = trimAscii raw
  in
    if isHttpUrl t then Just t else Nothing

-- | Matches each track (ignoring section headings and empty titles) against release YouTube
-- | videos by case-insensitive title match (exact match for 1-2 char track titles to avoid
-- | false positives like matching `"I"` against every title; substring match for >= 3 chars).
-- | Drops any video with a non-HTTP(S) URI.
matchTrackVideos :: Array RawTrackInput -> Array RawVideoInput -> Array DraftTrack
matchTrackVideos tracks videos =
  let
    cleanVideos = Array.mapMaybe cleanVideo videos
  in
    map (matchOne cleanVideos) tracks
  where
  cleanVideo v = case safeHttpUrl v.uri of
    Nothing -> Nothing
    Just uri -> Just { uri, title: trimAscii v.title }

  matchOne cleanVideos tr =
    let
      cleanTitle = trimAscii tr.title
      isHeading = tr.trackType == Just "heading"
      youtubeUrl =
        if isHeading || cleanTitle == "" then
          Nothing
        else
          findMatchingVideo cleanTitle cleanVideos
    in
      { position: trimAscii tr.position
      , title: cleanTitle
      , duration: trimAscii tr.duration
      , trackType: tr.trackType
      , youtubeUrl
      }

  findMatchingVideo needle vids = case Array.uncons vids of
    Nothing -> Nothing
    Just { head, tail } ->
      if trackMatchesVideo needle head.title then
        Just head.uri
      else
        findMatchingVideo needle tail

  trackMatchesVideo needle haystack =
    let
      nChars = map toLowerAsciiChar (CodeUnits.toCharArray needle)
      hChars = map toLowerAsciiChar (CodeUnits.toCharArray haystack)
    in
      if Array.length nChars < 3 then
        nChars == hChars
      else
        containsAsciiInsensitive needle haystack

-- | Collects release gallery HTTP(S) image URLs (primary images first, deduplicated), falling
-- | back to collection `coverImage` or `thumb` when `release.images` is absent.
collectImageUrls
  :: { images :: Array RawImageInput
     , coverImage :: Maybe String
     , thumb :: Maybe String
     }
  -> Array String
collectImageUrls { images, coverImage, thumb } =
  let
    primaries = Array.mapMaybe (\img -> if trimAscii img.imageType == "primary" then safeHttpUrl img.uri else Nothing) images
    others = Array.mapMaybe (\img -> if trimAscii img.imageType /= "primary" then safeHttpUrl img.uri else Nothing) images
    fromRelease = dedupStrings (primaries <> others)
  in
    if not (Array.null fromRelease) then
      fromRelease
    else
      dedupStrings (Array.catMaybes [ coverImage >>= safeHttpUrl, thumb >>= safeHttpUrl ])

selectCoverImage
  :: { images :: Array RawImageInput
     , coverImage :: Maybe String
     , thumb :: Maybe String
     }
  -> String
selectCoverImage input = fromMaybe "" (Array.head (collectImageUrls input))

-- | Extracts deduplicated storefront categories from Discogs `genres` and `styles`.
extractCategories :: Array String -> Array String -> Array DraftCategory
extractCategories genres styles = go [] (genres <> styles)
  where
  go acc remaining = case Array.uncons remaining of
    Nothing -> acc
    Just { head, tail } ->
      let
        cleanName = trimAscii head
        slug = slugify cleanName
      in
        if cleanName == "" || slug == "" || hasSlug slug acc then
          go acc tail
        else
          go (Array.snoc acc { name: cleanName, slug }) tail

  hasSlug s cats = case Array.uncons cats of
    Nothing -> false
    Just { head, tail } -> head.slug == s || hasSlug s tail

-- | Generates three deterministic, guaranteed non-empty candidate slugs for a Discogs draft.
candidateSlugs :: { artist :: String, title :: String, releaseId :: Int, instanceId :: Int } -> SlugCandidates
candidateSlugs { artist, title, releaseId, instanceId } =
  let
    cleanArtist = trimAscii artist
    cleanTitle = trimAscii title
    combined =
      if cleanArtist == "" then cleanTitle
      else if cleanTitle == "" then cleanArtist
      else cleanArtist <> " " <> cleanTitle
    base = slugify combined
    relSuffix = show releaseId
    instSuffix = show instanceId
  in
    if base == "" then
      { primary: "record-" <> relSuffix
      , fallbackRelease: "record-" <> relSuffix <> "-" <> instSuffix
      , fallbackInstance: "record-" <> relSuffix <> "-" <> instSuffix
      }
    else
      { primary: base
      , fallbackRelease: base <> "-" <> relSuffix
      , fallbackInstance: base <> "-" <> relSuffix <> "-" <> instSuffix
      }

-- | Pure mapper from a Discogs collection/release payload into a Morevi draft product.
-- | Always produces `status = ProductDraft`, valid `Money`, and `stock >= 1`.
mapDiscogsItemToDraft :: DiscogsDraftSource -> DraftProduct
mapDiscogsItemToDraft src =
  let
    parsedNotes = parseCollectionNotes src.notes
    artist = formatCleanArtists src.artists
    title = trimAscii src.title
    firstLabel = Array.head src.labels
    label = fromMaybe "" (map (stripDisambiguationSuffix <<< _.name) firstLabel)
    catno = fromMaybe "" (firstLabel >>= _.catno >>= nonEmptyAscii)
    country = fromMaybe "" (src.country >>= nonEmptyAscii)
    format = formatReleaseFormats src.formats
    imageInput = { images: src.images, coverImage: src.coverImage, thumb: src.thumb }
    imageUrls = collectImageUrls imageInput
    coverImageUrl = fromMaybe "" (Array.head imageUrls)
    cleanVideos = Array.mapMaybe (\v -> map (\uri -> { uri, title: trimAscii v.title }) (safeHttpUrl v.uri)) src.videos
    tracks = matchTrackVideos src.tracklist cleanVideos
    categories = extractCategories src.genres src.styles
    slugCandidates = candidateSlugs
      { artist
      , title
      , releaseId: src.releaseId
      , instanceId: src.instanceId
      }
  in
    { status: ProductDraft
    , slugCandidates
    , artist
    , title
    , label
    , catno
    , year: src.year
    , country
    , format
    , condition: parsedNotes.condition
    , sleeveCondition: parsedNotes.sleeveCondition
    , price: parsedNotes.price
    , stock: parsedNotes.quantity
    , descriptionKa: ""
    , descriptionEn: ""
    , coverImageUrl
    , imageUrls
    , tracks
    , videos: cleanVideos
    , categories
    , discogsNotes: fromMaybe "" parsedNotes.rawPriceNote
    , discogsReleaseId: src.releaseId
    , discogsInstanceId: src.instanceId
    , discogsFolderId: src.folderId
    }

-- | URL-safe lowercase slug supporting ASCII alphanumerics, common Latin diacritics, and
-- | Georgian script, collapsing separators to single `-`.
slugify :: String -> String
slugify raw =
  CodeUnits.fromCharArray
    (dropTrailingDash (collapseSlugChars true [] (map slugChar (CodeUnits.toCharArray raw))))

collapseSlugChars :: Boolean -> Array Char -> Array (Maybe Char) -> Array Char
collapseSlugChars prevDash acc chars = case Array.uncons chars of
  Nothing -> acc
  Just { head: Just c, tail } -> collapseSlugChars false (Array.snoc acc c) tail
  Just { head: Nothing, tail } ->
    if prevDash then collapseSlugChars true acc tail
    else collapseSlugChars true (Array.snoc acc '-') tail

dropTrailingDash :: Array Char -> Array Char
dropTrailingDash cs = Array.reverse (dropLeadingDash (Array.reverse cs))
  where
  dropLeadingDash xs = case Array.uncons xs of
    Just { head: '-', tail } -> dropLeadingDash tail
    _ -> xs

slugChar :: Char -> Maybe Char
slugChar c =
  let
    code = Char.toCharCode c
  in
    if (code >= 97 && code <= 122) || (code >= 48 && code <= 57) then
      Just c
    else if code >= 65 && code <= 90 then
      Char.fromCharCode (code + 32)
    else if (code >= 4256 && code <= 4351) || (code >= 7312 && code <= 7359) then
      Just c
    else
      foldLatinDiacriticCode code

-- | Maps common Latin-1 accented character code points to ASCII base letters.
foldLatinDiacriticCode :: Int -> Maybe Char
foldLatinDiacriticCode code
  | (code >= 192 && code <= 197) || (code >= 224 && code <= 229) = Just 'a'
  | code == 199 || code == 231 = Just 'c'
  | (code >= 200 && code <= 203) || (code >= 232 && code <= 235) = Just 'e'
  | (code >= 204 && code <= 207) || (code >= 236 && code <= 239) = Just 'i'
  | code == 209 || code == 241 = Just 'n'
  | (code >= 210 && code <= 214) || code == 216 || (code >= 242 && code <= 246) || code == 248 = Just 'o'
  | (code >= 217 && code <= 220) || (code >= 249 && code <= 252) = Just 'u'
  | code == 221 || code == 253 || code == 255 = Just 'y'
  | otherwise = Nothing

-- | Pure ASCII whitespace and character helpers (Lean-friendly, linear, zero foreign JS).

isAsciiSpace :: Char -> Boolean
isAsciiSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

isAsciiDigit :: Char -> Boolean
isAsciiDigit c = case charDigit c of
  Just _ -> true
  Nothing -> false

dropLeadingSpaces :: Array Char -> Array Char
dropLeadingSpaces cs = case Array.uncons cs of
  Just { head, tail } | isAsciiSpace head -> dropLeadingSpaces tail
  _ -> cs

trimAsciiChars :: Array Char -> Array Char
trimAsciiChars cs = Array.reverse (dropLeadingSpaces (Array.reverse (dropLeadingSpaces cs)))

trimAscii :: String -> String
trimAscii s = CodeUnits.fromCharArray (trimAsciiChars (CodeUnits.toCharArray s))

nonEmptyAscii :: String -> Maybe String
nonEmptyAscii s =
  let
    t = trimAscii s
  in
    if t == "" then Nothing else Just t

splitSpaceTokens :: String -> Array String
splitSpaceTokens raw = go [] [] (CodeUnits.toCharArray raw)
  where
  go acc current chars = case Array.uncons chars of
    Nothing ->
      if Array.null current then acc
      else Array.snoc acc (CodeUnits.fromCharArray current)
    Just { head, tail } ->
      if isAsciiSpace head then
        if Array.null current then go acc [] tail
        else go (Array.snoc acc (CodeUnits.fromCharArray current)) [] tail
      else
        go acc (Array.snoc current head) tail

toLowerAsciiChar :: Char -> Char
toLowerAsciiChar c =
  let
    code = Char.toCharCode c
  in
    if code >= 65 && code <= 90 then
      fromMaybe c (Char.fromCharCode (code + 32))
    else
      c

containsAsciiInsensitive :: String -> String -> Boolean
containsAsciiInsensitive needle haystack =
  let
    nChars = map toLowerAsciiChar (CodeUnits.toCharArray needle)
    hChars = map toLowerAsciiChar (CodeUnits.toCharArray haystack)
  in
    if Array.null nChars then true
    else hasSubarray nChars hChars
  where
  hasSubarray n h =
    if isPrefixOf n h then true
    else case Array.uncons h of
      Nothing -> false
      Just { tail } -> hasSubarray n tail

  isPrefixOf n h = case Array.uncons n of
    Nothing -> true
    Just { head: nh, tail: nt } -> case Array.uncons h of
      Nothing -> false
      Just { head: hh, tail: ht } -> nh == hh && isPrefixOf nt ht

dedupStrings :: Array String -> Array String
dedupStrings = go []
  where
  go acc remaining = case Array.uncons remaining of
    Nothing -> acc
    Just { head, tail } ->
      if containsString head acc then go acc tail
      else go (Array.snoc acc head) tail

  containsString s xs = case Array.uncons xs of
    Nothing -> false
    Just { head, tail } -> head == s || containsString s tail
