-- | Pure domain rules for Phase 5 WordPress / WooCommerce migration:
-- | parsing `morevi.ge`'s WooCommerce `short_description` metadata & playlist HTML,
-- | splitting `"Artist - Title"`, mapping WooCommerce products/customers/legacy orders,
-- | and normalizing & validating `301` redirect paths.
-- | Zero effects or npm imports so Lean verifies all core invariants directly.
module Morevi.WordPress
  ( MappedWpCustomer
  , MappedWpLegacyOrder
  , MappedWpProduct
  , ParsedWpDescription
  , RedirectEntry
  , WpCategoryInput
  , WpCustomerSource
  , WpOrderItemInput
  , WpOrderSource
  , WpProductSource
  , WpSlugCandidates
  , buildProductRedirects
  , isSafeRedirectTarget
  , mapWpCustomer
  , mapWpOrder
  , mapWpProduct
  , normalizeEmail
  , normalizeRedirectPath
  , parseWpShortDescription
  , resolveWpPrice
  , resolveWpStock
  , splitArtistAndTitle
  , staticWpRedirects
  , stripHtmlTags
  ) where

import Prelude

import Data.Array as Array
import Data.Char as Char
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as CodeUnits
import Morevi.Discogs
  ( DraftCategory
  , DraftTrack
  , ProductStatus(..)
  , RecordCondition(..)
  , isHttpUrl
  , slugify
  , trimAscii
  )
import Morevi.Money (Money)
import Morevi.Money as Money
import Morevi.Money.Internal (parseNat)

type WpCategoryInput =
  { name :: String
  , slug :: String
  }

type WpProductSource =
  { legacyWpId :: Int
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
  , imageUrls :: Array String
  , categories :: Array WpCategoryInput
  }

type WpSlugCandidates =
  { primary :: String
  , fallbackWp :: String
  }

type ParsedWpDescription =
  { label :: String
  , catno :: String
  , year :: Maybe Int
  , condition :: RecordCondition
  , tracks :: Array DraftTrack
  , plainDescription :: String
  }

type MappedWpProduct =
  { legacyWpId :: Int
  , status :: ProductStatus
  , slugCandidates :: WpSlugCandidates
  , oldWpSlug :: String
  , permalinkPath :: Maybe String
  , artist :: String
  , title :: String
  , label :: String
  , catno :: String
  , year :: Maybe Int
  , condition :: RecordCondition
  , price :: Money
  , stock :: Int
  , descriptionKa :: String
  , descriptionEn :: String
  , coverImageUrl :: String
  , imageUrls :: Array String
  , tracks :: Array DraftTrack
  , categories :: Array DraftCategory
  }

type WpCustomerSource =
  { legacyWpId :: Int
  , email :: String
  , firstName :: String
  , lastName :: String
  , phone :: String
  }

type MappedWpCustomer =
  { legacyWpId :: Int
  , email :: String
  , name :: String
  , phone :: String
  }

type WpOrderItemInput =
  { name :: String
  , quantity :: Int
  , total :: String
  , productId :: Maybe Int
  , sku :: String
  }

type WpOrderSource =
  { legacyWpId :: Int
  , number :: String
  , status :: String
  , currency :: String
  , total :: String
  , customerEmail :: String
  , customerName :: String
  , customerPhone :: String
  , items :: Array WpOrderItemInput
  }

type MappedWpLegacyOrder =
  { legacyWpId :: Int
  , orderNumber :: String
  , customerEmail :: String
  , customerName :: String
  , customerPhone :: String
  , status :: String
  , total :: Money
  , totalTetri :: Int
  , currency :: String
  , items :: Array WpOrderItemInput
  }

type RedirectEntry =
  { oldPath :: String
  , newPath :: String
  , statusCode :: Int
  }

-- | Static old-WordPress-to-Morevi URL redirects.
staticWpRedirects :: Array RedirectEntry
staticWpRedirects =
  [ { oldPath: "/shop", newPath: "/", statusCode: 301 }
  , { oldPath: "/en/shop", newPath: "/en", statusCode: 301 }
  , { oldPath: "/my-account", newPath: "/profile", statusCode: 301 }
  , { oldPath: "/en/my-account", newPath: "/en/profile", statusCode: 301 }
  ]

-- | Normalizes a path or full URL into a canonical path for `url_redirects` lookup:
-- | strips scheme/host (if full URL), strips `?query` and `#fragment`, ensures a leading
-- | `'/'`, and strips trailing `'/'` (except for root `"/"`).
normalizeRedirectPath :: String -> String
normalizeRedirectPath raw =
  let
    trimmed = trimAscii raw
    chars = CodeUnits.toCharArray trimmed
    withoutHost = stripSchemeAndHost chars
    withoutQuery = takeBeforeQueryOrHash withoutHost
    withLeading = ensureLeadingSlash withoutQuery
    withoutTrailing = dropTrailingSlashes withLeading
  in
    CodeUnits.fromCharArray withoutTrailing

-- | Validates that a redirect target is a safe relative site path:
-- | starts with a single `'/'` (never `"//"` or `"/\\"` open-redirect tricks) and contains
-- | no CR/LF header-injection characters.
isSafeRedirectTarget :: String -> Boolean
isSafeRedirectTarget raw =
  let
    chars = CodeUnits.toCharArray raw
  in
    case Array.uncons chars of
      Nothing -> false
      Just { head, tail } ->
        head == '/'
          && not (startsWithSlashOrBackslash tail)
          && noControlChars chars
  where
  startsWithSlashOrBackslash cs = case Array.uncons cs of
    Just { head: '/' } -> true
    Just { head: '\\' } -> true
    _ -> false

  noControlChars cs = case Array.uncons cs of
    Nothing -> true
    Just { head, tail } ->
      head /= '\r' && head /= '\n' && noControlChars tail

-- | Lowercases ASCII characters and trims surrounding whitespace for email normalization.
normalizeEmail :: String -> String
normalizeEmail raw =
  CodeUnits.fromCharArray (map toLowerAsciiChar (CodeUnits.toCharArray (trimAscii raw)))

-- | Splits `"Artist - Title"`, `"Artist — Title"`, or `"Artist – Title"` on the first
-- | spaced dash separator. Falls back to `{ artist: "", title: trimmed }`.
splitArtistAndTitle :: String -> { artist :: String, title :: String }
splitArtistAndTitle raw =
  let
    trimmed = trimAscii raw
    chars = CodeUnits.toCharArray trimmed
  in
    case splitOnFirst [ ' ', '—', ' ' ] chars of
      Just { before, after } -> finishSplit before after trimmed
      Nothing -> case splitOnFirst [ ' ', '–', ' ' ] chars of
        Just { before, after } -> finishSplit before after trimmed
        Nothing -> case splitOnFirst [ ' ', '-', ' ' ] chars of
          Just { before, after } -> finishSplit before after trimmed
          Nothing -> { artist: "", title: trimmed }
  where
  finishSplit before after fallback =
    let
      a = trimAscii (CodeUnits.fromCharArray before)
      t = trimAscii (CodeUnits.fromCharArray after)
    in
      if a == "" || t == "" then
        { artist: "", title: fallback }
      else
        { artist: a, title: t }

-- | Strips HTML tags into plain text (replacing tags with spaces and collapsing whitespace).
stripHtmlTags :: String -> String
stripHtmlTags raw =
  trimAscii (CodeUnits.fromCharArray (go false false [] (CodeUnits.toCharArray raw)))
  where
  go inTag prevSpace acc cs = case Array.uncons cs of
    Nothing -> acc
    Just { head, tail }
      | inTag ->
          if head == '>' then go false prevSpace acc tail
          else go true prevSpace acc tail
      | head == '<' ->
          if prevSpace then go true true acc tail
          else go true true (Array.snoc acc ' ') tail
      | isSpace head ->
          if prevSpace then go false true acc tail
          else go false true (Array.snoc acc ' ') tail
      | otherwise ->
          go false false (Array.snoc acc head) tail

-- | Parses `morevi.ge`'s WooCommerce `short_description` HTML:
-- | - `ლეიბლი - <label> / <catno>` (or `Label - ...`)
-- | - `წელი - <year>` (or `Year - ...`)
-- | - `<table class="playlist">...` track rows with `href` YouTube links (validated via `isHttpUrl`)
-- | - `მდგომარეობა ... ახალი (M)` / `ახალივით (NM)` / `კარგი (VG+)` condition badge
parseWpShortDescription :: String -> ParsedWpDescription
parseWpShortDescription raw =
  let
    tracks = parsePlaylistTracks raw
    withoutTable = removePlaylistTable raw
    lines = splitLines withoutTable
    parsed = parseMetaLines lines
  in
    { label: parsed.label
    , catno: parsed.catno
    , year: parsed.year
    , condition: parsed.condition
    , tracks
    , plainDescription: parsed.extra
    }

parseMetaLines
  :: Array String
  -> { label :: String, catno :: String, year :: Maybe Int, condition :: RecordCondition, extra :: String }
parseMetaLines = go { label: "", catno: "", year: Nothing, condition: Mint, extra: "" }
  where
  go acc remaining = case Array.uncons remaining of
    Nothing -> acc
    Just { head, tail } ->
      let
        line = stripHtmlTags head
      in
        if line == "" then
          go acc tail
        else case stripLabelPrefix line of
          Just rest ->
            let
              lc = splitLabelAndCatno rest
            in
              go (acc { label = lc.label, catno = lc.catno }) tail
          Nothing -> case stripYearPrefix line of
            Just rest ->
              let
                y = parseValidYear rest
              in
                go
                  ( acc
                      { year = case y of
                          Just n -> Just n
                          Nothing -> acc.year
                      }
                  )
                  tail
            Nothing -> case parseConditionFromLine line of
              Just cond ->
                go (acc { condition = cond }) tail
              Nothing ->
                let
                  nextExtra = if acc.extra == "" then line else acc.extra <> "\n" <> line
                in
                  go (acc { extra = nextExtra }) tail

stripLabelPrefix :: String -> Maybe String
stripLabelPrefix line =
  let
    chars = CodeUnits.toCharArray line
  in
    case stripPrefixChars (CodeUnits.toCharArray "ლეიბლი - ") chars of
      Just rest -> Just (trimAscii (CodeUnits.fromCharArray rest))
      Nothing -> case stripPrefixChars (CodeUnits.toCharArray "ლეიბლი:") chars of
        Just rest -> Just (trimAscii (CodeUnits.fromCharArray rest))
        Nothing -> case stripPrefixChars (CodeUnits.toCharArray "Label - ") chars of
          Just rest -> Just (trimAscii (CodeUnits.fromCharArray rest))
          Nothing -> Nothing

stripYearPrefix :: String -> Maybe String
stripYearPrefix line =
  let
    chars = CodeUnits.toCharArray line
  in
    case stripPrefixChars (CodeUnits.toCharArray "წელი - ") chars of
      Just rest -> Just (trimAscii (CodeUnits.fromCharArray rest))
      Nothing -> case stripPrefixChars (CodeUnits.toCharArray "წელი:") chars of
        Just rest -> Just (trimAscii (CodeUnits.fromCharArray rest))
        Nothing -> case stripPrefixChars (CodeUnits.toCharArray "Year - ") chars of
          Just rest -> Just (trimAscii (CodeUnits.fromCharArray rest))
          Nothing -> Nothing

splitLabelAndCatno :: String -> { label :: String, catno :: String }
splitLabelAndCatno raw =
  case splitOnFirst [ ' ', '/', ' ' ] (CodeUnits.toCharArray raw) of
    Just { before, after } ->
      { label: trimAscii (CodeUnits.fromCharArray before)
      , catno: trimAscii (CodeUnits.fromCharArray after)
      }
    Nothing -> { label: trimAscii raw, catno: "" }

parseValidYear :: String -> Maybe Int
parseValidYear raw =
  case parseNat 2100 (CodeUnits.toCharArray (trimAscii raw)) of
    Just y | y >= 1877 && y <= 2100 -> Just y
    _ -> Nothing

parseConditionFromLine :: String -> Maybe RecordCondition
parseConditionFromLine line =
  let
    chars = CodeUnits.toCharArray line
    isCondLine =
      containsChars (CodeUnits.toCharArray "მდგომარეობა") chars
        || containsChars (CodeUnits.toCharArray "Condition") chars
  in
    if not isCondLine then
      Nothing
    else if containsChars (CodeUnits.toCharArray "ახალივით") chars || containsChars (CodeUnits.toCharArray "(NM") chars then
      Just NearMint
    else if containsChars (CodeUnits.toCharArray "ახალი") chars || containsChars (CodeUnits.toCharArray "(M)") chars then
      Just Mint
    else if containsChars (CodeUnits.toCharArray "(VG+)") chars then
      Just VeryGoodPlus
    else if containsChars (CodeUnits.toCharArray "(VG)") chars then
      Just VeryGood
    else if containsChars (CodeUnits.toCharArray "(G+)") chars then
      Just GoodPlus
    else if containsChars (CodeUnits.toCharArray "(G)") chars then
      Just Good
    else if containsChars (CodeUnits.toCharArray "(F)") chars then
      Just Fair
    else if containsChars (CodeUnits.toCharArray "(P)") chars then
      Just Poor
    else
      Just Mint

removePlaylistTable :: String -> String
removePlaylistTable raw =
  let
    chars = CodeUnits.toCharArray raw
  in
    case splitOnFirst (CodeUnits.toCharArray "<table") chars of
      Nothing -> raw
      Just { before, after } -> case splitOnFirst (CodeUnits.toCharArray "</table>") after of
        Nothing -> CodeUnits.fromCharArray before
        Just { after: rest } -> CodeUnits.fromCharArray (before <> rest)

parsePlaylistTracks :: String -> Array DraftTrack
parsePlaylistTracks raw =
  let
    chars = CodeUnits.toCharArray raw
  in
    case splitOnFirst (CodeUnits.toCharArray "<table") chars of
      Nothing -> []
      Just { after } ->
        let
          tableBody = case splitOnFirst (CodeUnits.toCharArray "</table>") after of
            Just { before } -> before
            Nothing -> after
        in
          parseTrRows (Array.length tableBody) [] tableBody
  where
  parseTrRows fuel acc remaining
    | fuel <= 0 = acc
    | otherwise =
        case splitOnFirst (CodeUnits.toCharArray "<tr") remaining of
          Nothing -> acc
          Just { after } ->
            case splitOnFirst (CodeUnits.toCharArray "</tr>") after of
              Nothing -> acc
              Just { before: rowChars, after: rest } ->
                let
                  nextAcc = case parseSingleRow rowChars of
                    Just tr -> Array.snoc acc tr
                    Nothing -> acc
                in
                  parseTrRows (fuel - 1) nextAcc rest

  parseSingleRow rowChars =
    let
      cells = extractTdCells (Array.length rowChars) [] rowChars
    in
      case Array.uncons cells of
        Nothing -> Nothing
        Just { head: c1, tail: r1 } -> case Array.uncons r1 of
          Nothing ->
            let
              t = stripHtmlTags (CodeUnits.fromCharArray c1)
            in
              if t == "" then Nothing
              else Just
                { position: ""
                , title: t
                , duration: ""
                , trackType: Just "track"
                , youtubeUrl: extractSafeHref c1
                }
          Just { head: c2 } ->
            let
              pos = stripHtmlTags (CodeUnits.fromCharArray c1)
              rawTitle = stripHtmlTags (CodeUnits.fromCharArray c2)
              splitTD = splitTrailingDuration rawTitle
              href = extractSafeHref c2
            in
              if splitTD.title == "" then Nothing
              else Just
                { position: pos
                , title: splitTD.title
                , duration: splitTD.duration
                , trackType: Just "track"
                , youtubeUrl: href
                }

  extractTdCells fuel acc remaining
    | fuel <= 0 = acc
    | otherwise =
        case splitOnFirst (CodeUnits.toCharArray "<td") remaining of
          Nothing -> acc
          Just { after } ->
            case splitOnFirst [ '>' ] after of
              Nothing -> acc
              Just { after: innerStart } ->
                case splitOnFirst (CodeUnits.toCharArray "</td>") innerStart of
                  Nothing -> acc
                  Just { before: cellContent, after: rest } ->
                    extractTdCells (fuel - 1) (Array.snoc acc cellContent) rest

extractSafeHref :: Array Char -> Maybe String
extractSafeHref chars =
  case splitOnFirst (CodeUnits.toCharArray "href=\"") chars of
    Just { after } -> extractUntil '"' after
    Nothing -> case splitOnFirst (CodeUnits.toCharArray "href='") chars of
      Just { after } -> extractUntil '\'' after
      Nothing -> Nothing
  where
  extractUntil quote cs = case splitOnFirst [ quote ] cs of
    Nothing -> Nothing
    Just { before } ->
      let
        url = trimAscii (CodeUnits.fromCharArray before)
      in
        if isHttpUrl url then Just url else Nothing

-- | Splits trailing `" 4:15"` duration suffix from a playlist link title when present.
splitTrailingDuration :: String -> { title :: String, duration :: String }
splitTrailingDuration raw =
  let
    trimmed = trimAscii raw
    rev = Array.reverse (CodeUnits.toCharArray trimmed)
  in
    case splitOnFirst [ ' ' ] rev of
      Nothing -> { title: trimmed, duration: "" }
      Just { before: lastRev, after: initRev } ->
        let
          lastChars = Array.reverse lastRev
          titlePart = trimAscii (CodeUnits.fromCharArray (Array.reverse initRev))
        in
          if titlePart /= "" && looksLikeDuration lastChars then
            { title: titlePart, duration: CodeUnits.fromCharArray lastChars }
          else
            { title: trimmed, duration: "" }

looksLikeDuration :: Array Char -> Boolean
looksLikeDuration cs = case splitOnFirst [ ':' ] cs of
  Nothing -> false
  Just { before, after } ->
    not (Array.null before)
      && Array.length after == 2
      && allDigits before
      && allDigits after
  where
  allDigits xs = case Array.uncons xs of
    Nothing -> true
    Just { head, tail } ->
      let
        c = Char.toCharCode head
      in
        (c >= 48 && c <= 57) && allDigits tail

resolveWpPrice :: String -> String -> Money
resolveWpPrice priceStr regularPriceStr =
  case Money.parseGel (trimAscii priceStr) of
    Just m | Money.isValid m -> m
    _ -> case Money.parseGel (trimAscii regularPriceStr) of
      Just m | Money.isValid m -> m
      _ -> Money.free

resolveWpStock :: Boolean -> Maybe Int -> String -> Int
resolveWpStock manageStock stockQuantity stockStatus =
  if manageStock then
    case stockQuantity of
      Just q | q > 0 -> q
      _ -> 0
  else if trimAscii stockStatus == "instock" then
    1
  else
    0

-- | Pure mapper from a WooCommerce product into Morevi's normalized `products` shape.
-- | Guarantees:
-- | - `Money.isValid price`
-- | - `stock >= 0`
-- | - `status == ProductActive` ONLY when `trimAscii title /= ""` and `Money.toTetri price > 0`
-- | - All image & track URLs pass `isHttpUrl`
mapWpProduct :: WpProductSource -> MappedWpProduct
mapWpProduct src =
  let
    parsedDesc = parseWpShortDescription src.shortDescription
    nameSplit = splitArtistAndTitle src.name
    artist = nameSplit.artist
    title = nameSplit.title
    price = resolveWpPrice src.price src.regularPrice
    stock = resolveWpStock src.manageStock src.stockQuantity src.stockStatus
    rawStatus = trimAscii src.status
    status =
      if rawStatus == "publish" then
        if trimAscii title /= "" && Money.toTetri price > 0 then ProductActive
        else ProductDraft
      else if rawStatus == "draft" || rawStatus == "pending" then
        ProductDraft
      else
        ProductArchived
    cleanImages = dedupStrings (Array.mapMaybe safeUrl src.imageUrls)
    coverImageUrl = fromMaybe "" (Array.head cleanImages)
    categories = dedupCategories src.categories
    oldWpSlug = trimAscii src.slug
    baseSlug =
      let
        fromWp = slugify oldWpSlug
      in
        if fromWp /= "" then fromWp
        else
          let
            fromName = slugify (if artist == "" then title else artist <> " " <> title)
          in
            if fromName /= "" then fromName else "wp-record-" <> show src.legacyWpId
    slugCandidates =
      { primary: baseSlug
      , fallbackWp: baseSlug <> "-wp-" <> show src.legacyWpId
      }
    permalinkPath = case src.permalink of
      Just p | trimAscii p /= "" -> Just (normalizeRedirectPath p)
      _ -> Nothing
    extraDesc =
      if parsedDesc.plainDescription /= "" then parsedDesc.plainDescription
      else stripHtmlTags src.description
  in
    { legacyWpId: src.legacyWpId
    , status
    , slugCandidates
    , oldWpSlug
    , permalinkPath
    , artist
    , title
    , label: parsedDesc.label
    , catno: parsedDesc.catno
    , year: parsedDesc.year
    , condition: parsedDesc.condition
    , price
    , stock
    , descriptionKa: extraDesc
    , descriptionEn: ""
    , coverImageUrl
    , imageUrls: cleanImages
    , tracks: parsedDesc.tracks
    , categories
    }
  where
  safeUrl u =
    let
      t = trimAscii u
    in
      if isHttpUrl t then Just t else Nothing

  dedupCategories cats = go [] cats
    where
    go acc rem = case Array.uncons rem of
      Nothing -> acc
      Just { head, tail } ->
        let
          cleanName = trimAscii head.name
          cleanSlug =
            let
              s = slugify head.slug
            in
              if s /= "" then s else slugify cleanName
        in
          if cleanName == "" || cleanSlug == "" || hasCatSlug cleanSlug acc then
            go acc tail
          else
            go (Array.snoc acc { name: cleanName, slug: cleanSlug }) tail

    hasCatSlug s xs = case Array.uncons xs of
      Nothing -> false
      Just { head, tail } -> head.slug == s || hasCatSlug s tail

-- | Builds `301` redirect entries for an imported WooCommerce product and its categories.
buildProductRedirects
  :: { oldWpSlug :: String
     , permalinkPath :: Maybe String
     , finalSlug :: String
     , categories :: Array DraftCategory
     }
  -> Array RedirectEntry
buildProductRedirects { oldWpSlug, permalinkPath, finalSlug, categories } =
  let
    cleanNewSlug = trimAscii finalSlug
    targetKa = "/records/" <> cleanNewSlug
    targetEn = "/en/records/" <> cleanNewSlug
    cleanOldSlug = trimAscii oldWpSlug
    productEntries =
      if cleanNewSlug == "" then []
      else
        ( if cleanOldSlug == "" then []
          else
            [ { oldPath: normalizeRedirectPath ("/product/" <> cleanOldSlug), newPath: targetKa, statusCode: 301 }
            , { oldPath: normalizeRedirectPath ("/en/product/" <> cleanOldSlug), newPath: targetEn, statusCode: 301 }
            ]
        )
          <> case permalinkPath of
            Just p ->
              let
                np = normalizeRedirectPath p
              in
                if np /= "/" && np /= targetKa && np /= targetEn then
                  [ { oldPath: np, newPath: targetKa, statusCode: 301 } ]
                else
                  []
            Nothing -> []
    catEntries = Array.concatMap
      ( \cat ->
          if cat.slug == "" then []
          else
            [ { oldPath: normalizeRedirectPath ("/product-category/" <> cat.slug)
              , newPath: "/?category=" <> cat.slug
              , statusCode: 301
              }
            , { oldPath: normalizeRedirectPath ("/en/product-category/" <> cat.slug)
              , newPath: "/en?category=" <> cat.slug
              , statusCode: 301
              }
            ]
      )
      categories
  in
    dedupRedirects (Array.filter (\e -> e.oldPath /= e.newPath && isSafeRedirectTarget e.newPath) (productEntries <> catEntries))

-- | Maps a WooCommerce customer record; drops entries without a valid email containing `@`.
mapWpCustomer :: WpCustomerSource -> Maybe MappedWpCustomer
mapWpCustomer src =
  let
    email = normalizeEmail src.email
    first = trimAscii src.firstName
    last = trimAscii src.lastName
    name =
      if first == "" then last
      else if last == "" then first
      else first <> " " <> last
  in
    if email == "" || not (containsChar '@' (CodeUnits.toCharArray email)) then
      Nothing
    else
      Just
        { legacyWpId: src.legacyWpId
        , email
        , name
        , phone: trimAscii src.phone
        }

-- | Maps a historical WooCommerce order into `legacy_orders` (isolated from live `orders`
-- | and `products.stock`). Guaranteed `totalTetri >= 0` and valid `Money`.
mapWpOrder :: WpOrderSource -> MappedWpLegacyOrder
mapWpOrder src =
  let
    parsedMoney = case Money.parseGel (trimAscii src.total) of
      Just m | Money.isValid m -> m
      _ -> Money.free
    cleanNumber =
      let
        n = trimAscii src.number
      in
        if n == "" then "WP-" <> show src.legacyWpId else n
    cleanCurrency =
      let
        c = trimAscii src.currency
      in
        if c == "" then "GEL" else c
    cleanStatus =
      let
        s = trimAscii src.status
      in
        if s == "" then "unknown" else s
  in
    { legacyWpId: src.legacyWpId
    , orderNumber: cleanNumber
    , customerEmail: normalizeEmail src.customerEmail
    , customerName: trimAscii src.customerName
    , customerPhone: trimAscii src.customerPhone
    , status: cleanStatus
    , total: parsedMoney
    , totalTetri: Money.toTetri parsedMoney
    , currency: cleanCurrency
    , items: src.items
    }

-- | Pure character-level helpers (Lean-friendly, total, linear).

isSpace :: Char -> Boolean
isSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

toLowerAsciiChar :: Char -> Char
toLowerAsciiChar c =
  let
    code = Char.toCharCode c
  in
    if code >= 65 && code <= 90 then
      fromMaybe c (Char.fromCharCode (code + 32))
    else
      c

containsChar :: Char -> Array Char -> Boolean
containsChar target cs = case Array.uncons cs of
  Nothing -> false
  Just { head, tail } -> head == target || containsChar target tail

stripSchemeAndHost :: Array Char -> Array Char
stripSchemeAndHost cs =
  case splitOnFirst [ ':', '/', '/' ] cs of
    Nothing -> cs
    Just { before, after } ->
      if isAsciiLetters before then
        case splitOnFirst [ '/' ] after of
          Nothing -> [ '/' ]
          Just { after: pathRest } -> Array.cons '/' pathRest
      else
        cs
  where
  isAsciiLetters xs = case Array.uncons xs of
    Nothing -> false
    Just _ -> checkAll xs
  checkAll xs = case Array.uncons xs of
    Nothing -> true
    Just { head, tail } ->
      let
        code = Char.toCharCode head
      in
        ((code >= 65 && code <= 90) || (code >= 97 && code <= 122)) && checkAll tail

takeBeforeQueryOrHash :: Array Char -> Array Char
takeBeforeQueryOrHash cs = go [] cs
  where
  go acc rem = case Array.uncons rem of
    Nothing -> acc
    Just { head, tail } ->
      if head == '?' || head == '#' then acc
      else go (Array.snoc acc head) tail

ensureLeadingSlash :: Array Char -> Array Char
ensureLeadingSlash cs = case Array.uncons cs of
  Nothing -> [ '/' ]
  Just { head: '/' } -> cs
  Just _ -> Array.cons '/' cs

dropTrailingSlashes :: Array Char -> Array Char
dropTrailingSlashes cs =
  let
    rev = Array.reverse cs
    stripped = dropWhileSlash rev
  in
    case Array.uncons stripped of
      Nothing -> [ '/' ]
      Just _ -> Array.reverse stripped
  where
  dropWhileSlash xs = case Array.uncons xs of
    Just { head: '/', tail } -> dropWhileSlash tail
    _ -> xs

stripPrefixChars :: Array Char -> Array Char -> Maybe (Array Char)
stripPrefixChars prefix target = case Array.uncons prefix of
  Nothing -> Just target
  Just { head: ph, tail: pt } -> case Array.uncons target of
    Nothing -> Nothing
    Just { head: th, tail: tt } ->
      if ph == th then stripPrefixChars pt tt else Nothing

splitOnFirst :: Array Char -> Array Char -> Maybe { before :: Array Char, after :: Array Char }
splitOnFirst pat target =
  if Array.null pat then Nothing
  else go [] target
  where
  go acc rem = case stripPrefixChars pat rem of
    Just after -> Just { before: acc, after }
    Nothing -> case Array.uncons rem of
      Nothing -> Nothing
      Just { head, tail } -> go (Array.snoc acc head) tail

containsChars :: Array Char -> Array Char -> Boolean
containsChars pat target = case splitOnFirst pat target of
  Just _ -> true
  Nothing -> false

splitLines :: String -> Array String
splitLines raw = go [] [] (CodeUnits.toCharArray raw)
  where
  go acc cur cs = case Array.uncons cs of
    Nothing ->
      if Array.null cur then acc
      else Array.snoc acc (CodeUnits.fromCharArray cur)
    Just { head, tail } ->
      if head == '\n' || head == '\r' then
        if Array.null cur then go acc [] tail
        else go (Array.snoc acc (CodeUnits.fromCharArray cur)) [] tail
      else
        go acc (Array.snoc cur head) tail

dedupStrings :: Array String -> Array String
dedupStrings = go []
  where
  go acc rem = case Array.uncons rem of
    Nothing -> acc
    Just { head, tail } ->
      if elemString head acc then go acc tail
      else go (Array.snoc acc head) tail

  elemString s xs = case Array.uncons xs of
    Nothing -> false
    Just { head, tail } -> head == s || elemString s tail

dedupRedirects :: Array RedirectEntry -> Array RedirectEntry
dedupRedirects = go []
  where
  go acc rem = case Array.uncons rem of
    Nothing -> acc
    Just { head, tail } ->
      if hasOld head.oldPath acc then go acc tail
      else go (Array.snoc acc head) tail

  hasOld p xs = case Array.uncons xs of
    Nothing -> false
    Just { head, tail } -> head.oldPath == p || hasOld p tail
