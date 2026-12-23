-- | Domain types, Discogs API v2 JSON decoders, rate-limit header parsers, and resumable
-- | import cursor state. Decodes release metadata, cover/gallery image URLs, and YouTube
-- | video links without fetching image binaries.
module Discogs.Types
  ( ChunkBudget
  , ChunkResult
  , ChunkStopReason(..)
  , CollectionFolder
  , CollectionItem
  , CollectionNote
  , Config
  , DiscogsError(..)
  , DiscogsResponse
  , FolderReleasesPage
  , ImportCursor
  , ImportedItem
  , Pagination
  , RateLimitInfo
  , ReleaseArtist
  , ReleaseBasicInfo
  , ReleaseDetail
  , ReleaseFormat
  , ReleaseImage
  , ReleaseLabel
  , ReleaseVideo
  , Track
  , classifyHttpStatus
  , decodeFolderReleasesPage
  , decodeFolders
  , decodeImportCursor
  , decodeReleaseDetail
  , defaultApiBaseUrl
  , defaultChunkBudget
  , defaultConfig
  , emptyRateLimit
  , encodeImportCursor
  , formatArtists
  , initImportCursor
  , isRetryableError
  , parseHeaderInt
  , validateConfig
  ) where

import Prelude

import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith, trim)
import Data.String as String
import Foreign (renderForeignError)
import Yoga.JSON (class ReadForeign, readJSON, writeJSON)

defaultApiBaseUrl :: String
defaultApiBaseUrl = "https://api.discogs.com"

type Config =
  { token :: String
  , userAgent :: String
  , apiBaseUrl :: String
  , timeoutMs :: Int
  }

defaultConfig :: { token :: String, userAgent :: String } -> Config
defaultConfig { token, userAgent } =
  { token
  , userAgent
  , apiBaseUrl: defaultApiBaseUrl
  , timeoutMs: 10000
  }

type RateLimitInfo =
  { limit :: Maybe Int
  , remaining :: Maybe Int
  , used :: Maybe Int
  , retryAfterSeconds :: Maybe Int
  }

emptyRateLimit :: RateLimitInfo
emptyRateLimit =
  { limit: Nothing
  , remaining: Nothing
  , used: Nothing
  , retryAfterSeconds: Nothing
  }

type DiscogsResponse a =
  { value :: a
  , rateLimit :: RateLimitInfo
  }

data DiscogsError
  = RateLimited
      { retryAfterSeconds :: Maybe Int
      , rateLimit :: RateLimitInfo
      , body :: String
      }
  | Unauthorized
      { status :: Int
      , body :: String
      }
  | NotFound
      { body :: String
      }
  | HttpError
      { status :: Int
      , retryable :: Boolean
      , body :: String
      }
  | DecodeError String
  | Timeout
  | NetworkError String
  | InvalidConfig String

derive instance Eq DiscogsError

instance Show DiscogsError where
  show = case _ of
    RateLimited r -> "(RateLimited " <> show r <> ")"
    Unauthorized r -> "(Unauthorized " <> show r <> ")"
    NotFound r -> "(NotFound " <> show r <> ")"
    HttpError r -> "(HttpError " <> show r <> ")"
    DecodeError msg -> "(DecodeError " <> show msg <> ")"
    Timeout -> "Timeout"
    NetworkError msg -> "(NetworkError " <> show msg <> ")"
    InvalidConfig msg -> "(InvalidConfig " <> show msg <> ")"

isRetryableError :: DiscogsError -> Boolean
isRetryableError = case _ of
  RateLimited _ -> true
  HttpError { retryable } -> retryable
  Timeout -> true
  NetworkError _ -> true
  Unauthorized _ -> false
  NotFound _ -> false
  DecodeError _ -> false
  InvalidConfig _ -> false

type CollectionFolder =
  { id :: Int
  , name :: String
  , count :: Int
  }

type Pagination =
  { page :: Int
  , pages :: Int
  , perPage :: Int
  , items :: Int
  }

type ReleaseArtist =
  { name :: String
  , anv :: Maybe String
  , join :: Maybe String
  }

type ReleaseLabel =
  { name :: String
  , catno :: Maybe String
  }

type ReleaseFormat =
  { name :: String
  , qty :: Maybe String
  , text :: Maybe String
  , descriptions :: Array String
  }

type CollectionNote =
  { fieldId :: Int
  , value :: String
  }

type ReleaseImage =
  { imageType :: String
  , uri :: String
  , uri150 :: Maybe String
  }

type ReleaseVideo =
  { uri :: String
  , title :: String
  , duration :: Maybe Int
  , embed :: Maybe Boolean
  }

-- | Release metadata returned in a collection listing (`basic_information`).
type ReleaseBasicInfo =
  { id :: Int
  , title :: String
  , year :: Maybe Int
  , thumb :: Maybe String
  , coverImage :: Maybe String
  , artists :: Array ReleaseArtist
  , labels :: Array ReleaseLabel
  , formats :: Array ReleaseFormat
  , genres :: Array String
  , styles :: Array String
  }

type CollectionItem =
  { releaseId :: Int
  , instanceId :: Int
  , folderId :: Int
  , dateAdded :: Maybe String
  , basicInfo :: ReleaseBasicInfo
  , notes :: Array CollectionNote
  }

type FolderReleasesPage =
  { pagination :: Pagination
  , releases :: Array CollectionItem
  }

type Track =
  { position :: String
  , title :: String
  , duration :: String
  , trackType :: Maybe String
  }

-- | Full release details from `GET /releases/{release_id}`.
type ReleaseDetail =
  { id :: Int
  , title :: String
  , year :: Maybe Int
  , country :: Maybe String
  , released :: Maybe String
  , releaseNotes :: Maybe String
  , artists :: Array ReleaseArtist
  , labels :: Array ReleaseLabel
  , formats :: Array ReleaseFormat
  , genres :: Array String
  , styles :: Array String
  , tracklist :: Array Track
  , images :: Array ReleaseImage
  , videos :: Array ReleaseVideo
  }

type ImportedItem =
  { collectionItem :: CollectionItem
  , release :: Maybe ReleaseDetail
  }

-- | Serializable cursor persisted between cron ticks so large folders resume mid-page
-- | without re-fetching completed items or missing releases.
type ImportCursor =
  { username :: String
  , folderId :: Int
  , nextPage :: Int
  , perPage :: Int
  , skipInPage :: Int
  , totalPages :: Maybe Int
  , totalItems :: Maybe Int
  , done :: Boolean
  }

initImportCursor :: { username :: String, folderId :: Int, perPage :: Int } -> ImportCursor
initImportCursor { username, folderId, perPage } =
  { username
  , folderId
  , nextPage: 1
  , perPage: clamp 1 100 perPage
  , skipInPage: 0
  , totalPages: Nothing
  , totalItems: Nothing
  , done: false
  }

encodeImportCursor :: ImportCursor -> String
encodeImportCursor = writeJSON

decodeImportCursor :: String -> Either String ImportCursor
decodeImportCursor raw = do
  cursor :: ImportCursor <- decodeJson "import cursor" raw
  if String.length (trim cursor.username) == 0 then
    Left "import cursor username must not be empty"
  else if cursor.folderId < 0 then
    Left "import cursor folderId must be non-negative"
  else if cursor.nextPage < 1 then
    Left "import cursor nextPage must be >= 1"
  else if cursor.perPage < 1 || cursor.perPage > 100 then
    Left "import cursor perPage must be between 1 and 100"
  else if cursor.skipInPage < 0 then
    Left "import cursor skipInPage must be non-negative"
  else
    Right cursor

type ChunkBudget =
  { maxRequests :: Int
  , maxDurationMs :: Int
  , minRemainingRateLimit :: Int
  , fetchReleaseDetails :: Boolean
  }

-- | Safe default for a single cron tick: at most 40 requests (well below Discogs' 60 req/min
-- | limit), at most 4 minutes (safely below a 5-minute serverless function timeout), stopping
-- | early when `X-Discogs-Ratelimit-Remaining <= 5`.
defaultChunkBudget :: ChunkBudget
defaultChunkBudget =
  { maxRequests: 40
  , maxDurationMs: 240000
  , minRemainingRateLimit: 5
  , fetchReleaseDetails: true
  }

data ChunkStopReason
  = Completed
  | RequestBudgetReached
  | TimeBudgetReached
  | RateLimitHeadroomReached { remaining :: Int }
  | RateLimitedStop { retryAfterSeconds :: Maybe Int }
  | ChunkError DiscogsError

derive instance Eq ChunkStopReason

instance Show ChunkStopReason where
  show = case _ of
    Completed -> "Completed"
    RequestBudgetReached -> "RequestBudgetReached"
    TimeBudgetReached -> "TimeBudgetReached"
    RateLimitHeadroomReached r -> "(RateLimitHeadroomReached " <> show r <> ")"
    RateLimitedStop r -> "(RateLimitedStop " <> show r <> ")"
    ChunkError err -> "(ChunkError " <> show err <> ")"

type ChunkResult =
  { items :: Array ImportedItem
  , nextCursor :: ImportCursor
  , requestsMade :: Int
  , lastRateLimit :: Maybe RateLimitInfo
  , stopReason :: ChunkStopReason
  }

validateConfig :: Config -> Either DiscogsError Unit
validateConfig config
  | String.length (trim config.token) == 0 =
      Left (InvalidConfig "Discogs token must not be empty")
  | String.length (trim config.userAgent) == 0 =
      Left (InvalidConfig "Discogs User-Agent must not be empty")
  | otherwise = Right unit

classifyHttpStatus :: Int -> RateLimitInfo -> String -> DiscogsError
classifyHttpStatus status rateLimit body
  | status == 429 =
      RateLimited
        { retryAfterSeconds: rateLimit.retryAfterSeconds
        , rateLimit
        , body
        }
  | status == 401 || status == 403 =
      Unauthorized { status, body }
  | status == 404 =
      NotFound { body }
  | status == 408 || (status >= 500 && status <= 599) =
      HttpError { status, retryable: true, body }
  | otherwise =
      HttpError { status, retryable: false, body }

-- | Formats Discogs artist credits using `anv` when present and each artist's `join` separator.
formatArtists :: Array ReleaseArtist -> String
formatArtists artists = go 0 ""
  where
  total = Array.length artists
  go idx acc = case Array.index artists idx of
    Nothing -> trim acc
    Just artist ->
      let
        display = fromMaybe artist.name (nonEmpty artist.anv)
        nextAcc = acc <> display
      in
        if idx + 1 >= total then
          trim nextAcc
        else
          let
            sep = case nonEmpty artist.join of
              Just "," -> ", "
              Just j -> " " <> j <> " "
              Nothing -> ", "
          in
            go (idx + 1) (nextAcc <> sep)

parseHeaderInt :: String -> Maybe Int
parseHeaderInt raw = case Int.fromString (trim raw) of
  Just n | n >= 0 -> Just n
  _ -> Nothing

-- | Raw JSON decoders

type RawFolder =
  { id :: Int
  , name :: String
  , count :: Int
  }

type RawFoldersResponse =
  { folders :: Array RawFolder
  }

decodeFolders :: String -> Either String (Array CollectionFolder)
decodeFolders body = do
  raw :: RawFoldersResponse <- decodeJson "folders response" body
  Right raw.folders

type RawPagination =
  { page :: Int
  , pages :: Int
  , per_page :: Int
  , items :: Int
  }

type RawArtist =
  { name :: String
  , anv :: Maybe String
  , join :: Maybe String
  }

type RawLabel =
  { name :: String
  , catno :: Maybe String
  }

type RawFormat =
  { name :: String
  , qty :: Maybe String
  , text :: Maybe String
  , descriptions :: Maybe (Array String)
  }

type RawCollectionNote =
  { field_id :: Int
  , value :: String
  }

type RawBasicInformation =
  { id :: Int
  , title :: String
  , year :: Maybe Int
  , thumb :: Maybe String
  , cover_image :: Maybe String
  , artists :: Maybe (Array RawArtist)
  , labels :: Maybe (Array RawLabel)
  , formats :: Maybe (Array RawFormat)
  , genres :: Maybe (Array String)
  , styles :: Maybe (Array String)
  }

type RawCollectionItem =
  { id :: Int
  , instance_id :: Int
  , folder_id :: Int
  , date_added :: Maybe String
  , basic_information :: RawBasicInformation
  , notes :: Maybe (Array RawCollectionNote)
  }

type RawFolderReleasesResponse =
  { pagination :: RawPagination
  , releases :: Array RawCollectionItem
  }

decodeFolderReleasesPage :: String -> Either String FolderReleasesPage
decodeFolderReleasesPage body = do
  raw :: RawFolderReleasesResponse <- decodeJson "folder releases response" body
  Right
    { pagination:
        { page: raw.pagination.page
        , pages: raw.pagination.pages
        , perPage: raw.pagination.per_page
        , items: raw.pagination.items
        }
    , releases: map toCollectionItem raw.releases
    }
  where
  toCollectionItem item =
    { releaseId: item.id
    , instanceId: item.instance_id
    , folderId: item.folder_id
    , dateAdded: nonEmpty item.date_added
    , basicInfo:
        { id: item.basic_information.id
        , title: item.basic_information.title
        , year: normalizeYear item.basic_information.year
        , thumb: nonEmpty item.basic_information.thumb
        , coverImage: nonEmpty item.basic_information.cover_image
        , artists: map toArtist (fromMaybe [] item.basic_information.artists)
        , labels: map toLabel (fromMaybe [] item.basic_information.labels)
        , formats: map toFormat (fromMaybe [] item.basic_information.formats)
        , genres: fromMaybe [] item.basic_information.genres
        , styles: fromMaybe [] item.basic_information.styles
        }
    , notes: map (\n -> { fieldId: n.field_id, value: n.value }) (fromMaybe [] item.notes)
    }

type RawTrack =
  { position :: Maybe String
  , title :: String
  , duration :: Maybe String
  , type_ :: Maybe String
  }

type RawImage =
  { type :: Maybe String
  , uri :: Maybe String
  , uri150 :: Maybe String
  }

type RawVideo =
  { uri :: Maybe String
  , title :: Maybe String
  , duration :: Maybe Int
  , embed :: Maybe Boolean
  }

type RawReleaseDetail =
  { id :: Int
  , title :: String
  , year :: Maybe Int
  , country :: Maybe String
  , released :: Maybe String
  , notes :: Maybe String
  , artists :: Maybe (Array RawArtist)
  , labels :: Maybe (Array RawLabel)
  , formats :: Maybe (Array RawFormat)
  , genres :: Maybe (Array String)
  , styles :: Maybe (Array String)
  , tracklist :: Maybe (Array RawTrack)
  , images :: Maybe (Array RawImage)
  , videos :: Maybe (Array RawVideo)
  }

decodeReleaseDetail :: String -> Either String ReleaseDetail
decodeReleaseDetail body = do
  raw :: RawReleaseDetail <- decodeJson "release detail response" body
  Right
    { id: raw.id
    , title: raw.title
    , year: normalizeYear raw.year
    , country: nonEmpty raw.country
    , released: nonEmpty raw.released
    , releaseNotes: nonEmpty raw.notes
    , artists: map toArtist (fromMaybe [] raw.artists)
    , labels: map toLabel (fromMaybe [] raw.labels)
    , formats: map toFormat (fromMaybe [] raw.formats)
    , genres: fromMaybe [] raw.genres
    , styles: fromMaybe [] raw.styles
    , tracklist: map toTrack (fromMaybe [] raw.tracklist)
    , images: Array.mapMaybe toImage (fromMaybe [] raw.images)
    , videos: Array.mapMaybe toVideo (fromMaybe [] raw.videos)
    }
  where
  toTrack tr =
    { position: fromMaybe "" tr.position
    , title: tr.title
    , duration: fromMaybe "" tr.duration
    , trackType: nonEmpty tr.type_
    }

  toImage img = case nonEmpty img.uri of
    Nothing -> Nothing
    Just uri ->
      Just
        { imageType: fromMaybe "secondary" (nonEmpty img.type)
        , uri
        , uri150: nonEmpty img.uri150
        }

  toVideo vid = case nonEmpty vid.uri of
    Nothing -> Nothing
    Just uri ->
      Just
        { uri
        , title: fromMaybe "" (nonEmpty vid.title)
        , duration: vid.duration
        , embed: vid.embed
        }

toArtist :: RawArtist -> ReleaseArtist
toArtist a =
  { name: a.name
  , anv: nonEmpty a.anv
  , join: nonEmpty a.join
  }

toLabel :: RawLabel -> ReleaseLabel
toLabel l =
  { name: l.name
  , catno: nonEmpty l.catno
  }

toFormat :: RawFormat -> ReleaseFormat
toFormat f =
  { name: f.name
  , qty: nonEmpty f.qty
  , text: nonEmpty f.text
  , descriptions: fromMaybe [] f.descriptions
  }

normalizeYear :: Maybe Int -> Maybe Int
normalizeYear = case _ of
  Just y | y > 0 -> Just y
  _ -> Nothing

nonEmpty :: Maybe String -> Maybe String
nonEmpty = case _ of
  Just s ->
    let
      t = trim s
    in
      if String.length t == 0 then Nothing else Just t
  Nothing -> Nothing

decodeJson :: forall a. ReadForeign a => String -> String -> Either String a
decodeJson label raw =
  lmap (\errs -> label <> " decode error: " <> joinWith "; " (map renderForeignError (Array.fromFoldable errs))) (readJSON raw)
