-- | Server-only `sharp` image resizing and optional Vercel Blob photo upload via checked
-- | `import npm "sharp"` and `purescript-fetch` (zero handwritten JS FFI).
module Server.Image
  ( BlobPhotoConfig
  , ImageCheckResult
  , resizeBytesToWebp
  , runSharpResizeCheck
  , transferPhotoIfConfigured
  ) where

import Prelude

import Control.Parallel (parOneOf)
import Data.ArrayBuffer.Typed as Typed
import Data.ArrayBuffer.Types (Uint8Array)
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable)
import Data.String (Pattern(..), stripSuffix, trim)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, delay, message, try)
import Effect.Class (liftEffect)
import Fetch (fetch)
import JS.Npm (Promise)
import JS.Npm.Aff (fromNpm)
import Morevi.Discogs (isHttpUrl)
import npm "sharp" as Sharp
import Yoga.JSON as JSON

type SharpOutputInfo =
  { format :: String
  , size :: Number
  , width :: Number
  , height :: Number
  , channels :: Number
  , premultiplied :: Boolean
  , hasAlpha :: Boolean
  , cropOffsetLeft :: Nullable Number
  , cropOffsetTop :: Nullable Number
  , trimOffsetLeft :: Nullable Number
  , trimOffsetTop :: Nullable Number
  , textAutofitDpi :: Nullable Number
  , attentionX :: Nullable Number
  , attentionY :: Nullable Number
  , pages :: Nullable Number
  , pageHeight :: Nullable Number
  }

type ImageCheckResult =
  { ok :: Boolean
  , width :: Int
  , height :: Int
  , channels :: Int
  , format :: String
  , byteLength :: Int
  , sharpVersion :: String
  }

type BlobPhotoConfig =
  { token :: Maybe String
  , apiBaseUrl :: String
  , maxDimension :: Int
  }

resizeSample :: Effect (Promise { data :: Uint8Array, info :: SharpOutputInfo })
resizeSample = do
  img <- Sharp.default({ create: { width: 64, height: 64, channels: 4, background: "rgba(154, 52, 18, 1)" } })
  resized <- img.resize(32, 32)
  webp <- resized.webp()
  webp.toBuffer({ resolveWithObject: true })

runSharpResizeCheck :: Aff ImageCheckResult
runSharpResizeCheck = do
  sharpVersion <- liftEffect Sharp.default.versions.sharp
  { info } <- fromNpm resizeSample
  let
    width = floor info.width
    height = floor info.height
    channels = floor info.channels
    byteLength = floor info.size
  pure
    { ok: width == 32 && height == 32 && channels == 4 && info.format == "webp" && byteLength > 0 && sharpVersion /= ""
    , width
    , height
    , channels
    , format: info.format
    , byteLength
    , sharpVersion
    }

resizeBytesImpl :: Uint8Array -> Number -> Effect (Promise { data :: Uint8Array, info :: SharpOutputInfo })
resizeBytesImpl inputBytes maxDim = do
  img <- Sharp.default(inputBytes)
  resized <- img.resize({ width: maxDim, height: maxDim, fit: "inside", withoutEnlargement: true })
  webp <- resized.webp({ quality: 82 })
  webp.toBuffer({ resolveWithObject: true })

-- | Resizes raw image bytes to WebP within `maxDimension x maxDimension` without enlarging.
resizeBytesToWebp :: Uint8Array -> Int -> Aff (Either String Uint8Array)
resizeBytesToWebp bytes maxDimension = do
  res <- try (fromNpm (resizeBytesImpl bytes (toNumber (max 64 maxDimension))))
  pure case res of
    Left err -> Left (message err)
    Right { data: outBytes } -> Right outBytes

type BlobUploadResponse =
  { url :: String
  }

-- | When `BLOB_READ_WRITE_TOKEN` is configured, downloads a WordPress photo, resizes it once
-- | to WebP via `sharp`, and uploads it idempotently (`x-add-random-suffix: 0`) to Vercel Blob.
-- | When Blob is not configured (or on any transient error), safely keeps the sanitized HTTP(S) URL.
transferPhotoIfConfigured
  :: BlobPhotoConfig
  -> { wpProductId :: Int, index :: Int, sourceUrl :: String }
  -> Aff String
transferPhotoIfConfigured cfg { wpProductId, index, sourceUrl } =
  case cfg.token of
    Nothing -> pure sourceUrl
    Just tok | trim tok == "" -> pure sourceUrl
    Just tok ->
      if not (isHttpUrl sourceUrl) then
        pure sourceUrl
      else do
        eRaw <- fetchImageBytes sourceUrl 10000
        case eRaw of
          Left _ -> pure sourceUrl
          Right rawBytes -> do
            eWebp <- resizeBytesToWebp rawBytes cfg.maxDimension
            case eWebp of
              Left _ -> pure sourceUrl
              Right webpBytes -> do
                let
                  baseUrl = stripTrailingSlashes (trim cfg.apiBaseUrl)
                  pathname = "wp-photos/" <> show wpProductId <> "/" <> show index <> ".webp"
                eUploaded <- uploadBlobBytes { url: baseUrl <> "/" <> pathname, token: trim tok, bytes: webpBytes } 15000
                pure case eUploaded of
                  Right uploadedUrl | isHttpUrl uploadedUrl -> uploadedUrl
                  _ -> sourceUrl

fetchImageBytes :: String -> Int -> Aff (Either String Uint8Array)
fetchImageBytes url timeoutMs = do
  outcome <- parOneOf
    [ Just <$> try do
        res <- fetch url { method: GET }
        if res.status >= 200 && res.status < 300 then do
          ab <- res.arrayBuffer
          u8 <- liftEffect (Typed.whole ab :: Effect Uint8Array)
          pure (Right u8)
        else
          pure (Left ("HTTP " <> show res.status))
    , Nothing <$ delay (Milliseconds (toNumber timeoutMs))
    ]
  pure case outcome of
    Nothing -> Left "timeout"
    Just (Left err) -> Left (message err)
    Just (Right inner) -> inner

uploadBlobBytes :: { url :: String, token :: String, bytes :: Uint8Array } -> Int -> Aff (Either String String)
uploadBlobBytes { url, token, bytes } timeoutMs = do
  outcome <- parOneOf
    [ Just <$> try do
        res <- fetch url
          { method: PUT
          , headers:
              { "Authorization": "Bearer " <> token
              , "x-add-random-suffix": "0"
              , "x-content-type": "image/webp"
              }
          , body: bytes
          }
        text <- res.text
        if res.status >= 200 && res.status < 300 then
          pure case JSON.readJSON text of
            Right (parsed :: BlobUploadResponse) -> Right parsed.url
            Left _ -> Left "invalid blob response json"
        else
          pure (Left ("HTTP " <> show res.status))
    , Nothing <$ delay (Milliseconds (toNumber timeoutMs))
    ]
  pure case outcome of
    Nothing -> Left "timeout"
    Just (Left err) -> Left (message err)
    Just (Right inner) -> inner

stripTrailingSlashes :: String -> String
stripTrailingSlashes s = case stripSuffix (Pattern "/") s of
  Just rest -> stripTrailingSlashes rest
  Nothing -> s
