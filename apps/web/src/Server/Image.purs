-- | Server-only `sharp` image-resizing check via checked `import npm "sharp"` (zero handwritten JS FFI).
module Server.Image
  ( ImageCheckResult
  , runSharpResizeCheck
  ) where

import Prelude

import Data.ArrayBuffer.Types (Uint8Array)
import Data.Int (floor)
import Data.Nullable (Nullable)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import JS.Npm (Promise)
import JS.Npm.Aff (fromNpm)
import npm "sharp" as Sharp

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
