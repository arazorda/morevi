-- | Server-only `sharp` image-resizing check to verify native binary bundling in Nitro's Vercel preset.
-- |
-- | Uses a tiny reviewed JS FFI instead of `import npm "sharp"` because `sharp`'s `.d.ts` returns
-- | `Promise<Buffer<ArrayBuffer>>` / `OutputInfo` (`Channels = 1 | 2 | 3 | 4`), which the current
-- | compiler fork (`de15056e`) does not yet accept as an npm result type.
module Server.Image
  ( ImageCheckResult
  , runSharpResizeCheck
  ) where

import Prelude

import Control.Promise (Promise, toAffE)
import Effect (Effect)
import Effect.Aff (Aff)

type SharpResult =
  { width :: Int
  , height :: Int
  , format :: String
  , byteLength :: Int
  , sharpVersion :: String
  }

type ImageCheckResult =
  { ok :: Boolean
  , width :: Int
  , height :: Int
  , format :: String
  , byteLength :: Int
  , sharpVersion :: String
  }

foreign import resizeSampleImpl :: Effect (Promise SharpResult)

runSharpResizeCheck :: Aff ImageCheckResult
runSharpResizeCheck = do
  r <- toAffE resizeSampleImpl
  pure
    { ok: r.width == 32 && r.height == 32 && r.format == "webp" && r.byteLength > 0
    , width: r.width
    , height: r.height
    , format: r.format
    , byteLength: r.byteLength
    , sharpVersion: r.sharpVersion
    }
