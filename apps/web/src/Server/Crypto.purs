-- | Server-only cryptographic helpers backed by checked `import npm "node:crypto"` (OpenSSL).
module Server.Crypto
  ( sha256Hex
  , sha256Utf8Hex
  , sha256Utf8HexEffect
  , hmacSha256Hex
  , verifyBearerSecret
  , constantTimeEquals
  , randomHex
  , randomIntBelow
  ) where

import Prelude

import Data.ArrayBuffer.Types (Uint8Array)
import Data.Int (floor)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), stripPrefix)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import npm "node:crypto" as Crypto

-- | SHA-256 hex digest of exact raw bytes (without parsing or re-encoding).
sha256Hex :: Uint8Array -> Aff String
sha256Hex bytes = liftEffect do
  hash <- Crypto.createHash("sha256")
  _ <- hash.update(bytes)
  hash.digest("hex")

-- | SHA-256 hex digest of a UTF-8 string in `Effect`.
sha256Utf8HexEffect :: String -> Effect String
sha256Utf8HexEffect input = do
  hash <- Crypto.createHash("sha256")
  _ <- hash.update(input)
  hash.digest("hex")

-- | SHA-256 hex digest of a UTF-8 string in `Aff`.
sha256Utf8Hex :: String -> Aff String
sha256Utf8Hex = liftEffect <<< sha256Utf8HexEffect

-- | HMAC-SHA256 hex digest of exact raw bytes using a UTF-8 secret key.
hmacSha256Hex :: String -> Uint8Array -> Aff String
hmacSha256Hex secret bytes = liftEffect do
  hmac <- Crypto.createHmac("sha256", secret)
  _ <- hmac.update(bytes)
  hmac.digest("hex")

-- | Constant-time equality via OpenSSL `crypto.timingSafeEqual` over fixed-length SHA-256 digests
-- | (leaks neither length nor prefix timing when comparing secrets or hex signatures).
constantTimeEquals :: String -> String -> Aff Boolean
constantTimeEquals a b = liftEffect do
  ha <- Crypto.createHash("sha256")
  _ <- ha.update(a)
  da <- ha.digest()
  hb <- Crypto.createHash("sha256")
  _ <- hb.update(b)
  db <- hb.digest()
  Crypto.timingSafeEqual(da, db)

-- | Verify `Authorization: Bearer <secret>` in constant time.
verifyBearerSecret :: String -> Maybe String -> Aff Boolean
verifyBearerSecret expected mHeader = case mHeader >>= stripPrefix (Pattern "Bearer ") of
  Just provided -> constantTimeEquals expected provided
  Nothing -> pure false

-- | Cryptographically secure random lowercase hex string of `byteCount` bytes (`byteCount * 2` chars).
randomHex :: Int -> Aff String
randomHex byteCount
  | byteCount <= 0 = pure ""
  | otherwise = liftEffect do
      buf <- Crypto.randomBytes(byteCount)
      buf.toString("hex")

-- | Cryptographically secure uniform random integer in `[0, maxExclusive)`.
randomIntBelow :: Int -> Aff Int
randomIntBelow maxExclusive
  | maxExclusive <= 1 = pure 0
  | otherwise = liftEffect (floor <$> Crypto.randomInt(0, maxExclusive))
