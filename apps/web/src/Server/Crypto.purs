-- | Server-only cryptographic helpers for webhook raw-body hashing/HMAC and constant-time secret comparison.
module Server.Crypto
  ( sha256Hex
  , hmacSha256Hex
  , verifyBearerSecret
  , constantTimeEquals
  ) where

import Prelude

import Crypto.Subtle.Hash (digest, sha256)
import Crypto.Subtle.Key.Import (hmac, importKey)
import Crypto.Subtle.Key.Types (raw, sign)
import Crypto.Subtle.Sign (hmac, sign) as Sign
import Data.Array (length, zipWith)
import Data.ArrayBuffer.ArrayBuffer (slice)
import Data.ArrayBuffer.Typed (buffer, byteLength, byteOffset)
import Data.ArrayBuffer.Types (ArrayBuffer, Uint8Array)
import Data.Foldable (foldl)
import Data.Int.Bits (xor, (.|.))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), stripPrefix)
import Data.String.CodeUnits (toCharArray)
import Data.Char (toCharCode)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Node.Buffer as Buffer
import Node.Encoding (Encoding(..))

-- | Extract the exact backing `ArrayBuffer` slice of a `Uint8Array` (respecting byteOffset/byteLength).
toExactArrayBuffer :: Uint8Array -> ArrayBuffer
toExactArrayBuffer bytes =
  let
    off = byteOffset bytes
    len = byteLength bytes
  in
    slice off (off + len) (buffer bytes)

arrayBufferToHex :: ArrayBuffer -> Aff String
arrayBufferToHex ab = liftEffect do
  buf <- Buffer.fromArrayBuffer ab
  Buffer.toString Hex buf

-- | SHA-256 hex digest of exact raw bytes (without parsing or re-encoding).
sha256Hex :: Uint8Array -> Aff String
sha256Hex bytes = do
  hashed <- digest sha256 (toExactArrayBuffer bytes)
  arrayBufferToHex hashed

-- | HMAC-SHA256 hex digest of exact raw bytes using a UTF-8 secret key.
hmacSha256Hex :: String -> Uint8Array -> Aff String
hmacSha256Hex secret bytes = do
  keyBuf <- liftEffect do
    buf <- Buffer.fromString secret UTF8
    Buffer.toArrayBuffer buf
  key <- importKey raw keyBuf (hmac sha256) false [ sign ]
  sig <- Sign.sign Sign.hmac key (toExactArrayBuffer bytes)
  arrayBufferToHex sig

-- | SHA-256 hex digest of a UTF-8 string.
sha256StringHex :: String -> Aff String
sha256StringHex str = do
  buf <- liftEffect do
    b <- Buffer.fromString str UTF8
    Buffer.toArrayBuffer b
  hashed <- digest sha256 buf
  arrayBufferToHex hashed

-- | Constant-time equality via fixed-length SHA-256 digest comparison (leaks neither length
-- | nor prefix timing when comparing secrets or hex signatures).
constantTimeEquals :: String -> String -> Aff Boolean
constantTimeEquals a b = do
  ha <- sha256StringHex a
  hb <- sha256StringHex b
  let
    ca = map toCharCode (toCharArray ha)
    cb = map toCharCode (toCharArray hb)
    sameLen = length ca == length cb
    diff = foldl (.|.) 0 (zipWith xor ca cb)
  pure (sameLen && diff == 0)

-- | Verify `Authorization: Bearer <secret>` in constant time.
verifyBearerSecret :: String -> Maybe String -> Aff Boolean
verifyBearerSecret expected mHeader = case mHeader >>= stripPrefix (Pattern "Bearer ") of
  Just provided -> constantTimeEquals expected provided
  Nothing -> pure false
