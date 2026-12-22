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

-- | Constant-time equality over UTF-16 code units (for bearer tokens and hex HMACs).
constantTimeEquals :: String -> String -> Boolean
constantTimeEquals a b =
  let
    ca = map toCharCode (toCharArray a)
    cb = map toCharCode (toCharArray b)
    sameLen = length ca == length cb
    diff = foldl (.|.) 0 (zipWith xor ca cb)
  in
    sameLen && diff == 0

-- | Verify `Authorization: Bearer <secret>` in constant time.
verifyBearerSecret :: String -> Maybe String -> Boolean
verifyBearerSecret expected mHeader = case mHeader >>= stripPrefix (Pattern "Bearer ") of
  Just provided -> constantTimeEquals expected provided
  Nothing -> false
