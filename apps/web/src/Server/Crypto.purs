-- | Server-only cryptographic helpers for webhook raw-body hashing/HMAC, synchronous pure
-- | SHA-256 hashing for OTP/session tokens, and constant-time secret comparison.
module Server.Crypto
  ( sha256Hex
  , sha256Utf8Hex
  , hmacSha256Hex
  , verifyBearerSecret
  , constantTimeEquals
  , randomHex
  , randomIntBelow
  ) where

import Prelude

import Crypto.Subtle.Hash (digest, sha256)
import Crypto.Subtle.Key.Generate (generateKey, hmac) as KeyGen
import Crypto.Subtle.Key.Import (hmac, importKey)
import Crypto.Subtle.Key.Types (raw, sign)
import Crypto.Subtle.Sign (hmac, sign) as Sign
import Data.Array as Array
import Data.ArrayBuffer.ArrayBuffer (slice)
import Data.ArrayBuffer.Typed (buffer, byteLength, byteOffset)
import Data.ArrayBuffer.Types (ArrayBuffer, Uint8Array)
import Data.Char (toCharCode)
import Data.DateTime.Instant (unInstant)
import Data.Foldable (foldl)
import Data.Int.Bits (complement, shl, xor, zshr, (.&.), (.|.))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.String (Pattern(..), stripPrefix)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Now as Now
import Node.Buffer as Buffer
import Node.Buffer.Immutable as ImmutableBuffer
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
    sameLen = Array.length ca == Array.length cb
    diff = foldl (.|.) 0 (Array.zipWith xor ca cb)
  pure (sameLen && diff == 0)

-- | Verify `Authorization: Bearer <secret>` in constant time.
verifyBearerSecret :: String -> Maybe String -> Aff Boolean
verifyBearerSecret expected mHeader = case mHeader >>= stripPrefix (Pattern "Bearer ") of
  Just provided -> constantTimeEquals expected provided
  Nothing -> pure false

-- | Generate 32 cryptographically secure random bytes (256 bits) from WebCrypto's OS CSPRNG
-- | by generating a fresh non-extractable 512-bit HMAC-SHA256 key on every invocation and
-- | evaluating it as a PRF.
-- |
-- | Note: `yoga-subtlecrypto`'s `generateKey` wraps a JS `Promise` without `Effect`, so we
-- | bind a live `Effect` timestamp and thread it into the `generateKey` usages argument to
-- | guarantee neither `purs` nor `purs-backend-es` can float or cache the `Promise`.
randomBytes32 :: Unit -> Aff ImmutableBuffer.ImmutableBuffer
randomBytes32 _ = do
  instant <- liftEffect Now.now
  let
    ms = unwrap (unInstant instant)
    usages = if ms < 0.0 then [] else [ sign ]
  key <- KeyGen.generateKey (KeyGen.hmac sha256) false usages
  let tag = ImmutableBuffer.toArrayBuffer (ImmutableBuffer.fromString ("morevi-csprng-v1:" <> show ms) UTF8)
  ab <- Sign.sign Sign.hmac key tag
  pure (ImmutableBuffer.fromArrayBuffer ab)

-- | Cryptographically secure random lowercase hex string of `byteCount` bytes (`byteCount * 2` chars).
randomHex :: Int -> Aff String
randomHex byteCount
  | byteCount <= 0 = pure ""
  | byteCount <= 32 = do
      buf <- randomBytes32 unit
      pure (ImmutableBuffer.toString Hex (ImmutableBuffer.slice 0 byteCount buf))
  | otherwise = do
      headHex <- randomHex 32
      tailHex <- randomHex (byteCount - 32)
      pure (headHex <> tailHex)

-- | Cryptographically secure uniform random integer in `[0, maxExclusive)` using 24-bit
-- | rejection sampling (zero modulo bias; supports `1 <= maxExclusive <= 16777216`).
randomIntBelow :: Int -> Aff Int
randomIntBelow maxExclusive
  | maxExclusive <= 1 = pure 0
  | otherwise = go
      where
      space = 16777216 -- 2^24
      limit = (space / maxExclusive) * maxExclusive

      go = do
        buf <- randomBytes32 unit
        let bytes = ImmutableBuffer.toArray buf
        let b0 = fromMaybe 0 (Array.index bytes 0)
        let b1 = fromMaybe 0 (Array.index bytes 1)
        let b2 = fromMaybe 0 (Array.index bytes 2)
        let val = shl b0 16 .|. shl b1 8 .|. b2
        if val < limit then
          pure (val `mod` maxExclusive)
        else
          go

-- | Pure synchronous FIPS 180-4 SHA-256 hex digest over UTF-8 bytes (used for `IdService.hashLoginCode`
-- | and session token hashing without `unsafePerformEffect` or handwritten JS FFI).
sha256Utf8Hex :: String -> String
sha256Utf8Hex input =
  let
    rawBytes = ImmutableBuffer.toArray (ImmutableBuffer.fromString input UTF8)
    padded = padSha256Bytes rawBytes
    finalState = processBlocks initialSha256State padded 0
  in
    fromCharArray (Array.concatMap wordToHexChars finalState)

u32 :: Int -> Int -> Int
u32 hi lo = shl hi 16 .|. lo

add32 :: Int -> Int -> Int
add32 a b = (a + b) .|. 0

rotr32 :: Int -> Int -> Int
rotr32 n x = zshr x n .|. shl x (32 - n)

initialSha256State :: Array Int
initialSha256State =
  [ u32 0x6a09 0xe667
  , u32 0xbb67 0xae85
  , u32 0x3c6e 0xf372
  , u32 0xa54f 0xf53a
  , u32 0x510e 0x527f
  , u32 0x9b05 0x688c
  , u32 0x1f83 0xd9ab
  , u32 0x5be0 0xcd19
  ]

sha256K :: Array Int
sha256K =
  [ u32 0x428a 0x2f98
  , u32 0x7137 0x4491
  , u32 0xb5c0 0xfbcf
  , u32 0xe9b5 0xdba5
  , u32 0x3956 0xc25b
  , u32 0x59f1 0x11f1
  , u32 0x923f 0x82a4
  , u32 0xab1c 0x5ed5
  , u32 0xd807 0xaa98
  , u32 0x1283 0x5b01
  , u32 0x2431 0x85be
  , u32 0x550c 0x7dc3
  , u32 0x72be 0x5d74
  , u32 0x80de 0xb1fe
  , u32 0x9bdc 0x06a7
  , u32 0xc19b 0xf174
  , u32 0xe49b 0x69c1
  , u32 0xefbe 0x4786
  , u32 0x0fc1 0x9dc6
  , u32 0x240c 0xa1cc
  , u32 0x2de9 0x2c6f
  , u32 0x4a74 0x84aa
  , u32 0x5cb0 0xa9dc
  , u32 0x76f9 0x88da
  , u32 0x983e 0x5152
  , u32 0xa831 0xc66d
  , u32 0xb003 0x27c8
  , u32 0xbf59 0x7fc7
  , u32 0xc6e0 0x0bf3
  , u32 0xd5a7 0x9147
  , u32 0x06ca 0x6351
  , u32 0x1429 0x2967
  , u32 0x27b7 0x0a85
  , u32 0x2e1b 0x2138
  , u32 0x4d2c 0x6dfc
  , u32 0x5338 0x0d13
  , u32 0x650a 0x7354
  , u32 0x766a 0x0abb
  , u32 0x81c2 0xc92e
  , u32 0x9272 0x2c85
  , u32 0xa2bf 0xe8a1
  , u32 0xa81a 0x664b
  , u32 0xc24b 0x8b70
  , u32 0xc76c 0x51a3
  , u32 0xd192 0xe819
  , u32 0xd699 0x0624
  , u32 0xf40e 0x3585
  , u32 0x106a 0xa070
  , u32 0x19a4 0xc116
  , u32 0x1e37 0x6c08
  , u32 0x2748 0x774c
  , u32 0x34b0 0xbcb5
  , u32 0x391c 0x0cb3
  , u32 0x4ed8 0xaa4a
  , u32 0x5b9c 0xca4f
  , u32 0x682e 0x6ff3
  , u32 0x748f 0x82ee
  , u32 0x78a5 0x636f
  , u32 0x84c8 0x7814
  , u32 0x8cc7 0x0208
  , u32 0x90be 0xfffa
  , u32 0xa450 0x6ceb
  , u32 0xbef9 0xa3f7
  , u32 0xc671 0x78f2
  ]

padSha256Bytes :: Array Int -> Array Int
padSha256Bytes bytes =
  let
    len = Array.length bytes
    rem = (len + 9) `mod` 64
    zeroPadLen = if rem == 0 then 0 else 64 - rem
    bitLenHi = zshr len 29
    bitLenLo = shl len 3
    lenBytes =
      [ zshr bitLenHi 24 .&. 0xff
      , zshr bitLenHi 16 .&. 0xff
      , zshr bitLenHi 8 .&. 0xff
      , bitLenHi .&. 0xff
      , zshr bitLenLo 24 .&. 0xff
      , zshr bitLenLo 16 .&. 0xff
      , zshr bitLenLo 8 .&. 0xff
      , bitLenLo .&. 0xff
      ]
  in
    bytes <> [ 0x80 ] <> Array.replicate zeroPadLen 0 <> lenBytes

processBlocks :: Array Int -> Array Int -> Int -> Array Int
processBlocks state bytes offset
  | offset >= Array.length bytes = state
  | otherwise =
      let
        w = expandSchedule (readBlockWords bytes offset)
        nextState = compressBlock state w
      in
        processBlocks nextState bytes (offset + 64)

readBlockWords :: Array Int -> Int -> Array Int
readBlockWords bytes offset =
  map
    ( \i ->
        let
          base = offset + i * 4
          b0 = byteAt base
          b1 = byteAt (base + 1)
          b2 = byteAt (base + 2)
          b3 = byteAt (base + 3)
        in
          shl b0 24 .|. shl b1 16 .|. shl b2 8 .|. b3
    )
    (Array.range 0 15)
  where
  byteAt idx = fromMaybe 0 (Array.index bytes idx)

expandSchedule :: Array Int -> Array Int
expandSchedule initial = go 16 initial
  where
  go i w
    | i >= 64 = w
    | otherwise =
        let
          w15 = wordAt w (i - 15)
          w2 = wordAt w (i - 2)
          s0 = xor (xor (rotr32 7 w15) (rotr32 18 w15)) (zshr w15 3)
          s1 = xor (xor (rotr32 17 w2) (rotr32 19 w2)) (zshr w2 10)
          wi = add32 (add32 (wordAt w (i - 16)) s0) (add32 (wordAt w (i - 7)) s1)
        in
          go (i + 1) (Array.snoc w wi)

compressBlock :: Array Int -> Array Int -> Array Int
compressBlock state w =
  let
    h0 = wordAt state 0
    h1 = wordAt state 1
    h2 = wordAt state 2
    h3 = wordAt state 3
    h4 = wordAt state 4
    h5 = wordAt state 5
    h6 = wordAt state 6
    h7 = wordAt state 7
    r = runRounds 0 { a: h0, b: h1, c: h2, d: h3, e: h4, f: h5, g: h6, h: h7 }
  in
    [ add32 h0 r.a
    , add32 h1 r.b
    , add32 h2 r.c
    , add32 h3 r.d
    , add32 h4 r.e
    , add32 h5 r.f
    , add32 h6 r.g
    , add32 h7 r.h
    ]
  where
  runRounds i st
    | i >= 64 = st
    | otherwise =
        let
          bigS1 = xor (xor (rotr32 6 st.e) (rotr32 11 st.e)) (rotr32 25 st.e)
          ch = xor (st.e .&. st.f) (complement st.e .&. st.g)
          temp1 = add32 (add32 (add32 st.h bigS1) ch) (add32 (wordAt sha256K i) (wordAt w i))
          bigS0 = xor (xor (rotr32 2 st.a) (rotr32 13 st.a)) (rotr32 22 st.a)
          maj = xor (xor (st.a .&. st.b) (st.a .&. st.c)) (st.b .&. st.c)
          temp2 = add32 bigS0 maj
        in
          runRounds (i + 1)
            { a: add32 temp1 temp2
            , b: st.a
            , c: st.b
            , d: st.c
            , e: add32 st.d temp1
            , f: st.e
            , g: st.f
            , h: st.g
            }

wordAt :: Array Int -> Int -> Int
wordAt arr idx = fromMaybe 0 (Array.index arr idx)

wordToHexChars :: Int -> Array Char
wordToHexChars w =
  [ hexDigit (zshr w 28 .&. 0xf)
  , hexDigit (zshr w 24 .&. 0xf)
  , hexDigit (zshr w 20 .&. 0xf)
  , hexDigit (zshr w 16 .&. 0xf)
  , hexDigit (zshr w 12 .&. 0xf)
  , hexDigit (zshr w 8 .&. 0xf)
  , hexDigit (zshr w 4 .&. 0xf)
  , hexDigit (w .&. 0xf)
  ]

hexDigit :: Int -> Char
hexDigit = case _ of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  _ -> 'f'
