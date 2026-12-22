-- | Pure HTTP `Cookie` header parsing and `Set-Cookie` header builders for checkout browser
-- | identity (`morevi_browser_id`) and authenticated sessions (`morevi_session`).
-- |
-- | IMPORTANT: `morevi_browser_id` MUST ONLY be set on uncached checkout requests, NEVER on
-- | cached catalogue or product pages (`PLAN.md`).
module Server.AuthCookie
  ( browserIdCookieName
  , sessionCookieName
  , browserIdMaxAgeSeconds
  , sessionMaxAgeSeconds
  , parseCookies
  , lookupCookie
  , buildBrowserIdSetCookie
  , buildSessionSetCookie
  , clearSessionSetCookie
  , isSecureCookieContext
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), split, toLower, trim)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))

browserIdCookieName :: String
browserIdCookieName = "morevi_browser_id"

sessionCookieName :: String
sessionCookieName = "morevi_session"

-- | 30 days in seconds.
browserIdMaxAgeSeconds :: Int
browserIdMaxAgeSeconds = 2592000

-- | 30 days in seconds.
sessionMaxAgeSeconds :: Int
sessionMaxAgeSeconds = 2592000

-- | Parse an HTTP `Cookie` request header into `(name, value)` pairs.
parseCookies :: String -> Array (Tuple String String)
parseCookies rawHeader =
  Array.mapMaybe parsePair (split (Pattern ";") rawHeader)
  where
  parsePair segment =
    let
      trimmed = trim segment
    in
      case CodeUnits.indexOf (Pattern "=") trimmed of
        Nothing -> Nothing
        Just idx ->
          let
            name = trim (CodeUnits.take idx trimmed)
            value = trim (CodeUnits.drop (idx + 1) trimmed)
          in
            if name == "" then Nothing
            else Just (Tuple name value)

-- | Look up a named cookie from an optional `Cookie` request header.
lookupCookie :: String -> Maybe String -> Maybe String
lookupCookie name mHeader = do
  header <- mHeader
  Tuple _ value <- Array.find (\(Tuple k _) -> k == name) (parseCookies header)
  if value == "" then Nothing else Just value

-- | Build `Set-Cookie` for `morevi_browser_id` (`HttpOnly; Path=/; SameSite=Lax; Max-Age=2592000`,
-- | plus `Secure` when served over HTTPS).
buildBrowserIdSetCookie :: { value :: String, secure :: Boolean } -> String
buildBrowserIdSetCookie { value, secure } =
  browserIdCookieName
    <> "="
    <> value
    <> "; HttpOnly; Path=/; SameSite=Lax; Max-Age="
    <> show browserIdMaxAgeSeconds
    <> if secure then "; Secure" else ""

-- | Build `Set-Cookie` for `morevi_session` (`HttpOnly; Path=/; SameSite=Lax; Max-Age=<n>`,
-- | plus `Secure` when served over HTTPS).
buildSessionSetCookie :: { value :: String, maxAgeSeconds :: Int, secure :: Boolean } -> String
buildSessionSetCookie { value, maxAgeSeconds, secure } =
  sessionCookieName
    <> "="
    <> value
    <> "; HttpOnly; Path=/; SameSite=Lax; Max-Age="
    <> show (max 0 maxAgeSeconds)
    <> if secure then "; Secure" else ""

-- | Build clearing `Set-Cookie` for `morevi_session` (`Max-Age=0`) on logout.
clearSessionSetCookie :: { secure :: Boolean } -> String
clearSessionSetCookie { secure } =
  sessionCookieName
    <> "=; HttpOnly; Path=/; SameSite=Lax; Max-Age=0"
    <> if secure then "; Secure" else ""

-- | Determine whether cookies should include the `Secure` attribute based on `X-Forwarded-Proto`
-- | or the request URL scheme (`false` for plain `http://localhost` / `http://127.0.0.1`).
isSecureCookieContext :: { forwardedProto :: Maybe String, requestUrl :: String } -> Boolean
isSecureCookieContext { forwardedProto, requestUrl } = case forwardedProto of
  Just proto ->
    let
      first = toLower (trim (Array.head (split (Pattern ",") proto) # maybeEmpty))
    in
      first == "https"
  Nothing ->
    let
      lowered = toLower (trim requestUrl)
    in
      CodeUnits.take 8 lowered == "https://"
  where
  maybeEmpty = case _ of
    Just s -> s
    Nothing -> ""
