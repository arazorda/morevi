-- | Domain cookie configuration and helpers built on `TanStack.Start`'s validated HTTP cookie
-- | primitives (`withCookieOptions`, `clearCookieWithOptions`, `defaultSecureCookieOptions`).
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
  , browserIdCookieOptions
  , sessionCookieOptions
  , withBrowserIdCookie
  , withSessionCookie
  , clearSessionCookie
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), split, trim)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import TanStack.Start
  ( ApiResponse
  , CookieOptions
  , clearCookieWithOptions
  , defaultSecureCookieOptions
  , devCookieOptions
  , withCookieOptions
  )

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

baseOptions :: Boolean -> CookieOptions
baseOptions secure = if secure then defaultSecureCookieOptions else devCookieOptions

browserIdCookieOptions :: Boolean -> CookieOptions
browserIdCookieOptions secure = (baseOptions secure) { maxAge = Just browserIdMaxAgeSeconds }

sessionCookieOptions :: { maxAgeSeconds :: Int, secure :: Boolean } -> CookieOptions
sessionCookieOptions { maxAgeSeconds, secure } =
  (baseOptions secure) { maxAge = Just (max 0 maxAgeSeconds) }

-- | Append validated `Set-Cookie` for `morevi_browser_id` on an `ApiResponse`.
withBrowserIdCookie :: { value :: String, secure :: Boolean } -> ApiResponse -> ApiResponse
withBrowserIdCookie { value, secure } =
  withCookieOptions browserIdCookieName value (browserIdCookieOptions secure)

-- | Append validated `Set-Cookie` for `morevi_session` on an `ApiResponse`.
withSessionCookie :: { value :: String, maxAgeSeconds :: Int, secure :: Boolean } -> ApiResponse -> ApiResponse
withSessionCookie { value, maxAgeSeconds, secure } =
  withCookieOptions sessionCookieName value (sessionCookieOptions { maxAgeSeconds, secure })

-- | Append validated clearing `Set-Cookie` (`Max-Age=0`) for `morevi_session` on logout.
clearSessionCookie :: { secure :: Boolean } -> ApiResponse -> ApiResponse
clearSessionCookie { secure } =
  clearCookieWithOptions sessionCookieName (baseOptions secure)
