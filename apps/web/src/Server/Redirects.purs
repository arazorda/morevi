-- | Server-only lookup of legacy WordPress `301` redirects from `url_redirects`.
-- | Invoked by global request middleware in `Start.purs` ONLY after a `GET`/`HEAD` request
-- | produces a `404`, adding zero database overhead to live `200` routes.
module Server.Redirects
  ( resolveRedirectResponse
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (trim)
import Effect.Aff (try)
import Effect.Aff.Class (liftAff)
import TanStack.Start
  ( ApiResponse
  , HttpStatus(..)
  , ServerM
  , getServerEnv
  , redirectResponse
  , withResponseHeader
  )
import Turso.WpImport (lookupRedirect)

statusOfCode :: Int -> HttpStatus
statusOfCode = case _ of
  301 -> StatusMovedPermanently
  302 -> StatusFound
  307 -> StatusTemporaryRedirect
  308 -> StatusPermanentRedirect
  _ -> StatusMovedPermanently

-- | Looks up `rawUrlOrPath` in `url_redirects` and returns a CDN-cached HTTP redirect
-- | (`301` by default) when a safe redirect target exists.
resolveRedirectResponse :: String -> ServerM (Maybe ApiResponse)
resolveRedirectResponse rawUrlOrPath = do
  mDbUrl <- getServerEnv "TURSO_DATABASE_URL"
  case mDbUrl of
    Nothing -> pure Nothing
    Just url | trim url == "" -> pure Nothing
    Just url -> do
      authToken <- fromMaybe "" <$> getServerEnv "TURSO_AUTH_TOKEN"
      res <- liftAff (try (lookupRedirect { url: trim url, authToken } rawUrlOrPath))
      pure case res of
        Right (Just row) ->
          Just
            $ withResponseHeader "Vercel-CDN-Cache-Control" "public, s-maxage=86400, stale-while-revalidate=604800"
            $ withResponseHeader "Cache-Control" "public, max-age=0, must-revalidate"
            $ withResponseHeader "Vercel-Cache-Tag" "redirects,catalogue"
            $ redirectResponse (statusOfCode row.statusCode) row.newPath
        _ -> Nothing
