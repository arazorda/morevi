-- | Global TanStack Start options & request middleware for Morevi.
-- | Serves legacy WordPress `301` redirects from `url_redirects` on `404` `GET`/`HEAD`
-- | responses with zero database overhead on live `200` routes.
module Start
  ( redirectMiddleware
  , startContext
  , startOptions
  ) where

import Prelude

import Catalogue.Cache (notFoundCacheHeaders)
import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Server.Redirects (resolveRedirectResponse)
import TanStack.Router (SSRMode(..))
import TanStack.Start
  ( CompiledStartOptions
  , HandlerType(..)
  , MiddlewareOutcome(..)
  , RequestMiddleware
  , StartContext
  , apiRequestMethod
  , apiRequestUrl
  , continue
  , createRequestMiddleware
  , defaultStartOptions
  , defineStart
  , nextResultHeader
  , nextResultStatus
  , setNextResultHeader
  , singleRequestMiddleware
  )

redirectMiddleware :: RequestMiddleware () ()
redirectMiddleware =
  createRequestMiddleware
    { server: \{ request, handlerType, next } ->
        let
          method = apiRequestMethod request
          isRead = method == "GET" || method == "HEAD"
        in
          if handlerType /= RouterHandler || not isRead then
            continue (next {})
          else do
            res <- next {}
            let status = nextResultStatus res
            if status /= 404 && status /= 307 && status /= 308 then
              pure (Continue res)
            else do
              mRedirect <- resolveRedirectResponse (apiRequestUrl request)
              case mRedirect of
                Just apiRes -> pure (ShortCircuitResponse apiRes)
                Nothing -> do
                  -- Keep SSR 404 responses on a short CDN TTL tagged `catalogue` so newly
                  -- published records or imported redirects invalidate stale 404s at the edge.
                  when
                    ( status == 404
                        && nextResultHeader "set-cookie" res == Nothing
                        && nextResultHeader "vercel-cdn-cache-control" res == Nothing
                    )
                    (traverse_ (\(Tuple name value) -> setNextResultHeader name value res) notFoundCacheHeaders)
                  pure (Continue res)
    }

start :: { options :: CompiledStartOptions, context :: StartContext () () }
start = defineStart
  ( defaultStartOptions
      { defaultSsr = ModeSSRFull
      , requestMiddleware = singleRequestMiddleware redirectMiddleware
      }
  )

startOptions :: CompiledStartOptions
startOptions = start.options

startContext :: StartContext () ()
startContext = start.context
