-- | The only module that uses the driver. The Vite plugin keeps what is called `*.Server` out of the
-- | browser's files.
module Turso.Server (Mode(..), send) where

import Prelude

import Effect (Effect)
import Effect.Aff (Aff, bracket, try)
import Effect.Class (liftEffect)
import Foreign (Foreign)
import JS.Npm (Promise)
import JS.Npm.Aff (fromNpm)
import npm "@tursodatabase/serverless" as Turso

-- | Without a mode, the driver doesn't undo the statements before one that fails.
data Mode = Immediate | Read

-- | A connection can only do one thing at a time, and making one doesn't use the network.
-- | Closing it after each batch releases the server-side Hrana stream immediately.
send :: { url :: String, authToken :: String } -> Mode -> Array { sql :: String, args :: Array Foreign } -> Aff Foreign
send database mode statements =
  bracket
    (liftEffect (prepare database mode statements))
    (\{ close } -> void (try (fromNpm close)))
    (\{ run } -> fromNpm run)

prepare
  :: { url :: String, authToken :: String }
  -> Mode
  -> Array { sql :: String, args :: Array Foreign }
  -> Effect { run :: Effect (Promise Foreign), close :: Effect (Promise Unit) }
prepare database mode statements = do
  connection <- Turso.connect(database)
  pure
    { run: case mode of
        Immediate -> connection.batch(statements, "immediate")
        Read -> connection.batch(statements, "read")
    , close: connection.close()
    }
