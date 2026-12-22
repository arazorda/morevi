-- | The only module that uses the driver. The Vite plugin keeps what is called `*.Server` out of the
-- | browser's files.
module Turso.Server (Mode(..), send) where

import Prelude

import Effect (Effect)
import Effect.Aff (Aff)
import Foreign (Foreign)
import JS.Npm (Promise)
import JS.Npm.Aff (fromNpm)
import npm "@tursodatabase/serverless" as Turso

-- | Without a mode, the driver doesn't undo the statements before one that fails.
data Mode = Immediate | Read

send :: { url :: String, authToken :: String } -> Mode -> Array { sql :: String, args :: Array Foreign } -> Aff Foreign
send database mode statements = fromNpm case mode of
  Immediate -> immediate database statements
  Read -> read database statements

-- A connection can only do one thing at a time, and making one doesn't use the network.

immediate :: { url :: String, authToken :: String } -> Array { sql :: String, args :: Array Foreign } -> Effect (Promise Foreign)
immediate database statements = do
  connection <- Turso.connect(database)
  connection.batch(statements, "immediate")

read :: { url :: String, authToken :: String } -> Array { sql :: String, args :: Array Foreign } -> Effect (Promise Foreign)
read database statements = do
  connection <- Turso.connect(database)
  connection.batch(statements, "read")
