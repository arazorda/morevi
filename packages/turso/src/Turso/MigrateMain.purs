-- | CLI entrypoint for `scripts/migrate` to apply Turso schema migrations before deploy.
module Turso.MigrateMain (main) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Aff (message, runAff_)
import Effect.Console as Console
import Node.Process as Process
import Turso.Migrations (migrate)

main :: Effect Unit
main = do
  mUrl <- Process.lookupEnv "TURSO_DATABASE_URL"
  authToken <- fromMaybe "" <$> Process.lookupEnv "TURSO_AUTH_TOKEN"
  case mUrl of
    Just url | url /= "" ->
      runAff_
        ( case _ of
            Left err -> do
              Console.error ("Migration failed: " <> message err)
              Process.exit' 1
            Right _ ->
              Console.log "Turso migrations applied."
        )
        (migrate { url, authToken })
    _ -> do
      Console.error "TURSO_DATABASE_URL is required to run migrations"
      Process.exit' 1
