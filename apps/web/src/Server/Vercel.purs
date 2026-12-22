-- | Server-only Vercel runtime helpers (`waitUntil`) via checked npm imports.
module Server.Vercel
  ( scheduleWaitUntil
  , scheduleWaitUntilEffect
  , getBackgroundRunCount
  , recordBackgroundRun
  ) where

import Prelude

import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import JS.Npm (Promise)
import JS.Npm.Aff (toNpm)
import TanStack.Start (ServerM, ServerRef, createServerRef, modifyServerRef, readServerRef)
import npm "@vercel/functions" as Vercel

backgroundRuns :: ServerRef Int
backgroundRuns = createServerRef 0

getBackgroundRunCount :: ServerM Int
getBackgroundRunCount = readServerRef backgroundRuns

recordBackgroundRun :: ServerM Int
recordBackgroundRun = modifyServerRef (_ + 1) backgroundRuns

-- | Hand an `Aff Unit` to Vercel's `waitUntil` from `Effect`.
scheduleWaitUntilEffect :: Aff Unit -> Effect Unit
scheduleWaitUntilEffect work = do
  promise <- toNpm work
  registerWaitUntil promise

-- | Hand an `Aff Unit` to Vercel's `waitUntil` so work finishes after the HTTP response is sent.
scheduleWaitUntil :: Aff Unit -> ServerM Unit
scheduleWaitUntil = liftEffect <<< scheduleWaitUntilEffect

registerWaitUntil :: Promise Unit -> Effect Unit
registerWaitUntil promise = do
  _ <- Vercel.waitUntil(promise)
  pure unit
