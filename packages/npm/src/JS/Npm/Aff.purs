module JS.Npm.Aff (fromNpm, toNpm) where

import Control.Promise as Promise
import Effect (Effect)
import Effect.Aff (Aff)
import JS.Npm (Promise)
import Unsafe.Coerce (unsafeCoerce)

-- | Waits for a promise of an npm package. Cancelling stops the waiting, not the work.
fromNpm :: forall a. Effect (Promise a) -> Aff a
fromNpm promise = Promise.toAffE (samePromise promise)
  where
  -- Both types are for the same JavaScript value.
  samePromise :: Effect (Promise a) -> Effect (Promise.Promise a)
  samePromise = unsafeCoerce

-- | Starts an `Aff` and returns it as a promise for an npm package (e.g. `waitUntil`).
toNpm :: forall a. Aff a -> Effect (Promise a)
toNpm aff = samePromise (Promise.fromAff aff)
  where
  samePromise :: Effect (Promise.Promise a) -> Effect (Promise a)
  samePromise = unsafeCoerce
