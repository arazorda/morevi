-- | Concurrent, crash-anywhere `EveryOrder` checks for `Morevi.Shop.Import` over the
-- | `Proof.Turso` model: single-runner lock, chunk lease mutual exclusion, crash & lost-answer
-- | recovery, exact re-import idempotence, duplicate-release multi-copy handling, rate-limit
-- | pause/resume, fatal error unlock, and draft publishability.
module Morevi.Shop.ImportChecks
  ( concurrentCronTicksSingleRunner
  , concurrentStartOnlyOneRun
  , crashAndLostAnswerResumeCompletes
  , fatalErrorReleasesLockAndKeepsPriorDrafts
  , publishRequiresPositivePriceAndInvalidatesCache
  , rateLimitPauseResumesCleanly
  , reimportChangesNothing
  , sameReleaseDifferentInstancesNonColliding
  , staleWorkerLeaseFenced
  ) where

import Prelude

import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff (attempt, forkAff, joinFiber)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Morevi.Discogs
  ( DiscogsDraftSource
  , ProductStatus(..)
  , PublishError(..)
  )
import Morevi.Money (Money(..))
import Morevi.Shop.Import
  ( FetchChunkOutcome(..)
  , ImportRunState(..)
  , PublishDraftError(..)
  , StartImportError(..)
  , StepImportResult(..)
  , cancelDiscogsImport
  , publishDraftProduct
  , startDiscogsImport
  , stepDiscogsImport
  )
import Morevi.Shop.ImportWorld
  ( DiscogsMockMode(..)
  , advanceImportClock
  , importServicesOf
  , importServicesWithLostDbAnswers
  , newImportWorld
  )
import Morevi.Time as Time
import Proof.Concurrent (EveryOrder, always, everyOrder, untilQuiet)
import Proof.Network (crash, newProcess, start)
import Proof.Turso (batch, rows, update)

sampleItem :: Int -> Int -> String -> String -> String -> String -> DiscogsDraftSource
sampleItem releaseId instanceId artist title cond notePrice =
  { releaseId
  , instanceId
  , folderId: 7
  , title
  , year: Just 1997
  , country: Just "UK"
  , artists: [ { name: artist, anv: Nothing, join: Nothing } ]
  , labels: [ { name: "Warp Records (2)", catno: Just ("CAT-" <> show releaseId) } ]
  , formats: [ { name: "Vinyl", qty: Just "1", text: Nothing, descriptions: [ "LP" ] } ]
  , genres: [ "Electronic" ]
  , styles: [ "IDM" ]
  , notes:
      [ { fieldId: 1, value: cond }
      , { fieldId: 3, value: notePrice }
      ]
  , tracklist: [ { position: "A1", title: "Track 1", duration: "4:00", trackType: Just "track" } ]
  , images: [ { imageType: "primary", uri: "https://img.example/" <> show releaseId <> ".jpg" } ]
  , coverImage: Nothing
  , thumb: Nothing
  , videos: [ { uri: "https://www.youtube.com/watch?v=" <> show releaseId, title: artist <> " - Track 1" } ]
  }

threeItems :: Array DiscogsDraftSource
threeItems =
  [ sampleItem 101 9001 "Björk" "Homogenic" "Near Mint (NM or M-)" "80"
  , sampleItem 102 9002 "Aphex Twin (2)" "SAW 85-92" "Mint (M)" "120 x2"
  , sampleItem 103 9003 "Boards Of Canada" "Geogaddi" "Very Good Plus (VG+)" ""
  ]

-- | 1. Two concurrent admin starts produce exactly one running Discogs import.
concurrentStartOnlyOneRun :: EveryOrder
concurrentStartOnlyOneRun = everyOrder do
  world <- newImportWorld { items: threeItems, chunkSize: 2, mode: DiscogsNormal }
  always "at most one active discogs run" do
    runs <- rows world.importRuns
    pure (Array.length (Array.filter (\r -> r.state == ImportRunning) runs) <= 1)
  let services = importServicesOf world
  answers <- parTraverse
    (\_ -> startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" })
    [ 1, 2 ]
  runs <- liftEffect (rows world.importRuns)
  let
    started = Array.filter
      ( case _ of
          Right _ -> true
          _ -> false
      )
      answers
    alreadyRunning = Array.filter (_ == Left ImportAlreadyRunning) answers
  pure
    ( Array.length started == 1
        && Array.length alreadyRunning == 1
        && Array.length runs == 1
    )

-- | 2. Two concurrent cron ticks never double-import or break cursor progression.
concurrentCronTicksSingleRunner :: EveryOrder
concurrentCronTicksSingleRunner = everyOrder do
  world <- newImportWorld { items: threeItems, chunkSize: 2, mode: DiscogsNormal }
  always "at most one active discogs run and all imported items are drafts" do
    runs <- rows world.importRuns
    prods <- rows world.products
    pure
      ( Array.length (Array.filter (\r -> r.state == ImportRunning) runs) <= 1
          && Array.all (\p -> p.status == ProductDraft) prods
      )
  let services = importServicesOf world
  _ <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  -- Two ticks race on chunk 1: one claims lease and imports 2 items, the other sees StepBusy or runs chunk 2.
  _ <- parTraverse (\_ -> stepDiscogsImport services) [ 1, 2 ]
  -- One more tick guarantees completion regardless of interleaving.
  _ <- stepDiscogsImport services
  runs <- liftEffect (rows world.importRuns)
  prods <- liftEffect (rows world.products)
  cats <- liftEffect (rows world.categories)
  let
    finished = case Array.head runs of
      Just r -> r.state == ImportCompleted && r.activeSource == Nothing && r.createdCount == 3 && r.skippedCount == 0
      Nothing -> false
    prices = Array.sort (map (\p -> p.price) prods)
    stocks = Array.sort (map _.stock prods)
  pure
    ( finished
        && Array.length prods == 3
        && Array.length cats == 2 -- Electronic + IDM deduplicated across 3 products
        && prices == [ Money 0, Money 7999, Money 11999 ]
        && stocks == [ 1, 1, 2 ]
    )

-- | 3. A chunk runner that crashes anywhere or loses a DB answer still recovers after lease
-- |    expiry and imports every item exactly once.
crashAndLostAnswerResumeCompletes :: EveryOrder
crashAndLostAnswerResumeCompletes = everyOrder do
  world <- newImportWorld { items: Array.take 2 threeItems, chunkSize: 1, mode: DiscogsNormal }
  always "never duplicates discogs instances" do
    prods <- rows world.products
    let insts = Array.mapMaybe _.discogsInstanceId prods
    pure (Array.length insts == Array.length (Array.nub insts))
  let
    lossyServices = importServicesWithLostDbAnswers world
    cleanServices = importServicesOf world
  _ <- startDiscogsImport cleanServices { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  worker <- newProcess "worker"
  start worker "step-import" (void (attempt (stepDiscogsImport lossyServices)))
  crash worker
  untilQuiet
  -- Advance past the 5-minute lease so any mid-chunk crash can be reclaimed cleanly.
  liftEffect $ advanceImportClock world (Time.minutes 6.0)
  _ <- stepDiscogsImport cleanServices
  _ <- stepDiscogsImport cleanServices
  _ <- stepDiscogsImport cleanServices
  runs <- liftEffect (rows world.importRuns)
  prods <- liftEffect (rows world.products)
  pure
    ( Array.length prods == 2
        && case Array.head runs of
          Just r -> r.state == ImportCompleted && r.activeSource == Nothing
          Nothing -> false
    )

-- | 9. A hung worker whose lease expired cannot overwrite a newer worker's cursor or commit
-- |    after losing its lease.
staleWorkerLeaseFenced :: EveryOrder
staleWorkerLeaseFenced = everyOrder do
  world <- newImportWorld { items: Array.take 2 threeItems, chunkSize: 1, mode: DiscogsNormal }
  always "at most one active discogs run and zero duplicate instances" do
    runs <- rows world.importRuns
    prods <- rows world.products
    let insts = Array.mapMaybe _.discogsInstanceId prods
    pure
      ( Array.length (Array.filter (\r -> r.state == ImportRunning) runs) <= 1
          && Array.length insts == Array.length (Array.nub insts)
      )
  let services = importServicesOf world
  _ <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  -- Worker A starts chunk 1 while concurrently clock passes lease expiry and Worker B takes over.
  workerA <- forkAff (stepDiscogsImport services)
  workerB <- forkAff do
    liftEffect $ advanceImportClock world (Time.minutes 6.0)
    _ <- stepDiscogsImport services
    stepDiscogsImport services
  _ <- joinFiber workerA
  _ <- joinFiber workerB
  _ <- stepDiscogsImport services
  runs <- liftEffect (rows world.importRuns)
  prods <- liftEffect (rows world.products)
  pure
    ( Array.length prods == 2
        && case Array.head runs of
          Just r -> r.state == ImportCompleted && r.activeSource == Nothing
          Nothing -> false
    )

-- | 4. Importing the same folder again changes nothing — even after an admin edits a draft,
-- |    publishes one to active, or archives one.
reimportChangesNothing :: EveryOrder
reimportChangesNothing = everyOrder do
  world <- newImportWorld { items: threeItems, chunkSize: 2, mode: DiscogsNormal }
  let services = importServicesOf world
  -- First import
  _ <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  _ <- stepDiscogsImport services
  _ <- stepDiscogsImport services
  -- Admin edits title & price on instance 9001, publishes 9002 to active, archives 9003
  _ <- batch world.db "admin-edits" ado
    _ <- update world.products (\p -> p.discogsInstanceId == Just 9001) (\p -> p { title = "Edited Homogenic", price = Money 9900 })
    _ <- update world.products (\p -> p.discogsInstanceId == Just 9002) (\p -> p { status = ProductActive })
    _ <- update world.products (\p -> p.discogsInstanceId == Just 9003) (\p -> p { status = ProductArchived })
    in unit
  prodsBefore <- liftEffect (rows world.products)
  catsBefore <- liftEffect (rows world.categories)
  linksBefore <- liftEffect (rows world.productCategories)
  -- Second full import of the same folder
  start2 <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  s1 <- stepDiscogsImport services
  s2 <- stepDiscogsImport services
  prodsAfter <- liftEffect (rows world.products)
  catsAfter <- liftEffect (rows world.categories)
  linksAfter <- liftEffect (rows world.productCategories)
  let
    allSkipped = case s1, s2 of
      StepProgressed r1, StepProgressed r2 ->
        r1.chunkCreated == 0
          && r2.chunkCreated == 0
          && r2.run.state == ImportCompleted
          && r2.run.createdCount == 0
          && r2.run.skippedCount == 3
      _, _ -> false
  pure
    ( ( case start2 of
          Right _ -> true
          Left _ -> false
      )
        && allSkipped
        && prodsAfter == prodsBefore
        && catsAfter == catsBefore
        && linksAfter == linksBefore
    )

-- | 5. Two separate Discogs instances of the same release (e.g. NM vs VG+) import as two
-- |    drafts with non-colliding slugs, and re-importing skips both.
sameReleaseDifferentInstancesNonColliding :: EveryOrder
sameReleaseDifferentInstancesNonColliding = everyOrder do
  let
    twoCopies =
      [ sampleItem 555 8001 "Björk" "Homogenic" "Near Mint (NM or M-)" "100"
      , sampleItem 555 8002 "Björk" "Homogenic" "Very Good Plus (VG+)" "60 x2"
      ]
  world <- newImportWorld { items: twoCopies, chunkSize: 10, mode: DiscogsNormal }
  let services = importServicesOf world
  _ <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  _ <- stepDiscogsImport services
  prods <- liftEffect (rows world.products)
  let
    slugs = Array.sort (map _.slug prods)
    prices = Array.sort (map _.price prods)
    stocks = Array.sort (map _.stock prods)
  -- Re-import changes nothing
  _ <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  re <- stepDiscogsImport services
  prodsAfter <- liftEffect (rows world.products)
  pure
    ( slugs == [ "bjork-homogenic", "bjork-homogenic-555" ]
        && prices == [ Money 5999, Money 9999 ]
        && stocks == [ 1, 2 ]
        && prodsAfter == prods
        && case re of
          StepProgressed r -> r.chunkCreated == 0 && r.chunkSkipped == 2
          _ -> false
    )

-- | 6. Rate-limit pause keeps the run active with saved cursor and releases its lease so the
-- |    next tick finishes all remaining items.
rateLimitPauseResumesCleanly :: EveryOrder
rateLimitPauseResumesCleanly = everyOrder do
  world <- newImportWorld
    { items: Array.take 2 threeItems
    , chunkSize: 1
    , mode: DiscogsPauseOnceAt { atIndex: 1, triggered: false, reason: "429 rate limited" }
    }
  let services = importServicesOf world
  _ <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  t1 <- stepDiscogsImport services -- imports item 0, pauses with cursor "1"
  t2 <- stepDiscogsImport services -- hits 429 at index 1, saves error, releases lease!
  t3 <- stepDiscogsImport services -- resumes at index 1, imports item 1, completes!
  prods <- liftEffect (rows world.products)
  pure case t1, t2, t3 of
    StepProgressed r1, StepProgressed r2, StepProgressed r3 ->
      r1.chunkCreated == 1
        && r2.chunkCreated == 0
        && r2.run.state == ImportRunning
        && r2.run.leaseToken == Nothing
        && r2.outcome == FetchPausedRetryable "429 rate limited"
        && r3.chunkCreated == 1
        && r3.run.state == ImportCompleted
        && Array.length prods == 2
    _, _, _ -> false

-- | 7. A fatal Discogs error fails the run and releases `active_source` while preserving prior
-- |    drafts; admin cancel also releases the lock cleanly.
fatalErrorReleasesLockAndKeepsPriorDrafts :: EveryOrder
fatalErrorReleasesLockAndKeepsPriorDrafts = everyOrder do
  world <- newImportWorld
    { items: Array.take 2 threeItems
    , chunkSize: 1
    , mode: DiscogsFatalAt { atIndex: 1, reason: "401 unauthorized" }
    }
  let services = importServicesOf world
  _ <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  _ <- stepDiscogsImport services -- item 0 saved
  t2 <- stepDiscogsImport services -- fatal error on item 1 -> failed + active_source cleared
  -- Starting a fresh run now succeeds (lock was released), and admin cancel releases it too.
  fresh <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  cancelled <- case fresh of
    Right run -> cancelDiscogsImport services { runId: run.id, reason: "Stop test" }
    Left _ -> pure Nothing
  prods <- liftEffect (rows world.products)
  pure
    ( Array.length prods == 1
        && case t2 of
          StepProgressed r ->
            r.run.state == ImportFailed && r.outcome == FetchFatalError "401 unauthorized"
          _ -> false
        && case cancelled of
          Just r -> r.state == ImportFailed && r.lastError == "Stop test"
          Nothing -> false
    )

-- | 8. Publishing blocks unpriced (0.00 GEL) Discogs drafts and succeeds for priced drafts,
-- |    invalidating cache tags once.
publishRequiresPositivePriceAndInvalidatesCache :: EveryOrder
publishRequiresPositivePriceAndInvalidatesCache = everyOrder do
  world <- newImportWorld { items: threeItems, chunkSize: 10, mode: DiscogsNormal }
  let services = importServicesOf world
  _ <- startDiscogsImport services { username: "MoreviTBS", folderId: 7, initialCursor: "0" }
  _ <- stepDiscogsImport services
  prods <- liftEffect (rows world.products)
  let
    mUnpriced = Array.find (\p -> p.discogsInstanceId == Just 9003) prods
    mPriced = Array.find (\p -> p.discogsInstanceId == Just 9001) prods
  case mUnpriced, mPriced of
    Just unpriced, Just priced -> do
      rUnpriced <- publishDraftProduct services unpriced.id
      rPriced <- publishDraftProduct services priced.id
      rAgain <- publishDraftProduct services priced.id
      prodsAfter <- liftEffect (rows world.products)
      invalidations <- liftEffect (Ref.read world.cacheInvalidationsRef)
      let
        unpricedStillDraft = Array.any (\p -> p.id == unpriced.id && p.status == ProductDraft) prodsAfter
        pricedNowActive = Array.any (\p -> p.id == priced.id && p.status == ProductActive) prodsAfter
      pure
        ( rUnpriced == Left (PublishDraftInvalid PublishPriceRequired)
            && rPriced == Right unit
            && rAgain == Left (PublishDraftInvalid (PublishNotDraft ProductActive))
            && unpricedStillDraft
            && pricedNowActive
            && invalidations == [ [ priced.id ] ]
        )
    _, _ -> pure false
