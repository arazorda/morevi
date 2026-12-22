-- | Millisecond timestamps and domain duration thresholds.
-- | Timestamps use `Number` (exact integer milliseconds up to 2^53 - 1) because epoch
-- | milliseconds exceed 32-bit `Int`, and bind as SQLite `INTEGER` in `STRICT` tables.
module Morevi.Time
  ( Duration(..)
  , Timestamp(..)
  , addDuration
  , bankCreationGrace
  , bankOrderExpiry
  , bankWaitAlertThreshold
  , elapsed
  , hasElapsed
  , hours
  , isExpired
  , isOutboxClaimExpired
  , isOtpExpired
  , isPastBankWaitAlert
  , isPastStep2Grace
  , milliseconds
  , minutes
  , otpExpiresAt
  , otpExpiry
  , otpMaxAttempts
  , outboxClaimLease
  , outboxLeaseUntil
  , seconds
  , toEpochMs
  , toMilliseconds
  ) where

import Prelude

-- | Unix epoch time in milliseconds.
newtype Timestamp = Timestamp Number

derive newtype instance Eq Timestamp
derive newtype instance Ord Timestamp
derive newtype instance Show Timestamp

-- | Elapsed duration in milliseconds.
newtype Duration = Duration Number

derive newtype instance Eq Duration
derive newtype instance Ord Duration
derive newtype instance Show Duration

toEpochMs :: Timestamp -> Number
toEpochMs (Timestamp ms) = ms

toMilliseconds :: Duration -> Number
toMilliseconds (Duration ms) = ms

milliseconds :: Number -> Duration
milliseconds = Duration

seconds :: Number -> Duration
seconds s = Duration (s * 1000.0)

minutes :: Number -> Duration
minutes m = Duration (m * 60000.0)

hours :: Number -> Duration
hours h = Duration (h * 3600000.0)

addDuration :: Timestamp -> Duration -> Timestamp
addDuration (Timestamp t) (Duration d) = Timestamp (t + d)

-- | Elapsed time from `earlier` to `later`.
elapsed :: Timestamp -> Timestamp -> Duration
elapsed (Timestamp earlier) (Timestamp later) = Duration (later - earlier)

hasElapsed :: { since :: Timestamp, now :: Timestamp, duration :: Duration } -> Boolean
hasElapsed { since, now, duration } = now >= addDuration since duration

isExpired :: { expiresAt :: Timestamp, now :: Timestamp } -> Boolean
isExpired { expiresAt, now } = now >= expiresAt

-- | Step-2 grace window (1 minute): the background job waits this long before retrying
-- | bank order creation so it never races with a live checkout using the same key.
bankCreationGrace :: Duration
bankCreationGrace = minutes 1.0

-- | Default Bank of Georgia order expiry (15 minutes).
bankOrderExpiry :: Duration
bankOrderExpiry = minutes 15.0

-- | Alert threshold (1 hour) for an unpaid order still waiting on the bank.
bankWaitAlertThreshold :: Duration
bankWaitAlertThreshold = hours 1.0

-- | Login code validity window (10 minutes).
otpExpiry :: Duration
otpExpiry = minutes 10.0

-- | Maximum verification tries for a single login code.
otpMaxAttempts :: Int
otpMaxAttempts = 5

-- | Outbox claim lease (5 minutes) while a worker attempts email delivery.
outboxClaimLease :: Duration
outboxClaimLease = minutes 5.0

isPastStep2Grace :: { createdAt :: Timestamp, now :: Timestamp } -> Boolean
isPastStep2Grace { createdAt, now } =
  hasElapsed { since: createdAt, now, duration: bankCreationGrace }

isPastBankWaitAlert :: { createdAt :: Timestamp, now :: Timestamp } -> Boolean
isPastBankWaitAlert { createdAt, now } =
  hasElapsed { since: createdAt, now, duration: bankWaitAlertThreshold }

otpExpiresAt :: Timestamp -> Timestamp
otpExpiresAt createdAt = addDuration createdAt otpExpiry

isOtpExpired :: { createdAt :: Timestamp, now :: Timestamp } -> Boolean
isOtpExpired { createdAt, now } =
  hasElapsed { since: createdAt, now, duration: otpExpiry }

outboxLeaseUntil :: Timestamp -> Timestamp
outboxLeaseUntil now = addDuration now outboxClaimLease

isOutboxClaimExpired :: { claimedUntil :: Timestamp, now :: Timestamp } -> Boolean
isOutboxClaimExpired { claimedUntil, now } =
  isExpired { expiresAt: claimedUntil, now }
