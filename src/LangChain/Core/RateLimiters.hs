-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The rate limiter of a model call and its in-memory token bucket.
--
-- This module ports @libs/core/langchain_core/rate_limiters.py@ of
-- @langchain-core@ 1.8.6. A 'RateLimiter' is a value whose acquire operation
-- takes a blocking flag and answers whether a token was taken. The in-memory
-- implementation is a token bucket guarded by an 'MVar', so it is safe to use
-- from several threads. The bucket starts empty and only begins counting at
-- the first acquire, so a fresh limiter does not hand out a burst of tokens.
module LangChain.Core.RateLimiters
  ( RateLimiter (..)
  , MonotonicClock (..)
  , systemClock
  , RateLimiterOptions (..)
  , RateLimiterError (..)
  , newInMemoryRateLimiter
  , newInMemoryRateLimiterWith
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (Exception, throwIO)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Clock (getMonotonicTimeNSec)

-- | The rate limiter interface.
--
-- The acquire operation takes a blocking flag: a blocking acquire waits until
-- a token is available, while a non-blocking acquire answers at once. The
-- result is whether a token was taken.
data RateLimiter = RateLimiter
  { rateLimiterAcquire :: Bool -> IO Bool
  -- ^ Try to take one token; wait for one when the flag is 'True'.
  }

-- | The clock a rate limiter reads.
--
-- A clock reports monotonic time in seconds and can sleep for a number of
-- seconds. It is a record so a test can supply a clock that moves only when it
-- is told to, without depending on the wall clock.
data MonotonicClock = MonotonicClock
  { monotonicNow :: IO Double
  -- ^ The current monotonic time in seconds.
  , monotonicSleep :: Double -> IO ()
  -- ^ Sleep for the given number of seconds.
  }

-- | The real monotonic clock.
--
-- It reads 'getMonotonicTimeNSec' and sleeps with 'threadDelay'.
systemClock :: MonotonicClock
systemClock =
  MonotonicClock
    { monotonicNow = (\nanoseconds -> fromIntegral nanoseconds / 1.0e9) <$> getMonotonicTimeNSec
    , monotonicSleep = \seconds -> threadDelay (max 0 (round (seconds * 1.0e6)))
    }

-- | The options of the in-memory rate limiter.
--
-- The bucket adds 'rateRequestsPerSecond' tokens per second, checks again
-- every 'rateCheckEveryNSeconds' during a blocking acquire and never holds
-- more than 'rateMaxBucketSize' tokens.
data RateLimiterOptions = RateLimiterOptions
  { rateRequestsPerSecond :: !Double
  -- ^ The number of tokens added to the bucket per second.
  , rateCheckEveryNSeconds :: !Double
  -- ^ The wait between two attempts of a blocking acquire, in seconds.
  , rateMaxBucketSize :: !Double
  -- ^ The maximum number of tokens in the bucket; at least one.
  }
  deriving stock (Eq, Show)

-- | A configuration failure of the in-memory rate limiter.
data RateLimiterError
  = -- | The bucket size is below one token.
    RateLimiterConfig !Text
  deriving stock (Eq)

-- | Show the Python message of a rate limiter failure.
instance Show RateLimiterError where
  show (RateLimiterConfig message) = Text.unpack message

-- | A rate limiter failure can abort the construction of a limiter.
instance Exception RateLimiterError

-- | The state of the token bucket.
data BucketState = BucketState
  { bucketAvailable :: !Double
  -- ^ The tokens currently in the bucket.
  , bucketLastCheck :: !(Maybe Double)
  -- ^ The last time tokens were added; 'Nothing' before the first acquire.
  }

-- | The state of a fresh bucket: empty, with no last check.
emptyBucketState :: BucketState
emptyBucketState = BucketState 0 Nothing

-- | Create an in-memory rate limiter that reads the real clock.
--
-- It is 'newInMemoryRateLimiterWith' with 'systemClock'.
newInMemoryRateLimiter :: RateLimiterOptions -> IO RateLimiter
newInMemoryRateLimiter = newInMemoryRateLimiterWith systemClock

-- | Create an in-memory rate limiter that reads the given clock.
--
-- A maximum bucket size below one token fails with
-- 'RateLimiterConfig', whose message is
-- @max_bucket_size must be at least 1@. The fresh bucket is empty and does not
-- start counting until the first acquire.
newInMemoryRateLimiterWith :: MonotonicClock -> RateLimiterOptions -> IO RateLimiter
newInMemoryRateLimiterWith clock options = do
  if rateMaxBucketSize options < 1
    then throwIO (RateLimiterConfig "max_bucket_size must be at least 1")
    else pure ()
  state <- newMVar emptyBucketState
  pure
    RateLimiter
      { rateLimiterAcquire = acquireToken clock options state
      }

-- | Acquire one token, waiting for it when the call is blocking.
--
-- A non-blocking acquire attempts the bucket once. A blocking acquire retries
-- after every @check_every_n_seconds@ until a token is taken.
acquireToken :: MonotonicClock -> RateLimiterOptions -> MVar BucketState -> Bool -> IO Bool
acquireToken clock options state blocking
  | not blocking = consumeToken clock options state
  | otherwise = retry
  where
    checkEvery = rateCheckEveryNSeconds options
    retry = do
      taken <- consumeToken clock options state
      if taken
        then pure True
        else do
          monotonicSleep clock checkEvery
          retry

-- | Attempt to consume one token from the bucket.
--
-- The clock is read inside the lock, so concurrent acquires see the bucket in
-- one order. The first call seeds the last check with the current time and
-- does not add tokens, which keeps a fresh limiter empty.
consumeToken :: MonotonicClock -> RateLimiterOptions -> MVar BucketState -> IO Bool
consumeToken clock options state =
  modifyMVar state $ \current -> do
    now <- monotonicNow clock
    let (available, lastCheck) = refill options now current
        taken = available >= 1
        remaining = if taken then available - 1 else available
    pure (BucketState remaining lastCheck, taken)

-- | Add the tokens earned since the last check and cap the bucket.
--
-- Tokens are added only when the elapsed time would add at least one, as the
-- Python implementation does. The last check moves to the current time when
-- tokens were added and stays put otherwise.
refill :: RateLimiterOptions -> Double -> BucketState -> (Double, Maybe Double)
refill options now current = case bucketLastCheck current of
  Nothing ->
    (min (bucketAvailable current) maximumSize, Just now)
  Just lastCheck ->
    let elapsed = now - lastCheck
        added = elapsed * rateRequestsPerSecond options
        available =
          if added >= 1
            then bucketAvailable current + added
            else bucketAvailable current
     in ( min available maximumSize
        , if added >= 1 then Just now else Just lastCheck
        )
  where
    maximumSize = rateMaxBucketSize options
