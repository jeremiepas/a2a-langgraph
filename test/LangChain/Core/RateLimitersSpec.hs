module LangChain.Core.RateLimitersSpec (spec) where

import Control.Exception (displayException)
import Control.Monad (replicateM)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import LangChain.Core.RateLimiters
  ( MonotonicClock (..)
  , RateLimiter (..)
  , RateLimiterError (..)
  , RateLimiterOptions (..)
  , newInMemoryRateLimiterWith
  )
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldReturn
  , shouldThrow
  )

-- | The tests of the in-memory token bucket.
spec :: Spec
spec = describe "LangChain.Core.RateLimiters" $ do
  it "Two requests per second and a bucket of two: returns false at 0 and 0.2, true with one token at 2.0, true with zero immediately, true with one at 4.1" $ do
    now <- newIORef 0
    limiter <- newInMemoryRateLimiterWith (testClock now) bucketOfTwo
    nonBlockingAcquire limiter `shouldReturn` False
    writeIORef now 0.2
    nonBlockingAcquire limiter `shouldReturn` False
    writeIORef now 2.0
    nonBlockingAcquire limiter `shouldReturn` True
    nonBlockingAcquire limiter `shouldReturn` True
    nonBlockingAcquire limiter `shouldReturn` False
    writeIORef now 4.1
    nonBlockingAcquire limiter `shouldReturn` True
    nonBlockingAcquire limiter `shouldReturn` True
    nonBlockingAcquire limiter `shouldReturn` False

  it "The bucket is capped: leaves 199 tokens at 100 seconds and 499 at 10100 seconds" $ do
    now <- newIORef 0
    limiter <- newInMemoryRateLimiterWith (testClock now) bucketOfFiveHundred
    nonBlockingAcquire limiter `shouldReturn` False
    writeIORef now 100
    nonBlockingAcquire limiter `shouldReturn` True
    replicateM 199 (nonBlockingAcquire limiter)
      `shouldReturn` replicate 199 True
    nonBlockingAcquire limiter `shouldReturn` False
    writeIORef now 10100
    nonBlockingAcquire limiter `shouldReturn` True
    replicateM 499 (nonBlockingAcquire limiter)
      `shouldReturn` replicate 499 True
    nonBlockingAcquire limiter `shouldReturn` False

  it "sleeps the check interval in a blocking acquire and succeeds when the bucket refills" $ do
    now <- newIORef 0
    sleeps <- newIORef []
    let clock =
          MonotonicClock
            { monotonicNow = readIORef now
            , monotonicSleep =
                \seconds -> do
                  modifyIORef' now (+ seconds)
                  modifyIORef' sleeps (++ [seconds])
            }
    limiter <- newInMemoryRateLimiterWith clock bucketOfTwo
    rateLimiterAcquire limiter True `shouldReturn` True
    readIORef sleeps
      `shouldReturn` replicate 5 (rateCheckEveryNSeconds bucketOfTwo)
    nonBlockingAcquire limiter `shouldReturn` False

  it "fails with max_bucket_size must be at least 1 below one token" $ do
    now <- newIORef 0
    newInMemoryRateLimiterWith
      (testClock now)
      bucketOfTwo {rateMaxBucketSize = 0}
      `shouldThrow` ( \failure ->
                        displayException (failure :: RateLimiterError)
                          == "max_bucket_size must be at least 1"
                    )
    newInMemoryRateLimiterWith
      (testClock now)
      bucketOfTwo {rateMaxBucketSize = 0.5}
      `shouldThrow` ( \failure ->
                        displayException (failure :: RateLimiterError)
                          == "max_bucket_size must be at least 1"
                    )

-- | Take a token without blocking.
nonBlockingAcquire :: RateLimiter -> IO Bool
nonBlockingAcquire limiter = rateLimiterAcquire limiter False

-- | A clock that only moves when the test writes its reference.
testClock :: IORef Double -> MonotonicClock
testClock now =
  MonotonicClock
    { monotonicNow = readIORef now
    , monotonicSleep = \_ -> pure ()
    }

-- | Two requests per second with a bucket of two.
bucketOfTwo :: RateLimiterOptions
bucketOfTwo =
  RateLimiterOptions
    { rateRequestsPerSecond = 2
    , rateCheckEveryNSeconds = 0.1
    , rateMaxBucketSize = 2
    }

-- | Two requests per second with a bucket of five hundred.
bucketOfFiveHundred :: RateLimiterOptions
bucketOfFiveHundred =
  RateLimiterOptions
    { rateRequestsPerSecond = 2
    , rateCheckEveryNSeconds = 0.1
    , rateMaxBucketSize = 500
    }
