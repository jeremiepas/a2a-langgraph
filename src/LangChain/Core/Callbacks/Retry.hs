-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The retry of a call.
--
-- A 'RetrySettings' names the failures to retry, the maximum number of
-- attempts, the exponential-wait switch and the parameters of that wait. The
-- default settings accept every failure and try three times, and the
-- exponential wait is on by default.
--
-- 'retryDelayFor' returns the wait before an attempt: the exponential wait of
-- the call, capped at its maximum, plus a random jitter when one is configured.
-- 'retryDelayForWithDraw' is the test hook of that wait: it takes the random
-- draw of the jitter, so a test can fix it.
-- 'retryCall' runs the action with the attempt number until it succeeds, until
-- the maximum number of attempts is reached, or after a failure the predicate
-- refuses; then the last failure reaches the caller. The action receives the
-- attempt number, counted from one, so it can patch its configuration with the
-- child manager of the attempt and the tag 'retryAttemptTag' names for it.
-- 'retryBatch' retries only the inputs that failed, keeps the outputs of the
-- inputs that already succeeded and rebuilds the result in input order.
--
-- Streaming and transformation are not retried here: a retried stream would
-- replay tokens already delivered.
module LangChain.Core.Callbacks.Retry
  ( ExponentialJitter (..)
  , defaultExponentialJitter
  , RetrySettings (..)
  , defaultRetrySettings
  , retryDelayFor
  , retryDelayForWithDraw
  , retryAttemptTag
  , retryCall
  , retryBatch
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, throwIO, try)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Random (randomRIO)

-- | The parameters of the exponential wait of a retry.
--
-- The wait before attempt @n@, counted from one, is
-- @min jitterMax (jitterInitial * jitterBase ** (n - 1))@, plus a random value
-- between zero and 'jitterAmount' when the settings carry jitter.
data ExponentialJitter = ExponentialJitter
  { jitterInitial :: !Double
  -- ^ The initial wait in seconds; defaults to one.
  , jitterMax :: !Double
  -- ^ The maximum wait in seconds; defaults to the largest representable wait.
  , jitterBase :: !Double
  -- ^ The base of the exponential backoff; defaults to two.
  , jitterAmount :: !Double
  -- ^ The width of the random jitter added to the wait; defaults to one.
  }

-- | The default exponential wait: one second, no effective cap, base two and
-- one second of jitter.
defaultExponentialJitter :: ExponentialJitter
defaultExponentialJitter =
  ExponentialJitter
    { jitterInitial = 1
    , jitterMax = 1.7976931348623157e308
    , jitterBase = 2
    , jitterAmount = 1
    }

-- | The configuration of a retry.
--
-- A maximum of zero means no limit. A failure the predicate refuses is not
-- retried and reaches the caller after the first attempt.
data RetrySettings = RetrySettings
  { retryOnFailure :: SomeException -> Bool
  -- ^ Whether a failure is accepted for another attempt; the default accepts
  -- every failure.
  , retryMaxAttempts :: !Int
  -- ^ The maximum number of attempts; defaults to three, zero means no limit.
  , retryWaitExponential :: !Bool
  -- ^ Whether the wait between attempts is the exponential wait; defaults to
  -- on.
  , retryJitter :: !(Maybe ExponentialJitter)
  -- ^ The exponential wait parameters; 'Nothing' waits without jitter, and
  -- the default carries 'defaultExponentialJitter'.
  }

-- | The default retry settings: every failure is accepted, three attempts are
-- made, the exponential wait is on and carries the default jitter parameters.
defaultRetrySettings :: RetrySettings
defaultRetrySettings =
  RetrySettings
    { retryOnFailure = const True
    , retryMaxAttempts = 3
    , retryWaitExponential = True
    , retryJitter = Just defaultExponentialJitter
    }

-- | The wait in seconds before an attempt.
--
-- The attempt is counted from one. Without the exponential wait the wait is
-- zero. With it, the wait is the initial wait times the base raised to the
-- attempt minus one, capped at the maximum, plus a random value in
-- @[0, jitterAmount)@ when the settings carry jitter.
retryDelayFor :: RetrySettings -> Int -> IO Double
retryDelayFor = retryDelayForWithDraw (\width -> randomRIO (0, width))

-- | The wait in seconds before an attempt with a supplied random draw.
--
-- This is the test hook of 'retryDelayFor': the draw receives the width of
-- the jitter of the settings and returns the jitter to add. 'retryDelayFor'
-- draws a uniform random value in @[0, width)@. The attempt is counted from
-- one, and the draw is called only when the settings carry jitter.
retryDelayForWithDraw :: (Double -> IO Double) -> RetrySettings -> Int -> IO Double
retryDelayForWithDraw drawJitter settings attempt
  | not (retryWaitExponential settings) = pure 0
  | otherwise = do
      let params = fromMaybe defaultExponentialJitter (retryJitter settings)
          exponential =
            jitterInitial params
              * jitterBase params ** fromIntegral (max 0 (attempt - 1))
          capped = min (jitterMax params) exponential
      jitter <- case retryJitter settings of
        Just jitterParams
          | jitterAmount jitterParams > 0 ->
              drawJitter (jitterAmount jitterParams)
        _ -> pure 0
      pure (capped + jitter)

-- | The tag an attempt carries from the second attempt on.
--
-- The first attempt carries no tag; attempt @n@ greater than one carries
-- @retry:attempt:n@.
retryAttemptTag :: Int -> Maybe Text
retryAttemptTag attempt
  | attempt > 1 = Just ("retry:attempt:" <> Text.pack (show attempt))
  | otherwise = Nothing

-- | Retry a call that fails.
--
-- The action receives the attempt number, counted from one. A failure the
-- settings refuse reaches the caller after the first attempt. A failure they
-- accept is retried after 'retryDelayFor' until an attempt succeeds or the
-- maximum number of attempts is reached, and then the last failure reaches the
-- caller. A maximum of zero means no limit.
retryCall :: RetrySettings -> (Int -> IO a) -> IO a
retryCall settings action = go 1
  where
    go attempt = do
      outcome <- try (action attempt)
      case outcome of
        Right result -> pure result
        Left failure
          | retryOnFailure settings failure
          , moreAttempts attempt -> do
              delay <- retryDelayFor settings attempt
              threadDelay (max 0 (round (delay * 1.0e6)))
              go (attempt + 1)
          | otherwise -> throwIO failure

    moreAttempts attempt =
      let maximum' = retryMaxAttempts settings
       in maximum' <= 0 || attempt < maximum'

-- | Retry a batch of calls, retrying only the inputs that failed.
--
-- Every action runs once. An action that succeeds keeps its result and is not
-- run again; an action whose failure the settings accept is retried after
-- 'retryDelayFor' until it succeeds or the maximum number of attempts is
-- reached. A failure the settings refuse is not retried, and when the attempts
-- are exhausted the last failure of each remaining input is put in its
-- position. The results are rebuilt in input order, so a retry keeps the
-- outputs of the inputs that already succeeded in their own place. A maximum of
-- zero means no limit.
retryBatch :: RetrySettings -> [IO a] -> IO [Either SomeException a]
retryBatch settings actions = do
  results <- go 1 (zip [(0 :: Int) ..] actions) Map.empty
  pure (Map.elems results)
  where
    go _ [] results = pure results
    go attempt pending results = do
      outcomes <-
        traverse
          ( \(index, action) -> do
              outcome <- try action
              pure (index, action, outcome)
          )
          pending
      let resolved =
            [ (index, outcome)
            | (index, _action, outcome) <- outcomes
            , successfulOrRefused outcome
            ]
          retryable =
            [ (index, action)
            | (index, action, Left failure) <- outcomes
            , retryOnFailure settings failure
            ]
          failures =
            [ (index, failure)
            | (index, _action, Left failure) <- outcomes
            , retryOnFailure settings failure
            ]
          results' =
            foldr
              (\(index, outcome) acc -> Map.insert index outcome acc)
              results
              resolved
      if null retryable
        then pure results'
        else
          if moreAttempts attempt
            then do
              delay <- retryDelayFor settings attempt
              threadDelay (max 0 (round (delay * 1.0e6)))
              go (attempt + 1) retryable results'
            else
              pure
                ( foldr
                    (\(index, failure) acc -> Map.insert index (Left failure) acc)
                    results'
                    failures
                )

    successfulOrRefused outcome = case outcome of
      Right _ -> True
      Left failure -> not (retryOnFailure settings failure)

    moreAttempts attempt =
      let maximum' = retryMaxAttempts settings
       in maximum' <= 0 || attempt < maximum'
