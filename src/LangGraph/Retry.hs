-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The retry policy of the graph and its defaults.
--
-- The module classifies the failures of a node and provides the default
-- predicate that decides which failures are retried, mirroring the Python
-- @default_retry_on@.
module LangGraph.Retry
  ( -- * Failure classes
    FailureClass (..)
  , -- * Failures
    NodeFailure (..)
  , -- * Exception types
    NodeConnectionError (..)
  , NodeHttpError (..)
  , NodeProgrammingError (..)
  , ProgrammingErrorKind (..)
  , -- * Classification
    classifyFailure
  , defaultRetryOn
  , retryOnForClass
  , retryOnForClasses
  , -- * Policies
    defaultRetryPolicy
  , -- * Retries
    RetryHooks (..)
  , runWithRetry
  , -- * Timeout
    resolveTimeout
  , -- * Delay
    retryDelay
  , retryDelayWithDraw
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, SomeException, catch, fromException, throw)
import qualified Data.Text as T
import Data.Text (Text)
import Data.Time.Clock (nominalDiffTimeToSeconds)
import LangGraph.Types (RetryPolicy (..), TimeoutPolicy (..))
import System.Random (randomRIO)

-- | The class of a node failure.
--
-- A failure is either transient, likely to succeed on retry, a programming
-- error, not likely to succeed on retry, or of an unknown class, retried by the
-- default retry policy.
data FailureClass
  = -- | A transient failure: a connection error or an HTTP 5xx response,
    --   likely to succeed on retry.
    FailureTransient
  | -- | A programming failure: an HTTP non-5xx response or a programming
    --   error, not likely to succeed on retry.
    FailureProgramming
  | -- | A failure of an unknown class, retried by the default retry policy.
    FailureUnknown
  deriving stock (Eq, Ord, Show)

-- | The failure of a node: its class and the message of the failure.
data NodeFailure = NodeFailure
  { -- | The class of the failure.
    nodeFailureClass :: FailureClass
  , -- | The message of the failure.
    nodeFailureMessage :: Text
  }
  deriving stock (Eq, Show)

-- | The kind of a programming failure.
--
-- The kinds mirror the programming exceptions of the Python source, in which
-- @StopIteration@ and @StopAsyncIteration@ are merged into 'Iteration'.
data ProgrammingErrorKind
  = -- | An invalid argument was passed (Python 'ValueError').
    InvalidArgument
  | -- | An object of the wrong type was used (Python 'TypeError').
    Type
  | -- | An arithmetic operation failed (Python 'ArithmeticError').
    Arithmetic
  | -- | An import failed (Python 'ImportError').
    Import
  | -- | A lookup failed, e.g. a key or an index was missing (Python 'LookupError').
    Lookup
  | -- | A name was not defined (Python 'NameError').
    Name
  | -- | The source had a syntax error (Python 'SyntaxError').
    Syntax
  | -- | A general runtime error (Python 'RuntimeError').
    Runtime
  | -- | A reference was invalid, e.g. a weak reference (Python 'ReferenceError').
    Reference
  | -- | An iteration was exhausted (Python 'StopIteration' and
    --   'StopAsyncIteration').
    Iteration
  | -- | An operating system error (Python 'OSError').
    OperatingSystem
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | A connection error raised by a node.
data NodeConnectionError = NodeConnectionError !Text
  deriving stock (Eq, Show)

-- | A node failed to connect, with a message.
instance Exception NodeConnectionError

-- | An HTTP error raised by a node, with the status code and a message.
data NodeHttpError = NodeHttpError !Int !Text
  deriving stock (Eq, Show)

-- | A node failed with an HTTP response, with the status code and a message.
instance Exception NodeHttpError

-- | A programming error raised by a node, with the kind of error and a message.
data NodeProgrammingError = NodeProgrammingError !ProgrammingErrorKind !Text
  deriving stock (Eq, Show)

-- | A node failed with a programming error, with the kind of error and a message.
instance Exception NodeProgrammingError

-- | Classify the failure of a node into one of the 'FailureClass'es.
--
-- A connection error is 'FailureTransient'; an HTTP error is 'FailureTransient'
-- when its status code is 5xx and 'FailureProgramming' otherwise; a programming
-- error is 'FailureProgramming'; any other failure is 'FailureUnknown'. The
-- message of the failure is always the 'show' of the exception.
classifyFailure :: SomeException -> NodeFailure
classifyFailure someException =
  let message = T.pack (show someException)
  in case fromException someException :: Maybe NodeConnectionError of
    Just _ -> NodeFailure FailureTransient message
    Nothing ->
      case fromException someException :: Maybe NodeHttpError of
        Just (NodeHttpError status _)
          | 500 <= status && status < 600 -> NodeFailure FailureTransient message
          | otherwise                     -> NodeFailure FailureProgramming message
        Nothing ->
          case fromException someException :: Maybe NodeProgrammingError of
            Just _ -> NodeFailure FailureProgramming message
            Nothing -> NodeFailure FailureUnknown message

-- | Whether the default retry policy retries the failure.
--
-- The default policy retries every failure except the programming failures,
-- matching the Python source.
defaultRetryOn :: SomeException -> Bool
defaultRetryOn someException =
  nodeFailureClass (classifyFailure someException) /= FailureProgramming

-- | The retry decision for a list of failure classes.
--
-- A failure is retried when its class, as given by 'classifyFailure', is in
-- the list; an empty list retries nothing. This is the class-list form of the
-- Python @retry_on@, converted to a predicate.
retryOnForClasses :: [FailureClass] -> SomeException -> Bool
retryOnForClasses classes someException =
  nodeFailureClass (classifyFailure someException) `elem` classes

-- | The retry decision for a single failure class.
--
-- A failure is retried when its class, as given by 'classifyFailure', is the
-- class. This is the single-class form of the Python @retry_on@, converted to
-- a predicate.
retryOnForClass :: FailureClass -> SomeException -> Bool
retryOnForClass failureClass = retryOnForClasses [failureClass]

-- | The default retry policy.
--
-- The initial interval is 0.5 seconds, the back-off factor is 2.0, the
-- maximum interval is 128 seconds, the maximum number of attempts is 3
-- including the first, the jitter is enabled and the retry decision is
-- 'defaultRetryOn', matching the Python source.
defaultRetryPolicy :: RetryPolicy
defaultRetryPolicy = RetryPolicy
  { retryInitialInterval = 0.5
  , retryBackoffFactor = 2.0
  , retryMaxInterval = 128.0
  , retryMaxAttempts = 3
  , retryJitter = True
  , retryOn = defaultRetryOn
  }

-- | The delay in seconds before the next attempt of a retry.
--
-- The attempt is counted from one: after a failed attempt number @n@, the
-- delay before the next attempt is the smaller of the maximum interval and
-- the initial interval times the back-off factor raised to the power of
-- @n - 1@, plus a random value in @[0, 1)@ seconds when the policy enables
-- the jitter, matching the Python source.
retryDelay :: RetryPolicy -> Int -> IO Double
retryDelay = retryDelayWithDraw (\width -> randomRIO (0, width))

-- | The delay in seconds before the next attempt of a retry with a supplied
-- random draw.
--
-- This is the test hook of 'retryDelay': the draw receives the width of the
-- jitter and returns the jitter to add. 'retryDelay' draws a uniform random
-- value in @[0, width)@ seconds. The attempt is counted from one, and the
-- draw is called only when the policy enables the jitter.
retryDelayWithDraw
  :: (Double -> IO Double) -> RetryPolicy -> Int -> IO Double
retryDelayWithDraw drawJitter policy attempt = do
  let initial = realToFrac (nominalDiffTimeToSeconds (retryInitialInterval policy))
      delay =
        min
          (realToFrac (nominalDiffTimeToSeconds (retryMaxInterval policy)))
          (initial * retryBackoffFactor policy ** fromIntegral (max 0 (attempt - 1)))
  jitter <-
    case retryJitter policy of
      True -> drawJitter 1.0
      False -> pure 0.0
  pure (delay + jitter)

-- | The hooks that 'runWithRetry' runs around each attempt of a node.
--
-- 'retryBeforeAttempt' records the attempt number, counted from one, before
-- each attempt; 'retryClearWrites' clears the writes left by the previous
-- failed attempt before each attempt; 'retryBeforeRetry' marks the task as
-- resuming and resets the interrupt counter before each retry, so the node's
-- interrupt calls count from the first again.
data RetryHooks = RetryHooks
  { -- | Record the attempt number, counted from one, before each attempt.
    retryBeforeAttempt :: Int -> IO ()
  , -- | Mark the task as resuming and reset the interrupt counter before each
    --   retry.
    retryBeforeRetry :: IO ()
  , -- | Clear the writes left by the previous failed attempt before each
    --   attempt.
    retryClearWrites :: IO ()
  }

-- | Run a node with retry policies, applying the hooks around each attempt.
--
-- Before each attempt, the attempt number is recorded from one through
-- 'retryBeforeAttempt' and the writes left by the previous failed attempt are
-- cleared through 'retryClearWrites'. On a failure, the first policy in the
-- list whose retry decision accepts it drives the retry: the delay computed by
-- 'retryDelay' for the failed attempt under that policy is slept, then the
-- task is marked as resuming and its interrupt counter is reset through
-- 'retryBeforeRetry' before the next attempt. The last failure is rethrown
-- when no policy accepts it or when the attempt count reaches the accepting
-- policy's maximum, which includes the first attempt; an empty list of
-- policies never retries.
--
-- The task runner calls this function once per task, with the task's own
-- policies and with hooks that clear the task's writes, mark it as resuming and
-- reset its interrupt counters (the scratchpad's and the answer slot of the
-- task's interrupt context), so a retry of one task never affects the other
-- tasks of the same step and only the writes of the successful attempt are
-- committed.
runWithRetry :: RetryHooks -> [RetryPolicy] -> IO a -> IO a
runWithRetry hooks policies attempt = go 1
  where
    go n = do
      retryBeforeAttempt hooks n
      retryClearWrites hooks
      catch attempt
        ( \exc ->
          case matchingPolicy policies exc of
            Nothing -> throw exc
            Just policy
              | n >= retryMaxAttempts policy -> throw exc
              | otherwise -> do
                delay <- retryDelay policy n
                threadDelay (max 0 (round (delay * 1.0e6)))
                retryBeforeRetry hooks
                go (n + 1) )

-- | The first retry policy that accepts the failure, if any.
--
-- When several policies are supplied, the first policy whose 'retryOn'
-- predicate returns 'True' for the failure is the one that drives the retry,
-- with its maximum attempt count, initial interval, back-off factor, maximum
-- interval and jitter. 'Nothing' when no policy accepts the failure.
matchingPolicy :: [RetryPolicy] -> SomeException -> Maybe RetryPolicy
matchingPolicy policies exc =
  case policies of
    [] -> Nothing
    policy : rest
      | retryOn policy exc -> Just policy
      | otherwise          -> matchingPolicy rest exc

-- | The timeout policy of a node attempt when a send carries one.
--
-- A send with a timeout policy overrides the node's timeout policy; a send
-- without a timeout keeps the node's timeout policy, matching the Python
-- source.
resolveTimeout :: Maybe TimeoutPolicy -> Maybe TimeoutPolicy -> Maybe TimeoutPolicy
resolveTimeout sendTimeout nodeTimeout = case sendTimeout of
  Just policy -> Just policy
  Nothing -> nodeTimeout
