-- | Tests for the retry layer, wrapping the callback retry configuration: a
-- matching failure is retried up to the maximum and then raised, an unmatched
-- failure is raised after one call, an attempt after the first carries the tag
-- @retry:attempt:<n>@, and a batch retries only the failing inputs and keeps
-- their positions.
module LangChain.Core.Runnables.RetrySpec (spec) where

import Control.Exception (SomeException, fromException)
import Data.Aeson (Value (..))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Runnables.Base
  ( BatchMode (..)
  , BatchResult (..)
  , Runnable (..)
  , batchResults
  , invoke
  )
import LangChain.Core.Runnables.Callbacks (CallbackHandler)
import LangChain.Core.Runnables.Config
  ( Error (..)
  , RunnableConfig (..)
  , defaultRunnableConfig
  )
import LangChain.Core.Runnables.Retry
  ( RetrySettings (..)
  , defaultRetrySettings
  , withRetry
  )
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The configuration the tests invoke with: no callbacks, no tags.
emptyConfig :: RunnableConfig CallbackHandler
emptyConfig = defaultRunnableConfig

-- | Whether a failure is a runnable error whose message names a 'ValueError',
-- the only failure type the scenarios retry.
isValueError :: SomeException -> Bool
isValueError failure = case fromException failure of
  Just (Error message) -> "ValueError" `Text.isPrefixOf` message
  Nothing -> False

-- | Settings that retry only a 'ValueError', with the given maximum of
-- attempts and no wait between attempts.
valueErrorOnly :: Int -> RetrySettings
valueErrorOnly attempts =
  defaultRetrySettings
    { retryOnFailure = isValueError
    , retryMaxAttempts = attempts
    , retryWaitExponential = False
    }

-- | One call of a step: the tags of its configuration are recorded, then the
-- step fails with the message while fewer than the given number of calls were
-- recorded before, and returns its input afterwards. A negative number of
-- failures fails forever. The recording depends on the configuration and the
-- input, so every call runs it again.
recordingStep :: IORef [[Text]] -> Int -> Text -> Value -> RunnableConfig CallbackHandler -> Either Error Value
recordingStep calls failures message input config = unsafePerformIO $ do
  before <- length <$> readIORef calls
  modifyIORef' calls (tags config :)
  pure $
    if failures < 0 || before < failures
      then Left (Error message)
      else Right input
{-# NOINLINE recordingStep #-}

-- | A runnable over 'recordingStep'.
recordingRunnable :: IORef [[Text]] -> Int -> Text -> Runnable Value Value CallbackHandler
recordingRunnable calls failures message =
  Runnable
    { run = Nothing
    , step = recordingStep calls failures message
    , stream = Nothing
    , customBatch = Nothing
    }

-- | The step of the batch scenario: it records the input it is called with and
-- fails the first call on the input @2@ with a 'ValueError'; every other call
-- returns the input.
flakyOnTwo :: IORef [Value] -> Value -> RunnableConfig CallbackHandler -> Either Error Value
flakyOnTwo calls input config = unsafePerformIO $ do
  seen <- readIORef calls
  modifyIORef' calls (input :)
  pure $
    if input == Number 2 && notElem (Number 2) seen && null (tags config)
      then Left (Error "ValueError: first call on 2")
      else Right input
{-# NOINLINE flakyOnTwo #-}

-- | The tests of the retry layer.
spec :: Spec
spec = describe "the retry of a value runnable" $ do
  describe "withRetry" $ do
    it "retries a matching ValueError twice and then raises it" $ do
      calls <- newIORef []
      let retried = withRetry (valueErrorOnly 2) (recordingRunnable calls (-1) "ValueError: always")
      invoke retried emptyConfig (String "x") `shouldBe` Left (Error "ValueError: always")
      length <$> readIORef calls >>= (`shouldBe` 2)

    it "does not retry a RuntimeError under a ValueError-only setting" $ do
      calls <- newIORef []
      let retried = withRetry (valueErrorOnly 2) (recordingRunnable calls (-1) "RuntimeError: once")
      invoke retried emptyConfig (String "x") `shouldBe` Left (Error "RuntimeError: once")
      length <$> readIORef calls >>= (`shouldBe` 1)

    it "tags the second attempt retry:attempt:2" $ do
      calls <- newIORef []
      let retried = withRetry (valueErrorOnly 3) (recordingRunnable calls (-1) "ValueError: always")
      invoke retried emptyConfig (String "x") `shouldBe` Left (Error "ValueError: always")
      reverse <$> readIORef calls >>= (`shouldBe` [[], ["retry:attempt:2"], ["retry:attempt:3"]])

    it "returns the output of the attempt that succeeds" $ do
      calls <- newIORef []
      let retried = withRetry (valueErrorOnly 3) (recordingRunnable calls 2 "ValueError: twice")
      invoke retried emptyConfig (String "ok") `shouldBe` Right (String "ok")
      length <$> readIORef calls >>= (`shouldBe` 3)

  describe "the batch" $ do
    it "retries only the failing inputs and keeps their positions" $ do
      calls <- newIORef []
      let flaky =
            Runnable
              { run = Nothing
              , step = flakyOnTwo calls
              , stream = Nothing
              , customBatch = Nothing
              }
          retried = withRetry (valueErrorOnly 3) flaky
      results <- batchResults retried emptyConfig ReturnErrors [Number 1, Number 2, Number 3]
      results `shouldBe` [BatchOk (Number 1), BatchOk (Number 2), BatchOk (Number 3)]
      seen <- readIORef calls
      (length (filter (== Number 2) seen), length (filter (== Number 1) seen)) `shouldBe` (2, 1)

    it "keeps an exhausted failure in its position when it returns errors" $ do
      calls <- newIORef []
      let retried = withRetry (valueErrorOnly 2) (recordingRunnable calls (-1) "ValueError: always")
      results <- batchResults retried emptyConfig ReturnErrors [String "a"]
      results `shouldBe` [BatchFailed (Error "ValueError: always")]
      length <$> readIORef calls >>= (`shouldBe` 2)
