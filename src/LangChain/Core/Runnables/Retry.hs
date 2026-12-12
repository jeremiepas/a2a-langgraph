-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.

-- | The retry of a runnable, following @RunnableRetry@ of
-- @langchain_core/runnables/retry.py@.
--
-- 'withRetry' wraps a runnable so a failing call is tried again under the
-- @RetrySettings@ of the callbacks change: the failures to retry, the maximum
-- number of attempts and the exponential wait between attempts. A failure the
-- settings refuse is raised after the first attempt. The invoke runs every
-- attempt inside one chain run with 'retryCall'; the batch retries only the
-- inputs that failed with 'retryBatch' and keeps the position of each input.
-- From the second attempt on, the configuration of an attempt carries the tag
-- @retry:attempt:<n>@ ('retryAttemptConfig'), both in its tags and in the child
-- manager of its callbacks.
--
-- Streaming is not retried: a retried stream would replay chunks already
-- delivered, so the wrapper keeps the default stream of one chunk.
module LangChain.Core.Runnables.Retry
  ( withRetry
  , retryAttemptConfig
  , RetrySettings (..)
  , defaultRetrySettings
  ) where

import Control.Exception (SomeException, fromException, throwIO, try)
import Data.Aeson (ToJSON, toJSON)
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.Text as Text
import LangChain.Core.Callbacks.Retry
  ( RetrySettings (..)
  , defaultRetrySettings
  , retryAttemptTag
  , retryBatch
  , retryCall
  )
import LangChain.Core.Runnables.Base
  ( BatchMode (..)
  , BatchResult (..)
  , Runnable (..)
  , invoke
  , withChainRun
  )
import LangChain.Core.Runnables.Callbacks
  ( CallbackHandler
  , CallbackManager (..)
  , RunManager
  , childManager
  )
import LangChain.Core.Runnables.Config (Error (..), RunnableConfig (..))
import System.IO.Unsafe (unsafePerformIO)

-- | Wrap a runnable so a failing call is retried.
--
-- The invoke starts one chain run named @RunnableRetry@ and runs the wrapped
-- runnable with 'retryCall': each attempt gets the configuration of
-- 'retryAttemptConfig', a failure the settings accept is tried again after the
-- wait of the settings until the maximum number of attempts is reached, and
-- the last failure is returned. A failure the settings refuse is returned after
-- the first attempt. The batch retries only the inputs that failed, with
-- 'retryBatch', and keeps each output in the position of its input; with
-- 'RaiseOnError' the first failure in the order of the batch is raised, with
-- 'ReturnErrors' each exhausted failure stays in its position.
withRetry ::
  (ToJSON i, ToJSON o) =>
  RetrySettings ->
  Runnable i o CallbackHandler ->
  Runnable i o CallbackHandler
withRetry settings inner =
  Runnable
    { run = run inner
    , step = \input config ->
        unsafePerformIO $ do
          outcome <-
            try
              ( withChainRun config "RunnableRetry" (toJSON input) Nothing
                  (\manager childConfig ->
                     retryCall settings
                       (\attempt ->
                          either throwIO pure
                            (invoke inner (retryAttemptConfig manager childConfig attempt) input)))
              )
          pure (either (Left . toError) Right outcome)
    , stream = Nothing
    , customBatch = Just (retryBatchResults settings inner)
    }

-- | The configuration of one attempt of a retry.
--
-- The first attempt runs with the configuration of the retry run unchanged.
-- Attempt @n@ greater than one carries the tag @retry:attempt:n@: the tag is
-- appended to the tags of the configuration, and the callbacks are replaced by
-- the child manager of the retry run with that tag.
retryAttemptConfig ::
  RunManager ->
  RunnableConfig CallbackHandler ->
  Int ->
  RunnableConfig CallbackHandler
retryAttemptConfig manager config attempt = case retryAttemptTag attempt of
  Nothing -> config
  Just tag ->
    config
      { tags = tags config ++ [tag]
      , callbacks = managerHandlers (childManager manager (Just tag))
      }

-- | The batch of a retry: every input runs once, and only the inputs whose
-- failure the settings accept are run again, each attempt with its own attempt
-- tag in the configuration. The results keep the order of the inputs.
retryBatchResults ::
  RetrySettings ->
  Runnable i o CallbackHandler ->
  RunnableConfig CallbackHandler ->
  BatchMode ->
  [i] ->
  IO [BatchResult o]
retryBatchResults settings inner config mode inputs = do
  actions <- traverse attemptsOf inputs
  outcomes <- retryBatch settings actions
  let results = map (either (BatchFailed . toError) BatchOk) outcomes
  case (mode, [err | BatchFailed err <- results]) of
    (RaiseOnError, err : _) -> throwIO err
    _ -> pure results
  where
    -- The action of one input counts its own attempts, so each run builds a
    -- fresh configuration and the step is evaluated again on every attempt.
    attemptsOf input = do
      counter <- newIORef (0 :: Int)
      pure $ do
        attempt <- atomicModifyIORef' counter (\n -> (n + 1, n + 1))
        let attemptConfig = case retryAttemptTag attempt of
              Nothing -> config
              Just tag -> config {tags = tags config ++ [tag]}
        either throwIO pure (invoke inner attemptConfig input)

-- | The runnable error carried by a failure, or the text of a failure that is
-- not a runnable error.
toError :: SomeException -> Error
toError failure = case fromException failure of
  Just err -> err
  Nothing -> Error (Text.pack (show failure))
