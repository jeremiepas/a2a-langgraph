-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The retry of a runnable, following @RunnableRetry@ of
-- @runnables/retry.py@.
--
-- 'withRetry' wraps a runnable so that a failing call is tried again under the
-- t'RetrySettings' of "LangChain.Core.Callbacks.Retry": the predicate on the
-- real exception that decides whether a failure is retried, the maximum number
-- of attempts and the exponential wait between attempts. A failure the
-- predicate refuses is raised after the first attempt.
--
-- The invoke opens one chain run named @RunnableRetry@ and runs every attempt
-- as a child of it with 'retryCall'; an attempt after the first carries the tag
-- @retry:attempt:<n>@ on its child manager. The batch opens one run per input
-- and retries only the inputs that failed with 'retryBatch', keeping each
-- output at the position of its input. Streaming is not retried: a retried
-- stream would replay chunks already delivered, so the stream is the default
-- one chunk of the retried invoke.
module LangChain.Core.Runnables.Retry
  ( withRetry
  , RetrySettings (..)
  , defaultRetrySettings
  ) where

import Control.Exception (throwIO)
import Control.Monad (forM, forM_)
import Data.Aeson (ToJSON, toJSON)
import Data.IORef (atomicModifyIORef', newIORef)
import LangChain.Core.Callbacks.Manager (chainEnd, chainError)
import LangChain.Core.Callbacks.Retry
  ( RetrySettings (..)
  , defaultRetrySettings
  , retryAttemptTag
  , retryBatch
  , retryCall
  )
import LangChain.Core.Runnables.Base
  ( childConfig
  , defaultStream
  , defaultTransform
  , startChainRun
  , withChainRun
  )
import LangChain.Core.Runnables.Types
  ( BatchMode (..)
  , BatchResult (..)
  , Runnable (..)
  )
import LangChain.Core.Runnables.Utils (AddChunks)

-- | Wrap a runnable so that a failing call is retried.
withRetry :: (ToJSON i, ToJSON o, AddChunks i) => RetrySettings -> Runnable i o -> Runnable i o
withRetry settings inner =
  Runnable
    { runnableName = name
    , runnableInvoke = call
    , runnableBatch = batchRetried
    , runnableStream = defaultStream call
    , runnableTransform = defaultTransform (defaultStream call)
    }
  where
    name = "RunnableRetry"
    call input config =
      withChainRun config name (toJSON input) toJSON $ \run ->
        retryCall settings $ \attempt ->
          runnableInvoke inner input (childConfig run (retryAttemptTag attempt) config)
    batchRetried pairs mode = do
      runs <- forM pairs $ \(input, config) -> startRun input config
      actions <- forM (zip pairs runs) $ \((input, config), run) -> do
        counter <- newIORef (0 :: Int)
        pure $ do
          attempt <- atomicModifyIORef' counter (\n -> (n + 1, n + 1))
          runnableInvoke inner input (childConfig run (retryAttemptTag attempt) config)
      outcomes <- retryBatch settings actions
      forM_ (zip runs outcomes) $ \(run, outcome) ->
        either (chainError run) (chainEnd run . toJSON) outcome
      let results = map (either BatchFailed BatchOk) outcomes
      case (mode, [failure | BatchFailed failure <- results]) of
        (RaiseOnError, failure : _) -> throwIO failure
        _ -> pure results
    startRun input config = startChainRun config name (toJSON input)
