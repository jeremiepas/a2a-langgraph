-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | The calls of functional-API tasks and the reuse of their saved results.
module LangGraph.Pregel.Call
  ( TaskOptions (..)
  , Task (..)
  , Future
  , Call (..)
  , CallFn
  , CallError (..)
  , taskOptions
  , mkTask
  , taskIdentifier
  , newFuture
  , awaitFuture
  , callTaskWith
  , returnChannel
  , writeTaskResult
  , runTaskWriting
  , runTaskAttempt
  , runTaskReusing
  , taskCacheNamespace
  , runTaskCaching
  , clearCache
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (Exception (displayException), SomeException, throwIO, try)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangGraph.Cache.Base (Cache (..), CacheError, Namespace (..))
import LangGraph.Cache.Key (cacheLookup, cacheStore)
import LangGraph.Checkpoint.Serde.Types (writesCacheNamespace)
import LangGraph.Pregel.Timeout (runWithTimeout)
import LangGraph.Pregel.Write (WriteSink)
import LangGraph.Types (CachePolicy (..), RetryPolicy, TimeoutPolicy, Value)

-- | The options of a task: an optional explicit name, the retry policies, the
-- cache policy and the timeout policy.
data TaskOptions = TaskOptions
  { -- | The name reported in the stream; when absent the task label is used.
    taskName :: Maybe Text
  , -- | The retry policies of the task, tried in order.
    taskRetryPolicies :: [RetryPolicy]
  , -- | The cache policy of the task, if any.
    taskCachePolicy :: Maybe CachePolicy
  , -- | The timeout policy applied to each attempt of the task, if any.
    taskTimeout :: Maybe TimeoutPolicy
  }

-- | A task: a function from its input to an @IO@ result, the label the caller
-- supplies in place of the Python function name, and its options.
data Task = Task
  { -- | The label of the task, used when the options carry no explicit name.
    taskLabel :: Text
  , -- | The body of the task.
    taskBody :: Value -> IO Value
  , -- | The options of the task.
    taskOpts :: TaskOptions
  }

-- | A pending task result: awaiting it gives the result of the task body.
newtype Future = Future (IO Value)

-- | A call of a task on an input: what the loop receives from 'callTaskWith'.
data Call = Call
  { -- | The task called.
    callTask :: Task
  , -- | The input the task is called with.
    callInput :: Value
  }

-- | The call function the loop configures: it schedules a call and returns
-- its future immediately.
type CallFn = Call -> IO Future

-- | The error raised by 'callTaskWith' outside an entrypoint or a graph, where the
-- task would otherwise run unrecorded.
data CallError
  = -- | No call function is configured.
    CallOutsideGraph
  deriving stock (Eq, Show)

-- | The message follows the Python @RuntimeError@ of @call@.
instance Exception CallError where
  displayException CallOutsideGraph =
    "Cannot call a task outside an entrypoint or a graph: no call function is configured"

-- | Task options with no name, retry policy, cache policy or timeout.
taskOptions :: TaskOptions
taskOptions =
  TaskOptions
    { taskName = Nothing
    , taskRetryPolicies = []
    , taskCachePolicy = Nothing
    , taskTimeout = Nothing
    }

-- | A task with the given label and body and the default options.
mkTask :: Text -> (Value -> IO Value) -> Task
mkTask label body = Task {taskLabel = label, taskBody = body, taskOpts = taskOptions}

-- | The identifier of a task: the explicit name when one is given, otherwise
-- the label the caller supplied. It is the name reported in the stream.
taskIdentifier :: Task -> Text
taskIdentifier task = fromMaybe (taskLabel task) (taskName (taskOpts task))

-- | Run an action in a separate thread and return its future at once. An
-- exception of the action is raised again by 'awaitFuture'.
newFuture :: IO Value -> IO Future
newFuture action = do
  slot <- newEmptyMVar
  _ <- forkIO (try action >>= putMVar slot)
  pure (Future (readMVar slot >>= either (throwIO :: SomeException -> IO Value) pure))

-- | Wait for a future and return the result of its task.
awaitFuture :: Future -> IO Value
awaitFuture (Future wait) = wait

-- | Call a task through the injected call function and return its future
-- immediately. Without a call function it throws 'CallOutsideGraph' (a
-- 'CallError') rather than run the body unrecorded.
callTaskWith :: Maybe CallFn -> Task -> Value -> IO Future
callTaskWith Nothing _ _ = throwIO CallOutsideGraph
callTaskWith (Just callFn) task input = callFn Call {callTask = task, callInput = input}

-- | The channel a task result is written to (the Python @RETURN@).
returnChannel :: Text
returnChannel = "__return__"

-- | Write a task result to 'returnChannel' through the sink of the task, which
-- the loop binds to the task identity. The write is unconditional, so a falsy
-- result (@False@, @0@, @[]@) is written like any other, and the result is
-- returned unchanged.
writeTaskResult :: WriteSink -> Value -> IO Value
writeTaskResult sink result = do
  sink [(returnChannel, result)]
  pure result

-- | Run one attempt of the body of a task under the timeout policy of the
-- task; an expired attempt fails with a node timeout carrying the task
-- identifier.
runTaskAttempt :: Task -> Value -> IO Value
runTaskAttempt task input =
  runWithTimeout (taskIdentifier task) (taskTimeout (taskOpts task)) (taskBody task input)

-- | Run the body of a task on an input, under its timeout policy, and write
-- its result with 'writeTaskResult'; the result of the body is returned
-- unchanged.
runTaskWriting :: WriteSink -> Task -> Value -> IO Value
runTaskWriting sink task input = runTaskAttempt task input >>= writeTaskResult sink

-- | Run a task on an input, reusing a saved result. The first argument holds
-- the writes already saved under the task identity; when it has a write to
-- 'returnChannel' that value is returned and the body is not called, whatever
-- its truthiness (a saved @False@, @0@ or @[]@ is reused). Otherwise the task
-- runs with 'runTaskWriting'.
runTaskReusing :: [(Text, Value)] -> WriteSink -> Task -> Value -> IO Value
runTaskReusing saved sink task input =
  maybe (runTaskWriting sink task input) pure (lookup returnChannel saved)

-- | The cache namespace of a task: 'writesCacheNamespace' paired with the task
-- identifier, following the namespace of @_TaskFunction.clear_cache@.
taskCacheNamespace :: Task -> Namespace
taskCacheNamespace task = Namespace [writesCacheNamespace, taskIdentifier task]

-- | Run a task like 'runTaskReusing', and also use the graph cache when the
-- task declares a cache policy. A saved write is reused first. Otherwise a
-- cache hit under the task namespace and the policy key of the input is
-- written and returned without calling the body; a miss runs the body, writes
-- its result and stores it in the cache. A task without a cache policy never
-- touches the cache.
runTaskCaching :: Cache Value -> [(Text, Value)] -> WriteSink -> Task -> Value -> IO Value
runTaskCaching cache saved sink task input =
  case (lookup returnChannel saved, taskCachePolicy (taskOpts task)) of
    (Just result, _) -> pure result
    (Nothing, Nothing) -> runTaskWriting sink task input
    (Nothing, Just policy) -> do
      let key = cacheKeyFunc policy input
          namespace = taskCacheNamespace task
      hit <- cacheLookup cache namespace key
      case hit of
        Just result -> writeTaskResult sink result
        Nothing -> do
          result <- runTaskWriting sink task input
          cacheStore cache namespace policy key result
          pure result

-- | Clear the cache namespace of a task, so that the next call runs the body
-- again. Only the graph cache is cleared: the checkpoint writes saved under the
-- task identity are untouched, so a resumed run still reuses its saved result.
-- A task without a cache policy never uses the cache, so, as in Python, the
-- cache is not touched.
clearCache :: Cache v -> Task -> IO (Either CacheError ())
clearCache cache task = case taskCachePolicy (taskOpts task) of
  Nothing -> pure (Right ())
  Just _ -> cacheClear cache (Just [taskCacheNamespace task])
