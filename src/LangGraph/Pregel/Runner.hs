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
{-# LANGUAGE RankNTypes #-}

-- | The runner of the concurrent tasks of one step.
module LangGraph.Pregel.Runner
  ( PregelExecutableTask (..)
  , TickOptions (..)
  , PregelRunner (..)
  , FailedTask (..)
  , TaskGroup (..)
  , newTaskGroup
  , groupShouldStop
  , awaitNextTask
  , awaitTaskGroup
  , tick
  ) where

import Control.Exception (SomeException, fromException)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import LangGraph.Concurrency (AsyncHandle (..),WaitOutcome (..), waitAny)
import LangGraph.Errors (LangGraphError (..))
import LangGraph.Pregel.Call (Call)
import LangGraph.Pregel.Executor (SubmitFlags (..))
import LangGraph.Pregel.Node (NodeBody, NodeResult (..), NodeWriter, nodeResultWrites)
import LangGraph.Types
  ( CacheKey
  , GraphError (..)
  , PathSegment
  , RetryPolicy
  , RunConfig
  , Value
  )

-- | A task of a step that is ready to run: the node to call, its input, the
-- writes it has produced so far and the policies that govern it. It mirrors the
-- Python @PregelExecutableTask@.
data PregelExecutableTask = PregelExecutableTask
  { -- | The name of the node the task runs.
    execTaskName :: Text
  , -- | The input of the node.
    execTaskInput :: Value
  , -- | The body of the node.
    execTaskProc :: NodeBody
  , -- | The writes the task has produced; the body and its writers append to it.
    execTaskWrites :: IORef [(Text, Value)]
  , -- | The run configuration the task runs under.
    execTaskConfig :: RunConfig
  , -- | The channels that triggered the task.
    execTaskTriggers :: [Text]
  , -- | The retry policies of the task, tried in order.
    execTaskRetryPolicies :: [RetryPolicy]
  , -- | The cache key of the task, or 'Nothing' when it is not cached.
    execTaskCacheKey :: Maybe CacheKey
  , -- | The identifier of the task.
    execTaskId :: Text
  , -- | The path of the task in the graph.
    execTaskPath :: [PathSegment]
  , -- | The writers that turn the node result into channel writes.
    execTaskWriters :: [NodeWriter]
  , -- | The names of the subgraphs the task calls directly.
    execTaskSubgraphs :: [Text]
  }

-- | The options of one tick of the runner. They mirror the arguments of
-- @PregelRunner.tick@.
data TickOptions = TickOptions
  { -- | The timeout of the whole step, or 'Nothing' for none.
    tickTimeout :: Maybe NominalDiffTime
  , -- | The retry policies used by a task that carries none of its own.
    tickRetryPolicies :: [RetryPolicy]
  , -- | Whether the first failure is re-raised once the tasks have stopped.
    tickReraise :: Bool
  , -- | An action that returns when the loop has something to deliver, so the
    --   runner can give control back before every task has finished.
    tickGetWaiter :: Maybe (IO ())
  , -- | How a call made by a task is scheduled as a new task of the step, given
    --   the calling task, the index of the call and the call; 'Nothing' when
    --   the call needs no new task.
    tickScheduleTask :: Maybe (PregelExecutableTask -> Int -> Call -> IO (Maybe PregelExecutableTask))
  }

-- | The runner of the tasks of a step, with the functions it uses to start a
-- task, to record its writes and to report that it finished.
data PregelRunner = PregelRunner
  { -- | Start an action in the background executor and return its handle.
    runnerSubmit :: forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)
  , -- | Hand the writes of a task, under its identifier, to the checkpoint
    --   write function.
    runnerPutWrites :: Text -> [(Text, Value)] -> IO ()
  , -- | Called with the name of a node when one of its tasks has finished.
    runnerNodeFinished :: Maybe (Text -> IO ())
  }

-- | A task of the group that failed: its identifier, the failure and whether a
-- node error handler has taken the failure over.
data FailedTask = FailedTask
  { -- | The identifier of the task.
    failedTaskId :: Text
  , -- | The failure the task raised.
    failedError :: SomeException
  , -- | Whether a node error handler has taken the failure over.
    failedHandled :: Bool
  }
  deriving (Show)

-- | The tasks of one step, in three sets, replacing the Python @FuturesDict@: the
-- tasks still running, the tasks that finished without failing (a cancelled task
-- is one of them) and the tasks that failed.
data TaskGroup = TaskGroup
  { -- | The tasks still running, with their handles.
    groupPending :: [(Text, AsyncHandle ())]
  , -- | The identifiers of the tasks that finished without failing.
    groupDone :: [Text]
  , -- | The tasks that failed, in the order the failures were seen.
    groupFailed :: [FailedTask]
  }

-- | A group whose tasks are all pending.
newTaskGroup :: [(Text, AsyncHandle ())] -> TaskGroup
newTaskGroup pending = TaskGroup {groupPending = pending, groupDone = [], groupFailed = []}

-- | Whether the runner must stop waiting for the other tasks: a task failed with
-- an error that is neither an interrupt or another bubble-up signal nor taken
-- over by a node error handler. It follows @_should_stop_others@.
groupShouldStop :: TaskGroup -> Bool
groupShouldStop group = any stops (groupFailed group)
  where
    stops f = not (failedHandled f) && not (isBubbleUp (failedError f))

-- | Whether an exception is an interrupt or another bubble-up signal.
isBubbleUp :: SomeException -> Bool
isBubbleUp e =
  maybe False isInterrupt (fromException e) || maybe False isParentCommand (fromException e)
  where
    isInterrupt (GraphInterrupt _) = True
    isInterrupt _ = False
    isParentCommand (ParentCommand _) = True
    isParentCommand _ = False

-- | Wait until one pending task finishes and move it to the done or the failed
-- set; the function tells whether a failure has been handled. A group with no
-- pending task is returned unchanged.
awaitNextTask :: (Text -> SomeException -> Bool) -> TaskGroup -> IO TaskGroup
awaitNextTask _ group@TaskGroup {groupPending = []} = pure group
awaitNextTask handled group = do
  (finished, outcome) <- waitAny (map snd (groupPending group))
  let isFinished = (== handleAsync finished) . handleAsync . snd
      (ours, rest) = span' isFinished (groupPending group)
      ident = maybe "" fst (safeHead ours)
      group' = group {groupPending = rest}
  pure $ case outcome of
    Failed err ->
      group' {groupFailed = groupFailed group' ++ [FailedTask ident err (handled ident err)]}
    _ -> group' {groupDone = groupDone group' ++ [ident]}
  where
    span' p xs = (filter p xs, filter (not . p) xs)
    safeHead (x : _) = Just x
    safeHead [] = Nothing

-- | Wait for the tasks of the group until none is pending or 'groupShouldStop'
-- holds. A failure that stops the others gives control back at once, with the
-- other tasks still pending; a handled failure and an interrupt do not.
awaitTaskGroup :: (Text -> SomeException -> Bool) -> TaskGroup -> IO TaskGroup
awaitTaskGroup handled group
  | null (groupPending group) || groupShouldStop group = pure group
  | otherwise = awaitNextTask handled group >>= awaitTaskGroup handled

-- | Run the tasks of one step concurrently. Every task is submitted to the
-- runner at once; the yield callback is called each time a task finishes, in the
-- order the tasks finish, which need not be the order they started. The function
-- returns the group once no task is pending or a failure that stops the others
-- has been seen. It follows @PregelRunner.tick@.
tick :: PregelRunner -> TickOptions -> [PregelExecutableTask] -> IO () -> IO TaskGroup
tick runner opts tasks yield = do
  pending <- mapM start tasks
  loop (newTaskGroup pending)
  where
    flags = SubmitFlags {cancelOnExit = False, reraiseOnExit = tickReraise opts}
    start task = do
      handle <- runnerSubmit runner flags (runTask task)
      pure (execTaskId task, handle)
    loop group
      | null (groupPending group) || groupShouldStop group = pure group
      | otherwise = do
          group' <- awaitNextTask (\_ _ -> False) group
          yield
          loop group'

-- | Run the body of a task on its input, then hand each update it returned to
-- the writers of the task.
runTask :: PregelExecutableTask -> IO ()
runTask task = do
  result <- execTaskProc task (execTaskInput task) (execTaskConfig task)
  mapM_
    (\update -> mapM_ (\w -> w update (execTaskConfig task)) (execTaskWriters task))
    [v | NodeUpdate v <- nodeResultWrites result]
