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
  ) where

import Data.IORef (IORef)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import LangGraph.Concurrency (AsyncHandle)
import LangGraph.Pregel.Call (Call)
import LangGraph.Pregel.Executor (SubmitFlags)
import LangGraph.Pregel.Node (NodeBody, NodeWriter)
import LangGraph.Types
  ( CacheKey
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
