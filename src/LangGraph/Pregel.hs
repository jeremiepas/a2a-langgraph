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
-- | The node layer of the Pregel engine: the umbrella of its node modules.
--
-- It re-exports, unchanged:
--
-- * "LangGraph.Pregel.Node": the node record, its channels and its result forms.
-- * "LangGraph.Pregel.Read": the on-demand channel read.
-- * "LangGraph.Pregel.Write": the writer entries, 'assembleWrites' and 'doWrite'.
-- * "LangGraph.Pregel.Call": tasks, futures, the injected call and the task cache.
-- * "LangGraph.Pregel.Timeout": the timeout coercion and the per-attempt runner.
--
-- The conditional edges ("LangGraph.Graph.Branch") and the functional API
-- ("LangGraph.Func") are not re-exported here; import them directly.
--
-- The task execution of a step is in separate modules that are not re-exported
-- either: @LangGraph.Pregel.Runner@ runs the tasks of a step concurrently and
-- commits their writes as they finish, @LangGraph.Pregel.Executor@ is the scoped
-- background executor, @LangGraph.Concurrency@ holds the handles and their
-- chaining, @LangGraph.Scratchpad@ the per-task counters and resume values,
-- @LangGraph.Managed.Base@ and @LangGraph.Managed.IsLastStep@ the managed
-- values, and @LangGraph.Pregel.Validate@ the checks of a graph before a run.
--
-- The superstep loop is in eight further modules, also imported on their own,
-- that follow @langgraph/pregel/_algo.py@, @_loop.py@, @_io.py@, @debug.py@ and
-- @main.py@: @LangGraph.Pregel.Constants@ holds the reserved names and the
-- null task identifier, @LangGraph.Pregel.IO@ maps the input of a run to writes
-- and the writes of a step to @values@ and @updates@ chunks,
-- @LangGraph.Pregel.Algo@ plans the tasks of a step, gives them deterministic
-- identifiers and applies their writes to the channels,
-- @LangGraph.Pregel.TaskStatus@ reads the status of the tasks of a checkpoint,
-- @LangGraph.Pregel.Debug@ builds the @task@, @task_result@ and @checkpoint@
-- events, @LangGraph.Pregel.Replay@ holds the replay and fork state,
-- @LangGraph.Pregel.Loop@ runs a tick (plan, run, apply, save) under one of
-- the three durability modes, and @LangGraph.Pregel.Graph@ is the compiled
-- graph with @invoke@, @stream@, @getState@, @getStateHistory@ and
-- @updateState@.
module LangGraph.Pregel
  ( module LangGraph.Pregel.Node
  , module LangGraph.Pregel.Read
  , module LangGraph.Pregel.Write
  , module LangGraph.Pregel.Call
  , module LangGraph.Pregel.Timeout
  ) where

import LangGraph.Pregel.Call
import LangGraph.Pregel.Node
import LangGraph.Pregel.Read
import LangGraph.Pregel.Timeout
import LangGraph.Pregel.Write
