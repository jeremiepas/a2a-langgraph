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
-- | The per-task scratchpad: step, counters and resume values.
module LangGraph.Scratchpad
  ( PregelScratchpad (..)
  , newScratchpad
  , newTaskScratchpad
  , nextCall
  , nextInterrupt
  , nextSubgraph
  , getNullResume
  ) where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
import LangGraph.Types (Value)

-- | The scratchpad of one task: the current step, the stop step, the counters
-- of its calls, interrupts and subgraph calls, and the resume values supplied
-- to it. The counters are mutable so every call of the task sees the next one.
data PregelScratchpad = PregelScratchpad
  { scratchpadStep :: !Int
  -- ^ The current step.
  , scratchpadStop :: !Int
  -- ^ The stop step, the step at which the run is cut off.
  , scratchpadCallCounter :: IORef Int
  -- ^ The number of calls the task has made so far.
  , scratchpadInterruptCounter :: IORef Int
  -- ^ The number of interrupts the task has raised so far.
  , scratchpadSubgraphCounter :: IORef Int
  -- ^ The number of subgraph calls the task has made so far.
  , scratchpadResume :: [Value]
  -- ^ The resume values supplied to the task.
  , scratchpadUnconsumed :: IORef [Value]
  -- ^ The resume values the null-resume reader has not returned yet.
  , scratchpadParent :: Maybe PregelScratchpad
  -- ^ The scratchpad of the parent task, to which the null-resume reader
  -- delegates; 'Nothing' for a root task.
  }

-- | Build a scratchpad for the given step and stop step with the given resume
-- values; every counter starts at @0@.
newScratchpad :: Int -> Int -> [Value] -> IO PregelScratchpad
newScratchpad step stop resume = do
  calls <- newIORef 0
  interrupts <- newIORef 0
  subgraphs <- newIORef 0
  unconsumed <- newIORef resume
  pure (PregelScratchpad step stop calls interrupts subgraphs resume unconsumed Nothing)

-- | Build the scratchpad of a child task of the given parent: it has the same
-- step and stop step, its own counters starting at @0@ and an empty resume
-- list, and its null-resume reader delegates to the parent.
newTaskScratchpad :: PregelScratchpad -> IO PregelScratchpad
newTaskScratchpad parent = do
  child <- newScratchpad (scratchpadStep parent) (scratchpadStop parent) []
  pure child {scratchpadParent = Just parent}

-- | Read a counter and advance it by one, returning the value read.
tick :: IORef Int -> IO Int
tick ref = atomicModifyIORef' ref (\n -> (n + 1, n))

-- | The index of the next call of the task: @0@, then @1@, then @2@.
nextCall :: PregelScratchpad -> IO Int
nextCall = tick . scratchpadCallCounter

-- | The index of the next interrupt of the task: @0@, then @1@, and so on.
nextInterrupt :: PregelScratchpad -> IO Int
nextInterrupt = tick . scratchpadInterruptCounter

-- | The index of the next subgraph call of the task: @0@, then @1@, and so on.
nextSubgraph :: PregelScratchpad -> IO Int
nextSubgraph = tick . scratchpadSubgraphCounter

-- | The null-resume reader: return the next resume value not yet consumed and
-- consume it, or the given default when none is left. A child task delegates to
-- its parent.
getNullResume :: Value -> PregelScratchpad -> IO Value
getNullResume def pad = case scratchpadParent pad of
  Just parent -> getNullResume def parent
  Nothing -> atomicModifyIORef' (scratchpadUnconsumed pad) step
  where
    step [] = ([], def)
    step (v : vs) = (vs, v)
