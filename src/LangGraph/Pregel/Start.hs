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
-- | How a run starts. It lives apart from "LangGraph.Pregel.Graph" so that the loop can use it
-- without importing the compiled graph, which imports the loop.
module LangGraph.Pregel.Start
  ( RunStart (..)
  , selectRunStart
  ) where

-- | How a run starts, following @_first@ in @libs/langgraph/langgraph/pregel/_loop.py@.
data RunStart
  = -- | A checkpoint exists and the input is applied as new writes, saving an input checkpoint.
    StartFresh
  | -- | A checkpoint exists and the input is absent, is a @Command@, or the run repeats the previous run identifier.
    StartResume
  | -- | The run time-travels: it addresses a checkpoint identifier without resuming it with an answer,
    -- so the tasks after the checkpoint run again. A @fork@ checkpoint is saved only when the run
    -- resumes a checkpoint whose source is neither @update@ nor @fork@.
    StartReplay
  | -- | The thread has no checkpoint: the run starts from the empty checkpoint and applies the input.
    StartEmpty
  deriving stock (Eq, Show)

-- | Select the start of a run from three facts: whether the thread has a stored checkpoint, whether the
-- run time-travels (it addresses a checkpoint identifier and is not a resume by a @Command@ with an
-- answer), and whether the run counts as a resume (input absent, a @Command@, or a repeated run
-- identifier). No checkpoint gives 'StartEmpty'; otherwise a time-travelling run gives 'StartReplay',
-- a resume gives 'StartResume', and the rest 'StartFresh'.
selectRunStart :: Bool -> Bool -> Bool -> RunStart
selectRunStart hasCheckpoint addressed resuming
  | not hasCheckpoint = StartEmpty
  | addressed = StartReplay
  | resuming = StartResume
  | otherwise = StartFresh
