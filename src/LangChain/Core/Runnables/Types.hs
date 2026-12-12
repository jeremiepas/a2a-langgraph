-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The core of the runnable layer: a 'Runnable' is one step of a graph. It
-- takes a value and produces a value, and carries the configuration that runs
-- with it.
--
-- This module is the umbrella of the runnable core: it re-exports the
-- configuration and its operations from 'LangChain.Core.Runnables.Config', and
-- the runnables and how to run them from 'LangChain.Core.Runnables.Base', so the
-- common case of importing everything needs only this module. The 'callbacks'
-- field of 'RunnableConfig' stays polymorphic in the callback type, so this
-- module builds before 'LangChain.Core.Runnables.Callbacks' is written.
module LangChain.Core.Runnables.Types
  ( -- * The configuration of a run
    RunnableConfig (..)
  , defaultRunnableConfig
  , ensureConfig
  , configsForBatch
  , -- * A runnable error
    Error (..)
  , -- * A runnable step
    Runnable (..)
  , fromFunction
  , invoke
  , -- * The value runnable and batching
    ValueRunnable
  , BatchMode (..)
  , BatchResult (..)
  , defaultBatch
  , batchResults
  , batch
  , -- * The stream and the transform
    runnableStream
  , runnableTransform
  ) where

import LangChain.Core.Runnables.Base
import LangChain.Core.Runnables.Config
