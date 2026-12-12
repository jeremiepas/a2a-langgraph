-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The engine adapter of the runnable layer: it runs a value runnable with a
-- configuration, the way the body of a node of the graph engine runs it.
--
-- Holds 'runnableCall', which invokes a 'ValueRunnable' on a value with a
-- configuration. This module imports only the runnable steps of
-- 'LangChain.Core.Runnables.Base' and their configuration, so the
-- 'LangChain.Core' package stays independent of the engine, which builds a node
-- body from a runnable over this call.
{-# LANGUAGE RankNTypes #-}

module LangChain.Core.Runnables.Node
  ( runnableCall
  ) where

import Data.Aeson (Value)
import LangChain.Core.Runnables.Base (ValueRunnable, invoke)
import LangChain.Core.Runnables.Config (Error, RunnableConfig)

-- | Run a value runnable on a value with a configuration.
--
-- The value and the configuration are passed to the runnable's step, and the
-- result is the output of the step on the right, or the error it raised on the
-- left, unchanged. The configuration is not merged with the runnable's stored
-- one; the configuration passed here is the one the step runs with. It must be
-- polymorphic in the callback type, as the step of a 'Runnable' takes one, so
-- 'defaultRunnableConfig' is the configuration a call gets when none is
-- supplied.
runnableCall :: ValueRunnable -> Value -> (forall c. RunnableConfig c) -> Either Error Value
runnableCall r v cfg = invoke r cfg v
