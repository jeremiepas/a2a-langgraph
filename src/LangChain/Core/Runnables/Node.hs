-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The engine adapter of the runnable layer.
--
-- 'runnableCall' invokes a value runnable on a value with the configuration a
-- node body of the graph engine holds. This module imports only the call
-- interface of "LangChain.Core.Runnables.Base", so the @LangChain.Core@ layer
-- stays independent of the engine; the engine builds a node body from a
-- runnable over this call.
module LangChain.Core.Runnables.Node
  ( runnableCall
  ) where

import Data.Aeson (Value)
import LangChain.Core.Callbacks.Config (RunnableConfig)
import LangChain.Core.Runnables.Base (invoke)
import LangChain.Core.Runnables.Types (ValueRunnable)

-- | Invoke a value runnable on a value with a configuration.
--
-- The arguments follow the order of every call of the runnable layer: the
-- runnable, the input, then the configuration. The configuration is completed
-- with 'LangChain.Core.Callbacks.Config.ensureConfig', and the failure of the
-- runnable is raised unchanged.
runnableCall :: ValueRunnable -> Value -> RunnableConfig -> IO Value
runnableCall runnable input config = invoke runnable input (Just config)
