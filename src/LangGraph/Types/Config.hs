-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The run configuration of the graph: the default configuration and the
-- operations on the run configuration.
module LangGraph.Types.Config
  ( RunConfig (..)
  , defaultRunConfig
  ) where

import Data.Map (empty)
import LangGraph.Types
  ( Durability (DurabilityAsync)
  , RecursionLimit (RecursionLimitDefault)
  , RunConfig (..)
  )

-- | The default run configuration: empty tags, metadata and configurable, the
-- default recursion limit, no run name, run identifier, maximum concurrency or
-- store, async durability and a stream writer that ignores its argument.
defaultRunConfig :: RunConfig
defaultRunConfig = RunConfig
  { configTags = []
  , configMetadata = empty
  , configRecursionLimit = RecursionLimitDefault
  , configConfigurable = empty
  , configRunName = Nothing
  , configRunId = Nothing
  , configMaxConcurrency = Nothing
  , configDurability = Just DurabilityAsync
  , configStore = Nothing
  , configStreamWriter = \_ -> return ()
  }
