-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The channels of the LangGraph graph.
--
-- The umbrella module: it re-exports the 'Channel' class of
-- 'LangGraph.Channels.Base' and the ten channel kinds, mirroring
-- @langgraph/channels/__init__.py@. The base class and the kinds are the
-- interface and the concrete channels of the graph state:
--
-- * 'LastValue' and 'LastValueAfterFinish' hold a single value, the latter
--   only after finish.
-- * 'Topic' collects the values of a step, flattening one level.
-- * 'BinaryOperatorAggregate' folds the values of a step with an operator.
-- * 'EphemeralValue' keeps the value of the step immediately preceding.
-- * 'AnyValue' stores the last value received, assuming all of one step are
--   equal.
-- * 'UntrackedValue' stores the last value received and is never
--   checkpointed.
-- * 'NamedBarrierValue' and 'NamedBarrierValueAfterFinish' wait for a set of
--   named values, the latter only after finish.
-- * 'DeltaChannel' stores only a marker in checkpoints and rebuilds its value
--   by replaying writes through a reducer.
--
-- The umbrella only re-exports; the definitions live in the modules below it.
module LangGraph.Channels
  ( module LangGraph.Channels.Base
  , module LangGraph.Channels.LastValue
  , module LangGraph.Channels.Topic
  , module LangGraph.Channels.BinaryOperatorAggregate
  , module LangGraph.Channels.EphemeralValue
  , module LangGraph.Channels.AnyValue
  , module LangGraph.Channels.UntrackedValue
  , module LangGraph.Channels.NamedBarrierValue
  , module LangGraph.Channels.Delta
  ) where

import LangGraph.Channels.AnyValue
import LangGraph.Channels.Base
import LangGraph.Channels.BinaryOperatorAggregate
import LangGraph.Channels.Delta
import LangGraph.Channels.EphemeralValue
import LangGraph.Channels.LastValue
import LangGraph.Channels.NamedBarrierValue
import LangGraph.Channels.Topic
import LangGraph.Channels.UntrackedValue
