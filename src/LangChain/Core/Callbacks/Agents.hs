-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The agent action, step and finish records of the callback layer.
--
-- This module ports the records of @libs/core/langchain_core/agents.py@ of
-- @langchain-core@ 1.8.6. An 'AgentAction' is the tool call an agent decides
-- to make, an 'AgentActionMessageLog' keeps the chat messages that produced
-- one, an 'AgentStep' pairs an action with the observation it returned, and
-- an 'AgentFinish' carries the values an agent returns. The message
-- conversions and the serialization identity are added by the message and
-- serialization changes.
module LangChain.Core.Callbacks.Agents
  ( AgentAction (..)
  -- ^ A tool call decided by an agent, with its tool, input and log.
  , AgentActionMessageLog (..)
  -- ^ An agent action that keeps the messages that produced it.
  , AgentStep (..)
  -- ^ One agent action and the observation it returned.
  , AgentFinish (..)
  -- ^ The return values of an agent and its log.
  ) where

import Data.Aeson (Value)
import Data.Map.Strict (Map)
import Data.Text (Text)
import LangChain.Core.Messages (Message)

-- | A request from an agent to execute a tool.
--
-- The tool is named by 'actionTool', receives 'actionToolInput' and the log
-- explains the decision to the caller.
data AgentAction = AgentAction
  { actionTool :: !Text
  -- ^ The name of the tool to execute.
  , actionToolInput :: !Value
  -- ^ The input passed to the tool as JSON text or data.
  , actionLog :: !Text
  -- ^ The log that explains the action.
  }
  deriving stock (Eq, Show)

-- | An agent action that keeps the messages that produced it.
--
-- A chat model returns messages rather than one text, so this record keeps
-- them to reconstruct the conversation history of the agent.
newtype AgentActionMessageLog = AgentActionMessageLog
  { actionMessages :: [Message]
  -- ^ The messages that produced the action.
  }
  deriving stock (Eq, Show)

-- | One executed agent action and the observation it returned.
data AgentStep = AgentStep
  { stepAction :: !AgentAction
  -- ^ The action the agent took.
  , stepObservation :: !Value
  -- ^ The observation the action returned.
  }
  deriving stock (Eq, Show)

-- | The return values of an agent and its log.
data AgentFinish = AgentFinish
  { finishReturnValues :: !(Map Text Value)
  -- ^ The values the agent returns.
  , finishLog :: !Text
  -- ^ The log that explains the finish.
  }
  deriving stock (Eq, Show)
