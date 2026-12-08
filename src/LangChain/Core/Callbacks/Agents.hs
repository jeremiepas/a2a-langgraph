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
-- conversions are added by the message change; the serializable identity is
-- declared here for the serialization change.
module LangChain.Core.Callbacks.Agents
  ( AgentAction (..)
  -- ^ A tool call decided by an agent, with its tool, input and log.
  , agentAction
  -- ^ Build an agent action from its tool, input and log.
  , AgentActionMessageLog (..)
  -- ^ An agent action that keeps the messages that produced it.
  , agentActionMessageLog
  -- ^ Build an agent action message log from its messages.
  , AgentStep (..)
  -- ^ One agent action and the observation it returned.
  , agentStep
  -- ^ Build an agent step from its action and observation.
  , AgentFinish (..)
  -- ^ The return values of an agent and its log.
  , agentFinish
  -- ^ Build an agent finish from its return values and log.
  ) where

import Data.Aeson (Value)
import Data.Map.Strict (Map)
import Data.Text (Text)
import LangChain.Core.Load.Serializable (LCSerializable (..))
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

-- | Build an agent action from its tool name, tool input and log.
agentAction :: Text -> Value -> Text -> AgentAction
agentAction tool input logText =
  AgentAction
    { actionTool = tool
    , actionToolInput = input
    , actionLog = logText
    }

-- | An agent action that keeps the messages that produced it.
--
-- A chat model returns messages rather than one text, so this record keeps
-- them to reconstruct the conversation history of the agent.
newtype AgentActionMessageLog = AgentActionMessageLog
  { actionMessages :: [Message]
  -- ^ The messages that produced the action.
  }
  deriving stock (Eq, Show)

-- | Build an agent action message log from the messages that produced it.
agentActionMessageLog :: [Message] -> AgentActionMessageLog
agentActionMessageLog = AgentActionMessageLog

-- | One executed agent action and the observation it returned.
data AgentStep = AgentStep
  { stepAction :: !AgentAction
  -- ^ The action the agent took.
  , stepObservation :: !Value
  -- ^ The observation the action returned.
  }
  deriving stock (Eq, Show)

-- | Build an agent step from the action it ran and the observation it returned.
agentStep :: AgentAction -> Value -> AgentStep
agentStep action observation =
  AgentStep
    { stepAction = action
    , stepObservation = observation
    }

-- | The return values of an agent and its log.
data AgentFinish = AgentFinish
  { finishReturnValues :: !(Map Text Value)
  -- ^ The values the agent returns.
  , finishLog :: !Text
  -- ^ The log that explains the finish.
  }
  deriving stock (Eq, Show)

-- | Build an agent finish from its return values and its log.
agentFinish :: Map Text Value -> Text -> AgentFinish
agentFinish values logText =
  AgentFinish
    { finishReturnValues = values
    , finishLog = logText
    }

-- | The LangChain identifier of an agent action.
instance LCSerializable AgentAction where
  lcId _ = ["langchain", "schema", "agent", "AgentAction"]
  lcIsSerializable _ = True

-- | The LangChain identifier of an agent finish.
instance LCSerializable AgentFinish where
  lcId _ = ["langchain", "schema", "agent", "AgentFinish"]
  lcIsSerializable _ = True
