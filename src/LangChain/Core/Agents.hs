-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
{-# OPTIONS_GHC -Wno-orphans #-}

-- | The agent action and finish records, with their LangChain serialization
-- identity.
--
-- This module ports the serializable records of
-- @libs/core/langchain_core/agents.py@ of @langchain-core@ 1.8.6. An
-- 'AgentAction' is the tool call an agent decides to make, an
-- 'AgentActionMessageLog' keeps the chat messages that produced one, and an
-- 'AgentFinish' carries the values an agent returns.
module LangChain.Core.Agents
  ( AgentAction (..)
  -- ^ A tool call decided by an agent, with its tool, input and log.
  , agentAction
  -- ^ Build an agent action from its tool, input and log.
  , AgentActionMessageLog (..)
  -- ^ An agent action that keeps the messages that produced it.
  , agentActionMessageLog
  -- ^ Build an agent action message log from its tool, input, log and messages.
  , AgentFinish (..)
  -- ^ The return values of an agent and its log.
  , agentFinish
  -- ^ Build an agent finish from its return values and log.
  ) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Load.Serializable
  ( LCSerializable (..)
  , LoadError (..)
  , lcFieldsFromEnvelope
  , loadedObjectValue
  )
import LangChain.Core.Messages
  ( Message
  , messageFromValue
  , messageToValue
  )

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
-- The messages reconstruct the conversation history a chat model saw when it
-- decided the action. The tool, its input and the log are kept beside the
-- messages, following the Python @AgentActionMessageLog@.
data AgentActionMessageLog = AgentActionMessageLog
  { actionMessageLogTool :: !Text
  -- ^ The name of the tool to execute.
  , actionMessageLogToolInput :: !Value
  -- ^ The input passed to the tool.
  , actionMessageLogLog :: !Text
  -- ^ The log that explains the action.
  , actionMessageLogMessages :: ![Message]
  -- ^ The messages that produced the action.
  }
  deriving stock (Eq, Show)

-- | Build an agent action message log from its tool, input, log and messages.
agentActionMessageLog :: Text -> Value -> Text -> [Message] -> AgentActionMessageLog
agentActionMessageLog tool input logText messages =
  AgentActionMessageLog
    { actionMessageLogTool = tool
    , actionMessageLogToolInput = input
    , actionMessageLogLog = logText
    , actionMessageLogMessages = messages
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

-- | Write an agent action in its Python JSON form.
agentActionToJson :: AgentAction -> Value
agentActionToJson action =
  object
    [ "tool" .= actionTool action
    , "tool_input" .= actionToolInput action
    , "log" .= actionLog action
    , "type" .= ("AgentAction" :: Text)
    ]

-- | Read an agent action from its Python JSON form.
agentActionFromJson :: Value -> Either LoadError AgentAction
agentActionFromJson (Object fields) = do
  tool <- requireText "tool" fields
  input <- requireMember "tool_input" fields
  logText <- requireText "log" fields
  Right (AgentAction tool input logText)
agentActionFromJson _ = Left (LCInvalidShape "AgentAction")

-- | Write an agent action message log in its Python JSON form.
agentActionMessageLogToJson :: AgentActionMessageLog -> Value
agentActionMessageLogToJson action =
  object
    [ "tool" .= actionMessageLogTool action
    , "tool_input" .= actionMessageLogToolInput action
    , "log" .= actionMessageLogLog action
    , "message_log" .= map messageToValue (actionMessageLogMessages action)
    , "type" .= ("AgentActionMessageLog" :: Text)
    ]

-- | Read an agent action message log from its Python JSON form.
agentActionMessageLogFromJson :: Value -> Either LoadError AgentActionMessageLog
agentActionMessageLogFromJson (Object fields) = do
  tool <- requireText "tool" fields
  input <- requireMember "tool_input" fields
  logText <- requireText "log" fields
  messages <- case KeyMap.lookup "message_log" fields of
    Nothing -> Right []
    Just (Array values) -> traverse decodeMessage (toList values)
    Just _ -> Left (LCInvalidShape "message_log")
  Right (agentActionMessageLog tool input logText messages)
agentActionMessageLogFromJson _ = Left (LCInvalidShape "AgentActionMessageLog")

-- | Read one message of an agent action message log.
decodeMessage :: Value -> Either LoadError Message
decodeMessage value =
  maybe
    (Left (LCInvalidShape "message_log"))
    Right
    (messageFromValue value)

-- | Write an agent finish in its Python JSON form.
agentFinishToJson :: AgentFinish -> Value
agentFinishToJson finish =
  object
    [ "return_values" .= finishReturnValues finish
    , "log" .= finishLog finish
    , "type" .= ("AgentFinish" :: Text)
    ]

-- | Read an agent finish from its Python JSON form.
agentFinishFromJson :: Value -> Either LoadError AgentFinish
agentFinishFromJson (Object fields) = do
  values <- objectValueMap fields
  logText <- requireText "log" fields
  Right (AgentFinish values logText)
agentFinishFromJson _ = Left (LCInvalidShape "AgentFinish")

-- | Read a required text member of a JSON object.
requireText :: Text -> KeyMap.KeyMap Value -> Either LoadError Text
requireText name fields = case KeyMap.lookup (Key.fromText name) fields of
  Just (String text) -> Right text
  _ -> Left (LCInvalidShape name)

-- | Read a required member of a JSON object.
requireMember :: Text -> KeyMap.KeyMap Value -> Either LoadError Value
requireMember name fields = case KeyMap.lookup (Key.fromText name) fields of
  Just value -> Right value
  Nothing -> Left (LCInvalidShape name)

-- | Read the required @return_values@ map of a JSON object.
objectValueMap :: KeyMap.KeyMap Value -> Either LoadError (Map Text Value)
objectValueMap fields = case KeyMap.lookup "return_values" fields of
  Just (Object values) ->
    Right
      ( Map.fromList
          [ (Key.toText key, value)
          | (key, value) <- KeyMap.toList values
          ]
      )
  _ -> Left (LCInvalidShape "return_values")

-- | The LangChain identifier of an agent action.
instance LCSerializable AgentAction where
  lcId _ = ["langchain_core", "agents", "AgentAction"]
  lcIsSerializable _ = True
  lcToKwargs action = lcFieldsFromEnvelope (agentActionToJson action)
  lcFromKwargs kwargs = agentActionFromJson (loadedObjectValue kwargs)

-- | The LangChain identifier of an agent action message log.
instance LCSerializable AgentActionMessageLog where
  lcId _ = ["langchain_core", "agents", "AgentActionMessageLog"]
  lcIsSerializable _ = True
  lcToKwargs action = lcFieldsFromEnvelope (agentActionMessageLogToJson action)
  lcFromKwargs kwargs = agentActionMessageLogFromJson (loadedObjectValue kwargs)

-- | The LangChain identifier of an agent finish.
instance LCSerializable AgentFinish where
  lcId _ = ["langchain_core", "agents", "AgentFinish"]
  lcIsSerializable _ = True
  lcToKwargs finish = lcFieldsFromEnvelope (agentFinishToJson finish)
  lcFromKwargs kwargs = agentFinishFromJson (loadedObjectValue kwargs)
