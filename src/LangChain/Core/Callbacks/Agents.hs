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
-- an 'AgentFinish' carries the values an agent returns. The conversions turn
-- these records back into the messages of a conversation, and the serializable
-- identity is declared here for the serialization change.
module LangChain.Core.Callbacks.Agents
  ( AgentAction (..)
  -- ^ A tool call decided by an agent, with its tool, input and log.
  , agentAction
  -- ^ Build an agent action from its tool, input and log.
  , AgentActionMessageLog (..)
  -- ^ An agent action that keeps the messages that produced it.
  , agentActionMessageLog
  -- ^ Build an agent action message log from its messages.
  , agentActionMessageLogWithTool
  -- ^ Build an agent action message log from its tool and its messages.
  , AgentStep (..)
  -- ^ One agent action and the observation it returned.
  , agentStep
  -- ^ Build an agent step from its action and observation.
  , AgentFinish (..)
  -- ^ The return values of an agent and its log.
  , agentFinish
  -- ^ Build an agent finish from its return values and log.
  , AgentActionConvertible (..)
  -- ^ A record that can be converted to the messages of its agent action.
  , finishToMessages
  -- ^ Convert an agent finish to the AI message that holds its log.
  ) where

import Data.Aeson (Value (..), encode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import LangChain.Core.Load.Serializable (LCSerializable (..))
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , aiMessage
  , functionMessage
  , humanMessage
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
-- decided the action. The optional tool records the tool the action asks for,
-- which names the function message of an observation.
data AgentActionMessageLog = AgentActionMessageLog
  { actionMessages :: [Message]
  -- ^ The messages that produced the action.
  , actionMessageLogTool :: !(Maybe Text)
  -- ^ The tool the action asks for, when it is known.
  }
  deriving stock (Eq, Show)

-- | Build an agent action message log from the messages that produced it.
--
-- The tool of the action is left unknown; use 'agentActionMessageLogWithTool'
-- when the observation of the action must name its function message.
agentActionMessageLog :: [Message] -> AgentActionMessageLog
agentActionMessageLog messages =
  AgentActionMessageLog
    { actionMessages = messages
    , actionMessageLogTool = Nothing
    }

-- | Build an agent action message log from its tool and its messages.
agentActionMessageLogWithTool :: Text -> [Message] -> AgentActionMessageLog
agentActionMessageLogWithTool tool messages =
  AgentActionMessageLog
    { actionMessages = messages
    , actionMessageLogTool = Just tool
    }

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

-- | A record that can be converted back to the messages of an agent action.
--
-- A plain 'AgentAction' converts to the AI message that holds its log, and
-- its observation to a human message. An 'AgentActionMessageLog' converts to
-- the messages it kept, and its observation to a function message named after
-- the tool of the action.
class AgentActionConvertible a where
  -- | Convert an agent action to the messages that reconstruct it.
  --
  -- A plain action becomes one AI message holding its log; a message-log
  -- action returns exactly the messages it kept.
  actionToMessages :: a -> [Message]
  -- | Convert the observation of an agent action to the messages that carry it.
  --
  -- A plain action becomes one human message holding the observation as text,
  -- with a non-text observation rendered as JSON; a message-log action becomes
  -- one function message named after its tool.
  observationToMessages :: a -> Value -> [Message]

-- | The message that reconstructs a plain agent action.
instance AgentActionConvertible AgentAction where
  actionToMessages action =
    [MessageAI (aiMessage (TextContent (actionLog action)))]
  observationToMessages _ observation =
    [MessageHuman (humanMessage (TextContent (observationText observation)))]

-- | The messages that reconstruct a message-log agent action.
instance AgentActionConvertible AgentActionMessageLog where
  actionToMessages = actionMessages
  observationToMessages action observation =
    [ MessageFunction
        ( functionMessage
            (maybe "<unknown>" id (actionMessageLogTool action))
            (TextContent (observationText observation))
        )
    ]

-- | Convert an agent finish to the AI message that holds its log.
finishToMessages :: AgentFinish -> [Message]
finishToMessages finish =
  [MessageAI (aiMessage (TextContent (finishLog finish)))]

-- | Render an observation as the text of its message.
--
-- A text observation is used unchanged; every other value is rendered as its
-- JSON text, following the Python @json.dumps@ with its default separators.
observationText :: Value -> Text
observationText (String text) = text
observationText value = renderJson value

-- | Render a JSON value with a space after every comma and colon.
renderJson :: Value -> Text
renderJson (Object object) =
  "{"
    <> Text.intercalate
      ", "
      [ renderJson (String (Key.toText key)) <> ": " <> renderJson value
      | (key, value) <- KeyMap.toList object
      ]
    <> "}"
renderJson (Array values) =
  "[" <> Text.intercalate ", " (map renderJson (toList values)) <> "]"
renderJson value = encodeJson value

-- | Render a scalar JSON value in the compact Aeson form.
encodeJson :: Value -> Text
encodeJson value =
  TextEncoding.decodeUtf8
    (LazyByteString.toStrict (encode value))

-- | The LangChain identifier of an agent action.
instance LCSerializable AgentAction where
  lcId _ = ["langchain", "schema", "agent", "AgentAction"]
  lcIsSerializable _ = True

-- | The LangChain identifier of an agent finish.
instance LCSerializable AgentFinish where
  lcId _ = ["langchain", "schema", "agent", "AgentFinish"]
  lcIsSerializable _ = True
