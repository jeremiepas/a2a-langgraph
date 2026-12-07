-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The unified message and chunk types over every message constructor.
--
-- Python stores every message in one discriminated union and reads it through
-- the common @BaseMessage@ fields and a handful of helpers. This module closes
-- the hierarchy in the same way: 'Message' is the sum of the seven message
-- types, 'MessageChunk' the sum of the six chunk types, 'Role' names the
-- speaker and the generic accessors read a field from any constructor.
module LangChain.Core.Messages.Types
  ( Message (..)
  , MessageChunk (..)
  , Role (..)
  , MessageStatus (..)
  , messageType
  , messageId
  , messageName
  , messageContent
  , messageAdditionalKwargs
  , messageResponseMetadata
  , messageText
  , messageRole
  , messageToolCalls
  , messageInvalidToolCalls
  , messageToolCallId
  , messageStatus
  ) where

import Data.Aeson (Value)
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified LangChain.Core.Messages.AI as AI
import qualified LangChain.Core.Messages.Base as Base
import qualified LangChain.Core.Messages.Chat as Chat
import qualified LangChain.Core.Messages.Function as Function
import qualified LangChain.Core.Messages.Human as HumanModule
import qualified LangChain.Core.Messages.Modifier as Modifier
import qualified LangChain.Core.Messages.System as SystemModule
import LangChain.Core.Messages.Tool (InvalidToolCall, MessageStatus (..), ToolCall)
import qualified LangChain.Core.Messages.Tool as ToolModule

-- | A message of any concrete type.
--
-- The constructor names are prefixed with @Message@ so that they stay distinct
-- from the four role constructors and from the concrete records they wrap.
data Message
  = MessageHuman HumanModule.HumanMessage
  -- ^ A message from the user.
  | MessageSystem SystemModule.SystemMessage
  -- ^ A message that primes the behaviour of the model.
  | MessageAI !AI.AIMessage
  -- ^ A model response, with its tool calls and usage metadata.
  | MessageTool !ToolModule.ToolMessage
  -- ^ A message that answers a tool call.
  | MessageChat !Chat.ChatMessage
  -- ^ A message with an arbitrary speaker role.
  | MessageFunction !Function.FunctionMessage
  -- ^ A message that carries the result of a function.
  | MessageRemove !Modifier.RemoveMessage
  -- ^ A message that removes another message by its identifier.
  deriving stock (Eq, Show)

-- | A streamed fragment of any concrete message type.
data MessageChunk
  = HumanChunk HumanModule.HumanMessageChunk
  -- ^ A fragment of a human message.
  | SystemChunk SystemModule.SystemMessageChunk
  -- ^ A fragment of a system message.
  | AIChunk !AI.AIMessageChunk
  -- ^ A fragment of an AI message.
  | ToolChunk ToolModule.ToolMessageChunk
  -- ^ A fragment of a tool message.
  | ChatChunk Chat.ChatMessageChunk
  -- ^ A fragment of a chat message.
  | FunctionChunk Function.FunctionMessageChunk
  -- ^ A fragment of a function message.
  deriving stock (Eq, Show)

-- | The speaker of a message.
--
-- The four constructors the state-graph layer already uses are kept, and the
-- chat and function types add their own arms. A chat message carries its role
-- as text; a function message has no configurable speaker.
data Role
  = Human
  -- ^ A human message.
  | Assistant
  -- ^ An AI message.
  | System
  -- ^ A system message.
  | Tool
  -- ^ A tool message.
  | ChatRole !Text
  -- ^ The role text of a chat message.
  | FunctionRole
  -- ^ A function message.
  deriving stock (Eq, Ord, Show)

-- | The Python type name of a message.
messageType :: Message -> Text
messageType (MessageHuman _) = HumanModule.humanMessageType
messageType (MessageSystem _) = SystemModule.systemMessageType
messageType (MessageAI _) = AI.aiMessageType
messageType (MessageTool _) = ToolModule.toolMessageType
messageType (MessageChat _) = Chat.chatMessageType
messageType (MessageFunction _) = Function.functionMessageType
messageType (MessageRemove _) = Modifier.removeMessageType

-- | Read the optional identifier of a message.
messageId :: Message -> Maybe Text
messageId = Base.messageId . messageBase

-- | Read the optional name of a message.
messageName :: Message -> Maybe Text
messageName = Base.messageName . messageBase

-- | Read the content of a message.
messageContent :: Message -> Base.Content
messageContent = Base.messageContent . messageBase

-- | Read the additional data of a message.
messageAdditionalKwargs :: Message -> Map Text Value
messageAdditionalKwargs = Base.messageAdditionalKwargs . messageBase

-- | Read the response metadata of a message.
messageResponseMetadata :: Message -> Map Text Value
messageResponseMetadata = Base.messageResponseMetadata . messageBase

-- | Read the content of a message as one text.
messageText :: Message -> Text
messageText = Base.messageText . messageContent

-- | Read the speaker of a message.
--
-- A remove message has no speaker in Python. The accessor reports its type name
-- as a 'ChatRole' so that it stays total for every constructor.
messageRole :: Message -> Role
messageRole (MessageHuman _) = Human
messageRole (MessageSystem _) = System
messageRole (MessageAI _) = Assistant
messageRole (MessageTool _) = Tool
messageRole (MessageChat message) = ChatRole (Chat.chatMessageRole message)
messageRole (MessageFunction _) = FunctionRole
messageRole (MessageRemove _) = ChatRole Modifier.removeMessageType

-- | Read the valid tool calls of a message.
--
-- Only an AI message carries tool calls; every other constructor has none.
messageToolCalls :: Message -> [ToolCall]
messageToolCalls (MessageAI message) = AI.aiToolCalls message
messageToolCalls _ = []

-- | Read the invalid tool calls of a message.
--
-- Only an AI message carries invalid tool calls; every other constructor has
-- none.
messageInvalidToolCalls :: Message -> [InvalidToolCall]
messageInvalidToolCalls (MessageAI message) = AI.aiInvalidToolCalls message
messageInvalidToolCalls _ = []

-- | Read the identifier of the call a tool message answers.
--
-- Only a tool message carries a call identifier; every other constructor has
-- none.
messageToolCallId :: Message -> Maybe Text
messageToolCallId (MessageTool message) = Just (ToolModule.toolMessageCallId message)
messageToolCallId _ = Nothing

-- | Read the status of a message.
--
-- Only a tool message reports a status; every other constructor has none.
messageStatus :: Message -> Maybe MessageStatus
messageStatus (MessageTool message) = Just (ToolModule.toolMessageStatus message)
messageStatus _ = Nothing

-- | Read the common fields of a message.
--
-- Every concrete record wraps a 'Base.BaseMessage'. A remove message stores
-- only the identifier it removes, so the common fields are rebuilt with an
-- empty content and that identifier.
messageBase :: Message -> Base.BaseMessage
messageBase (MessageHuman message) = HumanModule.humanMessageBase message
messageBase (MessageSystem message) = SystemModule.systemMessageBase message
messageBase (MessageAI message) = AI.aiMessageBase message
messageBase (MessageTool message) = ToolModule.toolMessageBase message
messageBase (MessageChat message) = Chat.chatMessageBase message
messageBase (MessageFunction message) = Function.functionMessageBase message
messageBase (MessageRemove message) =
  Base.BaseMessage
    { Base.messageContent = Base.TextContent ""
    , Base.messageAdditionalKwargs = mempty
    , Base.messageResponseMetadata = mempty
    , Base.messageName = Nothing
    , Base.messageId = Just (Modifier.removeMessageId message)
    }
