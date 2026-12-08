-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
{-# OPTIONS_GHC -Wno-dodgy-exports -Wno-duplicate-exports -Wno-unused-imports #-}
-- | The message layer of the library.
--
-- This umbrella module re-exports the common message record, the message and
-- chunk types, tool calls and usage metadata, the notification metadata, the
-- nested merge rules and the conversation utilities. The umbrella only
-- re-exports; the definitions live in the modules below it.
module LangChain.Core.Messages
  ( module LangChain.Core.Messages.AI
  , module LangChain.Core.Messages.Base
  , module LangChain.Core.Messages.Chat
  , module LangChain.Core.Messages.Content
  , module LangChain.Core.Messages.Function
  , module LangChain.Core.Messages.Human
  , module LangChain.Core.Messages.Merge
  , module LangChain.Core.Messages.Modifier
  , module LangChain.Core.Messages.Notification
  , module LangChain.Core.Messages.System
  , module LangChain.Core.Messages.Tool
  , module LangChain.Core.Messages.Types
  , module LangChain.Core.Messages.Usage
  , module LangChain.Core.Messages.Utils
  , aiMessage
  , aiMessageChunk
  , humanMessage
  , humanMessageChunk
  , systemMessage
  , messageFromValue
  , messageToValue
  , messageTypeName
  , usageMetadataFromValue
  , usageMetadataToValue
  , messageUsageMetadata
  ) where

import Data.Aeson (Value)
import Data.Text (Text)
import LangChain.Core.Messages.AI
-- The base error type is exported; the tool status constructor is
-- 'MessageStatusError', so the two no longer collide.
-- The common-record field selectors below are hidden for the same reason: the
-- 'Types' accessors read the same fields from the union and carry the names the
-- graph layer uses. The tool call and the tool status are likewise taken from
-- 'Types', which re-exports them, so an importer of this umbrella sees one set
-- of names that the state-graph layer can adopt by changing only its import.
-- The chunk adapter is hidden from 'Utils' and taken from 'Types', where the
-- streaming layer can reach it beside the message and chunk sums.
import LangChain.Core.Messages.Base
  hiding
    ( messageAdditionalKwargs
    , messageContent
    , messageFromJson
    , messageId
    , messageName
    , messageResponseMetadata
    , messageText
    )
import LangChain.Core.Messages.Chat
import LangChain.Core.Messages.Content
import LangChain.Core.Messages.Function
import LangChain.Core.Messages.Human
import LangChain.Core.Messages.Merge
import LangChain.Core.Messages.Modifier
import LangChain.Core.Messages.Notification
import LangChain.Core.Messages.System
import LangChain.Core.Messages.Tool
  hiding
    ( MessageStatus
    , ToolCall
    )
import LangChain.Core.Messages.Types
import LangChain.Core.Messages.Usage
import LangChain.Core.Messages.Utils
  hiding
    ( messageChunkToMessage
    )

-- | Build a human message from its content.
humanMessage :: Content -> HumanMessage
humanMessage content = HumanMessage (emptyBaseMessage content)

-- | Build a human message chunk from its content.
humanMessageChunk :: Content -> HumanMessageChunk
humanMessageChunk content = HumanMessageChunk (humanMessage content)

-- | Build a system message from its content.
systemMessage :: Content -> SystemMessage
systemMessage content = SystemMessage (emptyBaseMessage content)

-- | Build an AI message from its content.
aiMessage :: Content -> AIMessage
aiMessage content = newAIMessage (emptyBaseMessage content) [] [] Nothing

-- | Build an AI message chunk from its content.
aiMessageChunk :: Content -> AIMessageChunk
aiMessageChunk content = newAIMessageChunk (aiMessage content) [] Nothing

-- | The Python type name of a message.
messageTypeName :: Message -> Text
messageTypeName = messageType

-- | Read a message from its Python JSON value.
messageFromValue :: Value -> Maybe Message
messageFromValue = either (const Nothing) Just . messageFromJson

-- | Write a message in its Python JSON form.
messageToValue :: Message -> Value
messageToValue (MessageHuman message) = humanMessageToJson message
messageToValue (MessageSystem message) = systemMessageToJson message
messageToValue (MessageAI message) = aiMessageToJson message
messageToValue (MessageTool message) = toolMessageToJson message
messageToValue (MessageChat message) = chatMessageToJson message
messageToValue (MessageFunction message) = functionMessageToJson message
messageToValue (MessageRemove message) = removeMessageToJson message

-- | Read usage metadata from its Python JSON value.
usageMetadataFromValue :: Value -> Maybe UsageMetadata
usageMetadataFromValue = either (const Nothing) Just . usageMetadataFromJson

-- | Write usage metadata in its Python JSON form.
usageMetadataToValue :: UsageMetadata -> Value
usageMetadataToValue = usageMetadataToJson

-- | Read the usage metadata of a message.
messageUsageMetadata :: Message -> Maybe UsageMetadata
messageUsageMetadata (MessageAI message) = aiUsageMetadata message
messageUsageMetadata _ = Nothing
