-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The message surface the output types need.
--
-- This is the small part of @LangChain.Core.Messages@ that
-- @LangChain.Core.Outputs.ChatGeneration@ reads: a message content, the common
-- message record fields, an assistant message and the two text readings. The
-- full message layer is ported by @a2a-langgraph-core-messages@; this module
-- keeps the output types compilable until that change is merged and matches
-- the names that change exposes.
module LangChain.Core.Messages
  ( Content (..)
  , contentToValue
  , contentFromValue
  , BaseMessage (..)
  , AIMessage (..)
  , aiMessage
  , Message (..)
  , messageBase
  , messageContent
  , messageText
  ) where

import Data.Aeson (Value (..), toJSON)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text

-- | The content of a message.
--
-- Python stores either a string or a list of strings and objects. The port
-- keeps the same two arms; a block is the raw JSON value until the typed
-- content blocks of @a2a-langgraph-core-content-blocks@ are available.
data Content
  = TextContent !Text
  -- ^ A message whose content is one text.
  | BlockContent ![Value]
  -- ^ A message whose content is an ordered list of JSON blocks.
  deriving stock (Eq, Show)

-- | Write a content in the Python JSON form.
--
-- A text is written as a JSON string and a block list as a JSON array.
contentToValue :: Content -> Value
contentToValue (TextContent text) = String text
contentToValue (BlockContent blocks) = toJSON blocks

-- | Read the Python JSON form of a content.
--
-- A JSON string becomes 'TextContent', a JSON array becomes 'BlockContent' and
-- any other value is kept as a text block after being rendered as text when
-- possible.
contentFromValue :: Value -> Content
contentFromValue (String text) = TextContent text
contentFromValue (Array values) = BlockContent (toList values)
contentFromValue value = TextContent (valueText value)

-- | The fields every message carries.
--
-- The additional data and the response metadata default to an empty object and
-- the name and identifier are optional, following the Python @BaseMessage@.
data BaseMessage = BaseMessage
  { baseMessageContent :: !Content
  -- ^ The content of the message.
  , baseMessageAdditionalKwargs :: !(Map Text Value)
  -- ^ Additional provider data, an empty map when absent.
  , baseMessageResponseMetadata :: !(Map Text Value)
  -- ^ The response metadata, an empty map when absent.
  , baseMessageName :: !(Maybe Text)
  -- ^ The optional name of the message.
  , baseMessageId :: !(Maybe Text)
  -- ^ The optional identifier of the message.
  }
  deriving stock (Eq, Show)

-- | An assistant message.
data AIMessage = AIMessage
  { aiMessageBase :: !BaseMessage
  -- ^ The common message fields.
  }
  deriving stock (Eq, Show)

-- | Build an assistant message from its content.
aiMessage :: Content -> AIMessage
aiMessage content =
  AIMessage
    BaseMessage
      { baseMessageContent = content
      , baseMessageAdditionalKwargs = Map.empty
      , baseMessageResponseMetadata = Map.empty
      , baseMessageName = Nothing
      , baseMessageId = Nothing
      }

-- | A message of any type.
--
-- Only the assistant arm is needed by the output types; the other arms are
-- added by @a2a-langgraph-core-messages@.
data Message
  = AI !AIMessage
  -- ^ An assistant message.
  deriving stock (Eq, Show)

-- | Read the common fields of a message.
messageBase :: Message -> BaseMessage
messageBase (AI message) = aiMessageBase message

-- | Read the content of a message.
messageContent :: Message -> Content
messageContent = baseMessageContent . messageBase

-- | Read the text of a message.
--
-- A text content is returned unchanged. For a block list the text values of the
-- @text@ blocks are joined and every other block contributes nothing, which is
-- the standard block reading of the Python @BaseMessage.text@.
messageText :: Message -> Text
messageText = standardContentText . messageContent

-- | The standard text of a content.
standardContentText :: Content -> Text
standardContentText (TextContent text) = text
standardContentText (BlockContent blocks) = Text.concat (map standardBlockText blocks)

-- | The text one block contributes in the standard reading.
standardBlockText :: Value -> Text
standardBlockText (String text) = text
standardBlockText (Object object)
  | lookupString "type" object == Just "text" = maybe "" id (lookupString "text" object)
  | otherwise = ""
standardBlockText _ = ""

-- | Render a JSON value as text when it is a string.
valueText :: Value -> Text
valueText (String text) = text
valueText _ = ""

-- | Look a string member up in a JSON object.
lookupString :: Key -> KeyMap.KeyMap Value -> Maybe Text
lookupString key object = case KeyMap.lookup key object of
  Just (String value) -> Just value
  _ -> Nothing
