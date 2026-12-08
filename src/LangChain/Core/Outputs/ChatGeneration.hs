{-# OPTIONS_GHC -Wno-orphans #-}

-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The chat generation result type.
--
-- This module ports @libs/core/langchain_core/outputs/chat_generation.py@ of
-- @langchain-core@ 1.8.6. A 'ChatGeneration' is the result of a chat model: it
-- holds the generated message, the raw provider information and the text of the
-- message. The text is computed when the generation is built, following the
-- Python @set_text@ validator.
module LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration (..)
  , chatGeneration
  , ChatGenerationChunk (..)
  , addChatGenerationChunk
  , mergeChatGenerationChunks
  ) where

import Control.Monad (foldM)
import Data.Aeson (Value (..))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Load.Serializable (LCSerializable (..))
import LangChain.Core.Messages
  ( Content (..)
  , Message
  , MessageChunk
  , MessageError
  , addMessageChunk
  , contentBlockToValue
  , messageContent
  , messageText
  )
import LangChain.Core.Outputs.Generation (mergeGenerationInfo)

-- | A single chat generation result.
--
-- A chat generation carries the message the provider produced, the raw
-- information the provider attached to it and the text of the message. The
-- information map is absent when the provider supplied none.
data ChatGeneration = ChatGeneration
  { chatGenerationMessage :: !Message
  -- ^ The message output by the chat model.
  , chatGenerationInfo :: !(Maybe (Map Text Value))
  -- ^ The raw provider information, if any.
  , chatGenerationText :: !Text
  -- ^ The text of the generated message.
  }
  deriving stock (Eq, Show)

-- | Build a chat generation and derive its text from the message.
--
-- This is the Python @ChatGeneration(message=...)@ constructor together with the
-- @set_text@ validator. A text content yields that text. A content block list
-- with no legacy block yields the standard message text. A list that holds a
-- legacy block, an object with a @text@ key and no @type@, uses the legacy
-- branch: the string elements and the text of the @text@ or @type@-less blocks
-- are joined, and every other block contributes nothing.
chatGeneration :: Message -> Maybe (Map Text Value) -> ChatGeneration
chatGeneration message info =
  ChatGeneration
    { chatGenerationMessage = message
    , chatGenerationInfo = info
    , chatGenerationText = chatGenerationTextFor message
    }

-- | Derive the text of a chat generation from its message.
chatGenerationTextFor :: Message -> Text
chatGenerationTextFor message =
  case messageContent message of
    TextContent _ -> messageText message
    BlockContent blocks
      | any (isLegacyBlock . contentBlockToValue) blocks ->
          legacyContentText (map contentBlockToValue blocks)
      | otherwise -> messageText message

-- | Whether a block is a legacy text block.
--
-- A legacy block is a JSON object with a @text@ member and no @type@ member, or
-- a @type@ member that is @null@.
isLegacyBlock :: Value -> Bool
isLegacyBlock (Object object) =
  KeyMap.member "text" object && not (hasType object)
isLegacyBlock _ = False

-- | Whether a JSON object has a non-null @type@ member.
hasType :: KeyMap.KeyMap Value -> Bool
hasType object = case KeyMap.lookup "type" object of
  Nothing -> False
  Just Null -> False
  Just _ -> True

-- | The legacy text of a block list.
legacyContentText :: [Value] -> Text
legacyContentText = Text.concat . map legacyBlockText

-- | The text one block contributes in the legacy branch.
legacyBlockText :: Value -> Text
legacyBlockText (String text) = text
legacyBlockText (Object object)
  | isLegacyBlock (Object object) = textMember object
  | lookupString "type" object == Just "text" = textMember object
  | otherwise = ""
legacyBlockText _ = ""

-- | The @text@ member of a JSON object, or the empty text.
textMember :: KeyMap.KeyMap Value -> Text
textMember object = case KeyMap.lookup "text" object of
  Just (String text) -> text
  _ -> ""

-- | Look a string member up in a JSON object.
lookupString :: Key -> KeyMap.KeyMap Value -> Maybe Text
lookupString key object = case KeyMap.lookup key object of
  Just (String value) -> Just value
  _ -> Nothing

-- | One piece of a chat generation, concatenated with the other pieces.
--
-- A chat generation chunk carries a message chunk and the raw provider
-- information of that piece, following the Python @ChatGenerationChunk@.
data ChatGenerationChunk = ChatGenerationChunk
  { chatGenerationChunkMessage :: !MessageChunk
  -- ^ The message chunk output by the chat model.
  , chatGenerationChunkInfo :: !(Maybe (Map Text Value))
  -- ^ The raw provider information of this piece, if any.
  }
  deriving stock (Eq, Show)

-- | Concatenate two chat generation chunks.
--
-- The messages concatenate with 'addMessageChunk' and the generation
-- information maps merge with 'mergeGenerationInfo', following the Python
-- @ChatGenerationChunk.__add__@. A message that cannot be merged is reported
-- as a 'MessageError'.
addChatGenerationChunk ::
  ChatGenerationChunk ->
  ChatGenerationChunk ->
  Either MessageError ChatGenerationChunk
addChatGenerationChunk left right = do
  message <-
    addMessageChunk
      (chatGenerationChunkMessage left)
      [ chatGenerationChunkMessage right
      ]
  pure
    ChatGenerationChunk
      { chatGenerationChunkMessage = message
      , chatGenerationChunkInfo =
          mergeGenerationInfo
            (chatGenerationChunkInfo left)
            (chatGenerationChunkInfo right)
      }

-- | Merge a list of chat generation chunks.
--
-- An empty list gives 'Nothing', a one-element list gives that chunk and a
-- longer list folds the chunks from left to right, following the Python
-- @merge_chat_generation_chunks@.
mergeChatGenerationChunks ::
  [ChatGenerationChunk] ->
  Either MessageError (Maybe ChatGenerationChunk)
mergeChatGenerationChunks [] = Right Nothing
mergeChatGenerationChunks (first : rest) =
  Just <$> foldM addChatGenerationChunk first rest

-- | The LangChain identifier of a chat generation.
instance LCSerializable ChatGeneration where
  lcId _ = ["langchain", "schema", "output", "ChatGeneration"]
  lcIsSerializable _ = True

-- | The LangChain identifier of a chat generation chunk.
instance LCSerializable ChatGenerationChunk where
  lcId _ = ["langchain", "schema", "output", "ChatGenerationChunk"]
  lcIsSerializable _ = True
