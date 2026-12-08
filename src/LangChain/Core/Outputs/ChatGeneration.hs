-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
{-# OPTIONS_GHC -Wno-orphans #-}

-- | The chat generation result type, with its LangChain serialization
-- identity.
--
-- This module ports @libs/core/langchain_core/outputs/chat_generation.py@ of
-- @langchain-core@ 1.8.6. A 'ChatGeneration' is the result of a chat model: it
-- holds the generated message, the raw provider information and the text of the
-- message. The text is computed when the generation is built, following the
-- Python @set_text@ validator.
module LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration (..)
  -- ^ A single chat generation result.
  , chatGeneration
  -- ^ Build a chat generation and derive its text from the message.
  , chatGenerationToJson
  -- ^ Write a chat generation in its Python JSON form.
  , chatGenerationFromJson
  -- ^ Read a chat generation from its Python JSON form.
  , ChatGenerationChunk (..)
  -- ^ One piece of a chat generation, concatenated with the other pieces.
  , chatGenerationChunkToJson
  -- ^ Write a chat generation chunk in its Python JSON form.
  , chatGenerationChunkFromJson
  -- ^ Read a chat generation chunk from its Python JSON form.
  , addChatGenerationChunk
  -- ^ Concatenate two chat generation chunks.
  , mergeChatGenerationChunks
  -- ^ Merge a list of chat generation chunks.
  ) where

import Control.Monad (foldM)
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Load.Serializable
  ( LCSerializable (..)
  , LoadError (..)
  , lcFieldsFromEnvelope
  , loadedObjectValue
  )
import LangChain.Core.Messages
  ( Content (..)
  , Message
  , MessageChunk
  , MessageError
  , addMessageChunk
  , contentBlockToValue
  , messageChunkToMessage
  , messageContent
  , messageFromValue
  , messageText
  , messageToChunk
  , messageToValue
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
isLegacyBlock (Object obj) =
  KeyMap.member "text" obj && not (hasType obj)
isLegacyBlock _ = False

-- | Whether a JSON object has a non-null @type@ member.
hasType :: KeyMap.KeyMap Value -> Bool
hasType obj = case KeyMap.lookup "type" obj of
  Nothing -> False
  Just Null -> False
  Just _ -> True

-- | The legacy text of a block list.
legacyContentText :: [Value] -> Text
legacyContentText = Text.concat . map legacyBlockText

-- | The text one block contributes in the legacy branch.
legacyBlockText :: Value -> Text
legacyBlockText (String text) = text
legacyBlockText (Object obj)
  | isLegacyBlock (Object obj) = textMember obj
  | lookupString "type" obj == Just "text" = textMember obj
  | otherwise = ""
legacyBlockText _ = ""

-- | The @text@ member of a JSON object, or the empty text.
textMember :: KeyMap.KeyMap Value -> Text
textMember obj = case KeyMap.lookup "text" obj of
  Just (String text) -> text
  _ -> ""

-- | Look a string member up in a JSON object.
lookupString :: Key -> KeyMap.KeyMap Value -> Maybe Text
lookupString key obj = case KeyMap.lookup key obj of
  Just (String value) -> Just value
  _ -> Nothing

-- | Write a chat generation in its Python JSON form.
--
-- The text, the message and the @type@ literal are always written, and
-- @generation_info@ is written only when it is present, following
-- @_is_field_useful@.
chatGenerationToJson :: ChatGeneration -> Value
chatGenerationToJson generation =
  object
    ( [ "text" .= chatGenerationText generation
      , "message" .= messageToValue (chatGenerationMessage generation)
      , "type" .= ("ChatGeneration" :: Text)
      ]
        <> maybe
          []
          (\info -> ["generation_info" .= info])
          (chatGenerationInfo generation)
    )

-- | Read a chat generation from its Python JSON form.
chatGenerationFromJson :: Value -> Either LoadError ChatGeneration
chatGenerationFromJson (Object fields) = do
  text <- requireText "text" fields
  messageValue <- requireMember "message" fields
  message <-
    maybe
      (Left (LCInvalidShape "message"))
      Right
      (messageFromValue messageValue)
  info <- objectInfo fields
  Right (ChatGeneration message info text)
chatGenerationFromJson _ = Left (LCInvalidShape "ChatGeneration")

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

-- | Write a chat generation chunk in its Python JSON form.
chatGenerationChunkToJson :: ChatGenerationChunk -> Value
chatGenerationChunkToJson chunk =
  object
    ( [ "message"
          .= messageToValue
            (messageChunkToMessage (chatGenerationChunkMessage chunk))
      , "type" .= ("ChatGenerationChunk" :: Text)
      ]
        <> maybe
          []
          (\info -> ["generation_info" .= info])
          (chatGenerationChunkInfo chunk)
    )

-- | Read a chat generation chunk from its Python JSON form.
chatGenerationChunkFromJson :: Value -> Either LoadError ChatGenerationChunk
chatGenerationChunkFromJson (Object fields) = do
  messageValue <- requireMember "message" fields
  message <-
    maybe
      (Left (LCInvalidShape "message"))
      Right
      (messageFromValue messageValue)
  chunk <-
    maybe
      (Left (LCInvalidShape "message"))
      Right
      (messageToChunk message)
  info <- objectInfo fields
  Right (ChatGenerationChunk chunk info)
chatGenerationChunkFromJson _ = Left (LCInvalidShape "ChatGenerationChunk")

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

-- | Read the optional @generation_info@ map of a JSON object.
objectInfo :: KeyMap.KeyMap Value -> Either LoadError (Maybe (Map Text Value))
objectInfo fields = case KeyMap.lookup "generation_info" fields of
  Nothing -> Right Nothing
  Just Null -> Right Nothing
  Just (Object values) ->
    Right
      ( Just
          ( Map.fromList
              [ (Key.toText key, value)
              | (key, value) <- KeyMap.toList values
              ]
          )
      )
  Just _ -> Left (LCInvalidShape "generation_info")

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
  lcId _ = ["langchain_core", "outputs", "chat_generation", "ChatGeneration"]
  lcIsSerializable _ = True
  lcToKwargs generation = lcFieldsFromEnvelope (chatGenerationToJson generation)
  lcFromKwargs kwargs = chatGenerationFromJson (loadedObjectValue kwargs)

-- | The LangChain identifier of a chat generation chunk.
instance LCSerializable ChatGenerationChunk where
  lcId _ = ["langchain_core", "outputs", "chat_generation", "ChatGenerationChunk"]
  lcIsSerializable _ = True
  lcToKwargs chunk = lcFieldsFromEnvelope (chatGenerationChunkToJson chunk)
  lcFromKwargs kwargs = chatGenerationChunkFromJson (loadedObjectValue kwargs)
