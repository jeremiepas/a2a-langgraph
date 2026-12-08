-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The chat message and its chunk, which carry a required role.
--
-- A chat message is a message whose speaker is an arbitrary role text. It adds
-- the required @role@ key to the common fields of 'BaseMessage'; the type name
-- @chat@ identifies it in JSON. The chunk variant carries the same role under
-- the type name @ChatMessageChunk@.
module LangChain.Core.Messages.Chat
  ( ChatMessage (..)
  , ChatMessageChunk (..)
  , chatMessageType
  , chatMessageChunkType
  , chatMessageToJson
  , chatMessageFromJson
  , chatMessageChunkToJson
  , chatMessageChunkFromJson
  ) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import LangChain.Core.Load.Serializable
  ( LCSerializable (..)
  , LoadError (..)
  , lcFieldsFromEnvelope
  , loadedObjectValue
  )
import LangChain.Core.Messages.Base
  ( BaseMessage
  , ContentNormalizable (..)
  , MessageError (..)
  , messageFromJson
  , messageToObject
  )

-- | The Python type name of a chat message.
chatMessageType :: Text
chatMessageType = "chat"

-- | The Python type name of a chat message chunk.
chatMessageChunkType :: Text
chatMessageChunkType = "ChatMessageChunk"

-- | A message that carries the speaker it is assigned to.
data ChatMessage = ChatMessage
  { chatMessageBase :: !BaseMessage
  -- ^ The common fields of the message.
  , chatMessageRole :: !Text
  -- ^ The speaker or role of the message.
  }
  deriving stock (Eq, Show)

-- | A streamed fragment of a chat message.
newtype ChatMessageChunk = ChatMessageChunk
  { chatChunkMessage :: ChatMessage
  -- ^ The chat message the chunk continues.
  }
  deriving stock (Eq, Show)

-- | The content normalisation view of the chat message.
instance ContentNormalizable ChatMessage where
  normalizableContent = normalizableContent . chatMessageBase
  withNormalizableContent value (ChatMessage base role) =
    ChatMessage (withNormalizableContent value base) role
  normalizableResponseMetadata = normalizableResponseMetadata . chatMessageBase
  withNormalizableResponseMetadata metadata (ChatMessage base role) =
    ChatMessage (withNormalizableResponseMetadata metadata base) role

-- | The content normalisation view of the chat message chunk.
instance ContentNormalizable ChatMessageChunk where
  normalizableContent = normalizableContent . chatChunkMessage
  withNormalizableContent value (ChatMessageChunk message) =
    ChatMessageChunk (withNormalizableContent value message)
  normalizableResponseMetadata = normalizableResponseMetadata . chatChunkMessage
  withNormalizableResponseMetadata metadata (ChatMessageChunk message) =
    ChatMessageChunk (withNormalizableResponseMetadata metadata message)

-- | The serializable declaration of the chat message.
instance LCSerializable ChatMessage where
  lcId _ = ["langchain_core", "messages", "chat", "ChatMessage"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (chatMessageToJson message)
  lcFromKwargs kwargs =
    case chatMessageFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | The serializable declaration of the chat message chunk.
instance LCSerializable ChatMessageChunk where
  lcId _ = ["langchain_core", "messages", "chat", "ChatMessageChunk"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (chatMessageChunkToJson message)
  lcFromKwargs kwargs =
    case chatMessageChunkFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | Write a chat message as the Python @{type, data}@ envelope.
chatMessageToJson :: ChatMessage -> Value
chatMessageToJson = chatEnvelope chatMessageType

-- | Read a chat message from its Python @{type, data}@ envelope.
chatMessageFromJson :: Value -> Either MessageError ChatMessage
chatMessageFromJson value = do
  base <- messageFromJson value
  role <- readRole value
  pure
    ChatMessage
      { chatMessageBase = base
      , chatMessageRole = role
      }

-- | Write a chat message chunk as the Python @{type, data}@ envelope.
chatMessageChunkToJson :: ChatMessageChunk -> Value
chatMessageChunkToJson (ChatMessageChunk message) =
  chatEnvelope chatMessageChunkType message

-- | Read a chat message chunk from its Python @{type, data}@ envelope.
chatMessageChunkFromJson :: Value -> Either MessageError ChatMessageChunk
chatMessageChunkFromJson =
  fmap ChatMessageChunk . chatMessageFromJson

-- | Read the required @role@ field of a chat message.
readRole :: Value -> Either MessageError Text
readRole value =
  case dataField "role" value of
    Just (String role) -> Right role
    _ ->
      Left
        MessageError
          { messageErrorText =
              "chatMessageFromJson: the role field is missing or not text"
          }

-- | Write a chat message under the given type name as its Python envelope.
chatEnvelope :: Text -> ChatMessage -> Value
chatEnvelope messageType message =
  object
    [ "type" .= messageType
    , "data"
        .= insertField
          "role"
          (String (chatMessageRole message))
          (messageToObject (chatMessageBase message) messageType)
    ]

-- | Insert a field into the data object of an envelope.
insertField :: Key -> Value -> Value -> Value
insertField key value (Object fields) = Object (KeyMap.insert key value fields)
insertField _ _ value = value

-- | Read a field from the data object of an envelope or from a bare data object.
dataField :: Key -> Value -> Maybe Value
dataField key (Object envelope) =
  case KeyMap.lookup "data" envelope of
    Just (Object dataObject) -> KeyMap.lookup key dataObject
    _ -> KeyMap.lookup key envelope
dataField _ _ = Nothing
