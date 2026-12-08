-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The system message and its chunk.
--
-- A system message primes the behaviour of a model. It carries only the common
-- fields of 'BaseMessage'; the type name @system@ identifies it in JSON. The
-- chunk variant carries the same fields under the type name
-- @SystemMessageChunk@, so a streaming model can yield fragments of a system
-- message.
module LangChain.Core.Messages.System
  ( SystemMessage (..)
  , SystemMessageChunk (..)
  , systemMessageType
  , systemMessageChunkType
  , systemMessageToJson
  , systemMessageFromJson
  , systemMessageChunkToJson
  , systemMessageChunkFromJson
  ) where

import Data.Aeson (Value)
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
  , messageToJson
  )

-- | The Python type name of a system message.
systemMessageType :: Text
systemMessageType = "system"

-- | The Python type name of a system message chunk.
systemMessageChunkType :: Text
systemMessageChunkType = "SystemMessageChunk"

-- | A message that primes the behaviour of the model.
newtype SystemMessage = SystemMessage
  { systemMessageBase :: BaseMessage
  -- ^ The common fields of the message.
  }
  deriving stock (Eq, Show)

-- | A streamed fragment of a system message.
newtype SystemMessageChunk = SystemMessageChunk
  { systemChunkMessage :: SystemMessage
  -- ^ The system message the chunk continues.
  }
  deriving stock (Eq, Show)

-- | The content normalisation view of the system message.
instance ContentNormalizable SystemMessage where
  normalizableContent = normalizableContent . systemMessageBase
  withNormalizableContent value (SystemMessage message) =
    SystemMessage (withNormalizableContent value message)
  normalizableResponseMetadata = normalizableResponseMetadata . systemMessageBase
  withNormalizableResponseMetadata metadata (SystemMessage message) =
    SystemMessage (withNormalizableResponseMetadata metadata message)

-- | The content normalisation view of the system message chunk.
instance ContentNormalizable SystemMessageChunk where
  normalizableContent = normalizableContent . systemChunkMessage
  withNormalizableContent value (SystemMessageChunk message) =
    SystemMessageChunk (withNormalizableContent value message)
  normalizableResponseMetadata = normalizableResponseMetadata . systemChunkMessage
  withNormalizableResponseMetadata metadata (SystemMessageChunk message) =
    SystemMessageChunk (withNormalizableResponseMetadata metadata message)

-- | The serializable declaration of the system message.
instance LCSerializable SystemMessage where
  lcId _ = ["langchain_core", "messages", "system", "SystemMessage"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (systemMessageToJson message)
  lcFromKwargs kwargs =
    case systemMessageFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | The serializable declaration of the system message chunk.
instance LCSerializable SystemMessageChunk where
  lcId _ = ["langchain_core", "messages", "system", "SystemMessageChunk"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (systemMessageChunkToJson message)
  lcFromKwargs kwargs =
    case systemMessageChunkFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | Write a system message as the Python @{type, data}@ envelope.
systemMessageToJson :: SystemMessage -> Value
systemMessageToJson (SystemMessage message) =
  messageToJson message systemMessageType

-- | Read a system message from its Python @{type, data}@ envelope.
systemMessageFromJson :: Value -> Either MessageError SystemMessage
systemMessageFromJson = fmap SystemMessage . messageFromJson

-- | Write a system message chunk as the Python @{type, data}@ envelope.
systemMessageChunkToJson :: SystemMessageChunk -> Value
systemMessageChunkToJson (SystemMessageChunk (SystemMessage message)) =
  messageToJson message systemMessageChunkType

-- | Read a system message chunk from its Python @{type, data}@ envelope.
systemMessageChunkFromJson :: Value -> Either MessageError SystemMessageChunk
systemMessageChunkFromJson =
  fmap (SystemMessageChunk . SystemMessage) . messageFromJson
