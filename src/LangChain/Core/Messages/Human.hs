-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The human message and its chunk.
--
-- A human message is the message a user sends to a model. It carries only the
-- common fields of 'BaseMessage'; the type name @human@ identifies it in JSON.
-- The chunk variant carries the same fields under the type name
-- @HumanMessageChunk@, so a streaming model can yield fragments of a human
-- message.
module LangChain.Core.Messages.Human
  ( HumanMessage (..)
  , HumanMessageChunk (..)
  , humanMessageType
  , humanMessageChunkType
  , humanMessageToJson
  , humanMessageFromJson
  , humanMessageChunkToJson
  , humanMessageChunkFromJson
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

-- | The Python type name of a human message.
humanMessageType :: Text
humanMessageType = "human"

-- | The Python type name of a human message chunk.
humanMessageChunkType :: Text
humanMessageChunkType = "HumanMessageChunk"

-- | A message from the user.
newtype HumanMessage = HumanMessage
  { humanMessageBase :: BaseMessage
  -- ^ The common fields of the message.
  }
  deriving stock (Eq, Show)

-- | A streamed fragment of a human message.
newtype HumanMessageChunk = HumanMessageChunk
  { humanChunkMessage :: HumanMessage
  -- ^ The human message the chunk continues.
  }
  deriving stock (Eq, Show)

-- | The content normalisation view of the human message.
instance ContentNormalizable HumanMessage where
  normalizableContent = normalizableContent . humanMessageBase
  withNormalizableContent value (HumanMessage message) =
    HumanMessage (withNormalizableContent value message)
  normalizableResponseMetadata = normalizableResponseMetadata . humanMessageBase
  withNormalizableResponseMetadata metadata (HumanMessage message) =
    HumanMessage (withNormalizableResponseMetadata metadata message)

-- | The content normalisation view of the human message chunk.
instance ContentNormalizable HumanMessageChunk where
  normalizableContent = normalizableContent . humanChunkMessage
  withNormalizableContent value (HumanMessageChunk message) =
    HumanMessageChunk (withNormalizableContent value message)
  normalizableResponseMetadata = normalizableResponseMetadata . humanChunkMessage
  withNormalizableResponseMetadata metadata (HumanMessageChunk message) =
    HumanMessageChunk (withNormalizableResponseMetadata metadata message)

-- | The serializable declaration of the human message.
instance LCSerializable HumanMessage where
  lcId _ = ["langchain_core", "messages", "human", "HumanMessage"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (humanMessageToJson message)
  lcFromKwargs kwargs =
    case humanMessageFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | The serializable declaration of the human message chunk.
instance LCSerializable HumanMessageChunk where
  lcId _ = ["langchain_core", "messages", "human", "HumanMessageChunk"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (humanMessageChunkToJson message)
  lcFromKwargs kwargs =
    case humanMessageChunkFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | Write a human message as the Python @{type, data}@ envelope.
humanMessageToJson :: HumanMessage -> Value
humanMessageToJson (HumanMessage message) =
  messageToJson message humanMessageType

-- | Read a human message from its Python @{type, data}@ envelope.
humanMessageFromJson :: Value -> Either MessageError HumanMessage
humanMessageFromJson = fmap HumanMessage . messageFromJson

-- | Write a human message chunk as the Python @{type, data}@ envelope.
humanMessageChunkToJson :: HumanMessageChunk -> Value
humanMessageChunkToJson (HumanMessageChunk (HumanMessage message)) =
  messageToJson message humanMessageChunkType

-- | Read a human message chunk from its Python @{type, data}@ envelope.
humanMessageChunkFromJson :: Value -> Either MessageError HumanMessageChunk
humanMessageChunkFromJson =
  fmap (HumanMessageChunk . HumanMessage) . messageFromJson
