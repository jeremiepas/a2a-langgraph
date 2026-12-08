-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The function message and its chunk, which carry a required name.
--
-- A function message passes the result of executing a function back to a
-- model. It adds the required @name@ of the executed function to the common
-- fields of 'BaseMessage'; the type name @function@ identifies it in JSON. The
-- chunk variant carries the same name under the type name
-- @FunctionMessageChunk@.
module LangChain.Core.Messages.Function
  ( FunctionMessage (..)
  , FunctionMessageChunk (..)
  , functionMessage
  , functionMessageType
  , functionMessageChunkType
  , functionMessageToJson
  , functionMessageFromJson
  , functionMessageChunkToJson
  , functionMessageChunkFromJson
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
  ( BaseMessage (..)
  , Content (..)
  , ContentNormalizable (..)
  , MessageError (..)
  , emptyBaseMessage
  , messageFromJson
  , messageToJson
  )

-- | The Python type name of a function message.
functionMessageType :: Text
functionMessageType = "function"

-- | The Python type name of a function message chunk.
functionMessageChunkType :: Text
functionMessageChunkType = "FunctionMessageChunk"

-- | A message that carries the result of an executed function.
data FunctionMessage = FunctionMessage
  { functionMessageBase :: !BaseMessage
  -- ^ The common fields of the message.
  , functionMessageName :: !Text
  -- ^ The name of the function that was executed.
  }
  deriving stock (Eq, Show)

-- | Build a function message from its function name and its content.
functionMessage :: Text -> Content -> FunctionMessage
functionMessage name content =
  FunctionMessage
    { functionMessageBase = emptyBaseMessage content
    , functionMessageName = name
    }

-- | A streamed fragment of a function message.
newtype FunctionMessageChunk = FunctionMessageChunk
  { functionChunkMessage :: FunctionMessage
  -- ^ The function message the chunk continues.
  }
  deriving stock (Eq, Show)

-- | The content normalisation view of the function message.
instance ContentNormalizable FunctionMessage where
  normalizableContent = normalizableContent . functionMessageBase
  withNormalizableContent value (FunctionMessage base name) =
    FunctionMessage (withNormalizableContent value base) name
  normalizableResponseMetadata = normalizableResponseMetadata . functionMessageBase
  withNormalizableResponseMetadata metadata (FunctionMessage base name) =
    FunctionMessage (withNormalizableResponseMetadata metadata base) name

-- | The content normalisation view of the function message chunk.
instance ContentNormalizable FunctionMessageChunk where
  normalizableContent = normalizableContent . functionChunkMessage
  withNormalizableContent value (FunctionMessageChunk message) =
    FunctionMessageChunk (withNormalizableContent value message)
  normalizableResponseMetadata = normalizableResponseMetadata . functionChunkMessage
  withNormalizableResponseMetadata metadata (FunctionMessageChunk message) =
    FunctionMessageChunk (withNormalizableResponseMetadata metadata message)

-- | The serializable declaration of the function message.
instance LCSerializable FunctionMessage where
  lcId _ = ["langchain_core", "messages", "function", "FunctionMessage"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (functionMessageToJson message)
  lcFromKwargs kwargs =
    case functionMessageFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | The serializable declaration of the function message chunk.
instance LCSerializable FunctionMessageChunk where
  lcId _ = ["langchain_core", "messages", "function", "FunctionMessageChunk"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (functionMessageChunkToJson message)
  lcFromKwargs kwargs =
    case functionMessageChunkFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | Write a function message as the Python @{type, data}@ envelope.
functionMessageToJson :: FunctionMessage -> Value
functionMessageToJson message =
  messageToJson
    ( (functionMessageBase message)
        { messageName = Just (functionMessageName message)
        }
    )
    functionMessageType

-- | Read a function message from its Python @{type, data}@ envelope.
functionMessageFromJson :: Value -> Either MessageError FunctionMessage
functionMessageFromJson value = do
  base <- messageFromJson value
  name <- readFunctionName base
  pure
    FunctionMessage
      { functionMessageBase = base
      , functionMessageName = name
      }

-- | Write a function message chunk as the Python @{type, data}@ envelope.
functionMessageChunkToJson :: FunctionMessageChunk -> Value
functionMessageChunkToJson (FunctionMessageChunk message) =
  messageToJson
    ( (functionMessageBase message)
        { messageName = Just (functionMessageName message)
        }
    )
    functionMessageChunkType

-- | Read a function message chunk from its Python @{type, data}@ envelope.
functionMessageChunkFromJson :: Value -> Either MessageError FunctionMessageChunk
functionMessageChunkFromJson =
  fmap FunctionMessageChunk . functionMessageFromJson

-- | Read the required function name from the common fields.
readFunctionName :: BaseMessage -> Either MessageError Text
readFunctionName base =
  case messageName base of
    Just name -> Right name
    Nothing ->
      Left
        MessageError
          { messageErrorText =
              "functionMessageFromJson: the name field is missing"
          }
