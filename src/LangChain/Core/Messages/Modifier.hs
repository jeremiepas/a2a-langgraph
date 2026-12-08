-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The remove message, which names the message it removes.
--
-- A remove message does not carry content: it only names the identifier of the
-- message a graph update removes. The type name @remove@ identifies it in JSON,
-- and the writer always emits an empty content, following the Python
-- @RemoveMessage@.
module LangChain.Core.Messages.Modifier
  ( RemoveMessage (..)
  , removeMessageType
  , newRemoveMessage
  , removeMessage
  , removeMessageFromBase
  , removeMessageToJson
  , removeMessageFromJson
  ) where

import Data.Aeson (Value (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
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
  , messageFromJson
  , messageToJson
  )

-- | The Python type name of a remove message.
removeMessageType :: Text
removeMessageType = "remove"

-- | A message that removes another message by its identifier.
data RemoveMessage = RemoveMessage
  { removeMessageId :: !Text
  -- ^ The identifier of the message to remove.
  }
  deriving stock (Eq, Show)

-- | The content normalisation view of the remove message.
--
-- A remove message always has an empty content and no response metadata, so
-- the content and metadata writers leave it unchanged.
instance ContentNormalizable RemoveMessage where
  normalizableContent _ = String ""
  withNormalizableContent _ message = message
  normalizableResponseMetadata _ = Map.empty
  withNormalizableResponseMetadata _ message = message

-- | The serializable declaration of the remove message.
instance LCSerializable RemoveMessage where
  lcId _ = ["langchain_core", "messages", "modifier", "RemoveMessage"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (removeMessageToJson message)
  lcFromKwargs kwargs =
    case removeMessageFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | Build a remove message for a required identifier.
--
-- The content of a remove message is always empty, so this constructor takes
-- only the identifier of the message to remove.
newRemoveMessage :: Text -> RemoveMessage
newRemoveMessage = RemoveMessage

-- | Build a remove message, refusing any non-empty content.
--
-- An empty text or an empty block list is accepted and discarded, because the
-- written message always has an empty content. Any other content fails with
-- the Python error, matching @RemoveMessage@'s constructor.
removeMessage :: Text -> Content -> Either MessageError RemoveMessage
removeMessage identifier content
  | isEmptyContent content = Right (RemoveMessage identifier)
  | otherwise = Left contentUnsupported

-- | Build a remove message from its common fields.
--
-- The identifier is required and the content must be empty. The other common
-- fields are accepted but not stored, because a remove message only names the
-- message it removes.
removeMessageFromBase :: BaseMessage -> Either MessageError RemoveMessage
removeMessageFromBase base
  | not (isEmptyContent (messageContent base)) = Left contentUnsupported
  | otherwise =
      case messageId base of
        Just identifier -> Right (RemoveMessage identifier)
        Nothing -> Left missingIdentifier

-- | Write a remove message as the Python @{type, data}@ envelope.
removeMessageToJson :: RemoveMessage -> Value
removeMessageToJson (RemoveMessage identifier) =
  messageToJson (baseMessage identifier) removeMessageType

-- | Read a remove message from its Python @{type, data}@ envelope.
removeMessageFromJson :: Value -> Either MessageError RemoveMessage
removeMessageFromJson value = do
  base <- messageFromJson value
  removeMessageFromBase base

-- | The common fields of a remove message, with its empty content and identifier.
baseMessage :: Text -> BaseMessage
baseMessage identifier =
  BaseMessage
    { messageContent = TextContent ""
    , messageAdditionalKwargs = mempty
    , messageResponseMetadata = mempty
    , messageName = Nothing
    , messageId = Just identifier
    }

-- | Whether a content is empty, following the Python truth test on content.
isEmptyContent :: Content -> Bool
isEmptyContent (TextContent text) = Text.null text
isEmptyContent (BlockContent blocks) = null blocks

-- | The error raised when a remove message is given content.
contentUnsupported :: MessageError
contentUnsupported =
  MessageError
    { messageErrorText = "RemoveMessage does not support 'content' field."
    }

-- | The error raised when a remove message has no identifier.
missingIdentifier :: MessageError
missingIdentifier =
  MessageError
    { messageErrorText = "removeMessageFromJson: the id field is missing"
    }
