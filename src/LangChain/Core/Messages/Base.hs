-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The common message content: a text or an ordered list of content blocks.
--
-- A message stores its content in the two shapes Python allows. The text form
-- is one string; the block form is an ordered list of typed content blocks. The
-- JSON writer and reader keep the Python encoding, and 'messageText' reads the
-- content as one text.
module LangChain.Core.Messages.Base
  ( Content (..)
  , contentToValue
  , contentFromValue
  , messageText
  , mergeContent
  , ContentNormalizable (..)
  , normalizeMessage
  , normalizeMessages
  , messageWithContentBlocks
  , BaseMessage (..)
  , emptyBaseMessage
  , baseMessageContent
  , baseMessageAdditionalKwargs
  , baseMessageResponseMetadata
  , baseMessageName
  , baseMessageId
  , setMessageContent
  , setMessageAdditionalKwargs
  , setMessageResponseMetadata
  , setMessageName
  , setMessageId
  , MessageError (..)
  , messageToObject
  , messagesToObject
  , messageToJson
  , messageFromJson
  , lcAutoPrefix
  , lcIdPrefix
  , ensureId
  ) where

import Control.Exception (Exception)
import Data.Aeson (Value (..), fromJSON, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..))
import Data.Foldable (foldlM)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import qualified Data.Vector as Vector
import LangChain.Core.Load.Serializable
  ( LCSerializable (..)
  , LoadError (..)
  , lcFieldsFromEnvelope
  , loadedObjectValue
  )
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , TextContentBlock (..)
  , blocksFromValue
  , blocksToValue
  )
import LangChain.Core.Messages.Merge
  ( MergeError (..)
  , mergeLists
  )

-- | The content of a message.
--
-- Python stores either a string or a list of strings and objects. The port
-- keeps the same two arms: a text, or an ordered list of content blocks.
data Content
  = TextContent !Text
  -- ^ A message whose content is one text.
  | BlockContent ![ContentBlock]
  -- ^ A message whose content is an ordered list of content blocks.
  deriving stock (Eq, Show)

-- | Write a content in the Python JSON form.
--
-- A text is written as a JSON string and a block list through 'blocksToValue'
-- as a JSON array.
contentToValue :: Content -> Value
contentToValue (TextContent text) = String text
contentToValue (BlockContent blocks) = blocksToValue blocks

-- | Read the Python JSON form of a content.
--
-- A JSON string becomes 'TextContent' and a JSON array is read through
-- 'blocksFromValue' into 'BlockContent'. Any other value is kept as an empty
-- text, because the message layer has no text to read from it.
contentFromValue :: Value -> Content
contentFromValue (String text) = TextContent text
contentFromValue value@(Array _) = BlockContent (blocksFromValue value)
contentFromValue _ = TextContent ""

-- | Read a content as one text.
--
-- A text content is returned unchanged. A block content joins the text of its
-- text blocks and ignores every other block.
messageText :: Content -> Text
messageText (TextContent text) = text
messageText (BlockContent blocks) = Text.concat (map blockText blocks)
  where
    blockText :: ContentBlock -> Text
    blockText (TextBlock block) = textBlockText block
    blockText (NonStandardBlock _) = ""

-- | Merge message contents, following the Python @merge_content@.
--
-- The first content is folded together with every later content from left to
-- right. Two texts concatenate. A text followed by a block list becomes a
-- block list that starts with a text block holding the text. Two block lists
-- are merged element by element with 'mergeLists'. A block list followed by a
-- text appends the text to its last text block, or appends a fresh text block
-- when the last block is not a text block; an empty left list gains a fresh
-- text block, an empty text is a no-op, and an empty right list is a no-op. A
-- merge the list rules refuse is a 'MessageError'.
mergeContent :: Content -> [Content] -> Either MessageError Content
mergeContent first contents = foldlM mergeContentPair first contents

-- | Merge one later content into the running content.
mergeContentPair :: Content -> Content -> Either MessageError Content
mergeContentPair (TextContent leftText) (TextContent rightText) =
  Right (TextContent (leftText <> rightText))
mergeContentPair (TextContent leftText) (BlockContent rightBlocks) =
  Right (BlockContent (textContentBlock leftText : rightBlocks))
mergeContentPair (BlockContent leftBlocks) (TextContent rightText)
  | Text.null rightText = Right (BlockContent leftBlocks)
  | otherwise = Right (BlockContent (appendTextToLast leftBlocks rightText))
mergeContentPair (BlockContent leftBlocks) (BlockContent rightBlocks) =
  BlockContent <$> mergeBlockLists leftBlocks rightBlocks

-- | Append a text to the last text block of a block list.
--
-- When the last block is a text block the text is concatenated onto it. When
-- the last block is not a text block a fresh text block is appended. An empty
-- list gains a fresh text block, unless the text is empty, following the
-- Python @merge_content@.
appendTextToLast :: [ContentBlock] -> Text -> [ContentBlock]
appendTextToLast [] rightText
  | Text.null rightText = []
  | otherwise = [textContentBlock rightText]
appendTextToLast blocks rightText =
  case reverse blocks of
    [] -> blocks
    lastBlock : earlier -> case lastBlock of
      TextBlock block ->
        reverse
          ( TextBlock block {textBlockText = textBlockText block <> rightText}
              : earlier
          )
      NonStandardBlock _
        | Text.null rightText -> blocks
        | otherwise -> blocks ++ [textContentBlock rightText]

-- | Build a text block holding one text with no metadata.
textContentBlock :: Text -> ContentBlock
textContentBlock text =
  TextBlock (TextContentBlock text [] Nothing Nothing Map.empty)

-- | Merge two block lists through the JSON list rules.
mergeBlockLists ::
  [ContentBlock] -> [ContentBlock] -> Either MessageError [ContentBlock]
mergeBlockLists leftBlocks rightBlocks =
  case mergeLists (Just (blockValues leftBlocks)) [Just (blockValues rightBlocks)] of
    Left err -> Left (mergeContentError err)
    Right Nothing -> Right []
    Right (Just values) ->
      Right (blocksFromValue (Array (Vector.fromList values)))

-- | Read a block list as the JSON values the list rules merge.
blockValues :: [ContentBlock] -> [Value]
blockValues blocks =
  case blocksToValue blocks of
    Array values -> Vector.toList values
    _ -> []

-- | Recover a 'MessageError' from a refused merge.
mergeContentError :: MergeError -> MessageError
mergeContentError (MergeTypeError text) = MessageError text
mergeContentError (MergeValueError text) = MessageError text

-- | A message whose content and response metadata can be read and replaced.
--
-- The content-block normalisation of the Python message layer works over any
-- message type: it reads the content as JSON, rewrites the legacy data blocks
-- and writes the result back. The four accessors let 'normalizeMessages' and
-- 'messageWithContentBlocks' stay polymorphic over the message constructors.
class ContentNormalizable m where
  -- | Read the content of a message as its Python JSON value.
  normalizableContent :: m -> Value

  -- | Replace the content of a message from its Python JSON value.
  withNormalizableContent :: Value -> m -> m

  -- | Read the response metadata of a message.
  normalizableResponseMetadata :: m -> Map Text Value

  -- | Replace the response metadata of a message.
  withNormalizableResponseMetadata :: Map Text Value -> m -> m

-- | Normalise one message's content blocks.
--
-- The full legacy conversion belongs to the content-blocks change; this
-- wiring reads the content as its Python JSON value and writes it back
-- unchanged, so a caller can already compose the normalisation with
-- 'normalizeMessages' and later providers add their conversion through the
-- same class.
normalizeMessage :: ContentNormalizable m => m -> m
normalizeMessage message =
  withNormalizableContent (normalizableContent message) message

-- | Normalise the content blocks of a list of messages.
--
-- Every message is normalised with 'normalizeMessage', following the Python
-- @normalize_messages@ entry point.
normalizeMessages :: ContentNormalizable m => [m] -> [m]
normalizeMessages = map normalizeMessage

-- | Replace a message's content with typed blocks and record the output version.
--
-- The blocks are written as the Python content array and @output_version@ is
-- inserted into the response metadata while the other entries are kept,
-- following the Python @_update_message_content_to_blocks@ helper.
messageWithContentBlocks :: ContentNormalizable m => Text -> [ContentBlock] -> m -> m
messageWithContentBlocks version blocks message =
  withNormalizableResponseMetadata
    (Map.insert "output_version" (String version) (normalizableResponseMetadata message))
    (withNormalizableContent (blocksToValue blocks) message)

-- | The fields every message carries.
--
-- The content, the additional data and the response metadata are the common
-- payload of a message. The additional data and the response metadata default
-- to an empty object and the name and the identifier are optional, following
-- the Python @BaseMessage@. The Python @type@ field is not stored here: the
-- writer takes it as an argument and puts it in the @type@ key of both the
-- envelope and the @data@ object, so a message of any type shares these five
-- fields.
data BaseMessage = BaseMessage
  { messageContent :: !Content
  -- ^ The content of the message.
  , messageAdditionalKwargs :: !(Map Text Value)
  -- ^ Provider-specific data, an empty object when absent.
  , messageResponseMetadata :: !(Map Text Value)
  -- ^ The response metadata, an empty object when absent.
  , messageName :: !(Maybe Text)
  -- ^ The optional name of the message.
  , messageId :: !(Maybe Text)
  -- ^ The optional identifier of the message, stored as text.
  }
  deriving stock (Eq, Show)

-- | Build a message with empty additional data, response metadata, name and
-- identifier.
emptyBaseMessage :: Content -> BaseMessage
emptyBaseMessage content =
  BaseMessage
    { messageContent = content
    , messageAdditionalKwargs = Map.empty
    , messageResponseMetadata = Map.empty
    , messageName = Nothing
    , messageId = Nothing
    }

-- | Read the content of a common message record.
baseMessageContent :: BaseMessage -> Content
baseMessageContent = messageContent

-- | Read the additional data of a common message record.
baseMessageAdditionalKwargs :: BaseMessage -> Map Text Value
baseMessageAdditionalKwargs = messageAdditionalKwargs

-- | Read the response metadata of a common message record.
baseMessageResponseMetadata :: BaseMessage -> Map Text Value
baseMessageResponseMetadata = messageResponseMetadata

-- | Read the optional name of a common message record.
baseMessageName :: BaseMessage -> Maybe Text
baseMessageName = messageName

-- | Read the optional identifier of a common message record.
baseMessageId :: BaseMessage -> Maybe Text
baseMessageId = messageId

-- | Replace the content of a common message record.
setMessageContent :: Content -> BaseMessage -> BaseMessage
setMessageContent value message = message {messageContent = value}

-- | Replace the additional data of a common message record.
setMessageAdditionalKwargs :: Map Text Value -> BaseMessage -> BaseMessage
setMessageAdditionalKwargs value message = message {messageAdditionalKwargs = value}

-- | Replace the response metadata of a common message record.
setMessageResponseMetadata :: Map Text Value -> BaseMessage -> BaseMessage
setMessageResponseMetadata value message = message {messageResponseMetadata = value}

-- | Replace the optional name of a common message record.
setMessageName :: Maybe Text -> BaseMessage -> BaseMessage
setMessageName value message = message {messageName = value}

-- | Replace the optional identifier of a common message record.
setMessageId :: Maybe Text -> BaseMessage -> BaseMessage
setMessageId value message = message {messageId = value}

-- | The content normalisation view of the common message record.
instance ContentNormalizable BaseMessage where
  normalizableContent = contentToValue . messageContent
  withNormalizableContent value message =
    message {messageContent = contentFromValue value}
  normalizableResponseMetadata = messageResponseMetadata
  withNormalizableResponseMetadata metadata message =
    message {messageResponseMetadata = metadata}

-- | The serializable declaration of the common message record.
--
-- The common record has no Python type of its own, so its written arguments
-- carry the @base@ type name; a concrete message overrides its instance with
-- the type name and fields of its Python class.
instance LCSerializable BaseMessage where
  lcId _ = ["langchain_core", "messages", "base", "BaseMessage"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (messageToJson message "base")
  lcFromKwargs kwargs =
    case messageFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | An error raised while reading a message or merging messages.
--
-- The port keeps the Python message text so a caller can report the same
-- failure. The error is one constructor with a text field for now; the type
-- modules and the utilities add more specific constructors by extending this
-- sum without changing the reader's shape.
newtype MessageError = MessageError
  { messageErrorText :: Text
  -- ^ A human-readable description of the failure.
  }
  deriving stock (Eq, Show)

instance Exception MessageError

-- | The prefix of an identifier that LangChain generated automatically.
--
-- The Python @LC_AUTO_PREFIX@ marks a generated message or content-block
-- identifier, so a caller can tell it apart from a provider-assigned one.
lcAutoPrefix :: Text
lcAutoPrefix = "lc_"

-- | The prefix of an internal tracing or callback identifier.
--
-- The Python @LC_ID_PREFIX@ marks a run identifier, which the tracing system
-- uses to track the parent-child relationships between operations.
lcIdPrefix :: Text
lcIdPrefix = "lc_run-"

-- | Return an identifier, generating a version 4 UUID when absent.
--
-- A present, non-empty identifier is returned unchanged. An absent or empty
-- identifier becomes a fresh UUID drawn by 'Data.UUID.V4.nextRandom' and
-- prefixed with 'lcAutoPrefix', matching the Python @ensure_id@.
ensureId :: Maybe Text -> IO Text
ensureId (Just identifier)
  | not (Text.null identifier) = pure identifier
ensureId _ = (lcAutoPrefix <>) . UUID.toText <$> UUID.nextRandom

-- | Write the @data@ object of a message.
--
-- The object carries every field of the Python @BaseMessage@ in its
-- @model_dump@ order: the content, the additional data, the response metadata,
-- the message type, the name and the identifier. An absent name or identifier
-- is written as JSON @null@, matching the Python dump.
messageToObject :: BaseMessage -> Text -> Value
messageToObject message messageType =
  object
    [ "content" .= contentToValue (messageContent message)
    , "additional_kwargs" .= mapObject (messageAdditionalKwargs message)
    , "response_metadata" .= mapObject (messageResponseMetadata message)
    , "type" .= messageType
    , "name" .= messageName message
    , "id" .= messageId message
    ]

-- | Write a list of typed messages as a JSON array.
--
-- Every pair is written as the @{type, data}@ object of 'messageToJson', so
-- the result is the Python @messages_to_dict@ array.
messagesToObject :: [(Text, BaseMessage)] -> Value
messagesToObject messages =
  toJSON [messageToJson message messageType | (messageType, message) <- messages]

-- | Write a message as the Python @{type, data}@ envelope.
--
-- The @type@ key holds the Python message type and the @data@ key holds the
-- object written by 'messageToObject'.
messageToJson :: BaseMessage -> Text -> Value
messageToJson message messageType =
  object
    [ "type" .= messageType
    , "data" .= messageToObject message messageType
    ]

-- | Read a message from its Python @{type, data}@ envelope.
--
-- The data object is read back into the five common fields. The reader also
-- accepts a bare @data@ object, which is useful for callers that already
-- looked the type up. A value that is not an object, or an envelope whose
-- @data@ is not an object, is a 'MessageError'.
messageFromJson :: Value -> Either MessageError BaseMessage
messageFromJson (Object envelope) =
  case KeyMap.lookup "data" envelope of
    Just (Object dataObject) -> baseMessageFromObject dataObject
    Nothing -> baseMessageFromObject envelope
    Just _ ->
      Left
        MessageError
          { messageErrorText = "messageFromJson: the data field is not an object"
          }
messageFromJson _ =
  Left
    MessageError
      { messageErrorText = "messageFromJson: expected a JSON object"
      }

-- | Read the five common fields from a data object.
baseMessageFromObject :: KeyMap.KeyMap Value -> Either MessageError BaseMessage
baseMessageFromObject dataObject =
  Right
    BaseMessage
      { messageContent =
          maybe (TextContent "") contentFromValue (KeyMap.lookup "content" dataObject)
      , messageAdditionalKwargs = readMapObject "additional_kwargs" dataObject
      , messageResponseMetadata = readMapObject "response_metadata" dataObject
      , messageName = readOptionalText "name" dataObject
      , messageId = readOptionalText "id" dataObject
      }

-- | Write a map as a JSON object.
mapObject :: Map Text Value -> Value
mapObject values =
  Object
    ( KeyMap.fromList
        [(Key.fromText key, value) | (key, value) <- Map.toList values]
    )

-- | Read an object field as a map, defaulting to the empty map.
readMapObject :: Key -> KeyMap.KeyMap Value -> Map Text Value
readMapObject key objectValue =
  case KeyMap.lookup key objectValue of
    Just (Object values) ->
      Map.fromList
        [(Key.toText name, value) | (name, value) <- KeyMap.toList values]
    _ -> Map.empty

-- | Read an optional text field, accepting a number as its text.
readOptionalText :: Key -> KeyMap.KeyMap Value -> Maybe Text
readOptionalText key objectValue =
  case KeyMap.lookup key objectValue of
    Just (String text) -> Just text
    Just value@(Number _) -> numberText value
    _ -> Nothing

-- | Render a JSON number as text, following the identifier coercion.
numberText :: Value -> Maybe Text
numberText value =
  case (fromJSON value :: Result Int) of
    Success intValue -> Just (Text.pack (show intValue))
    Error _ ->
      case (fromJSON value :: Result Double) of
        Success doubleValue -> Just (Text.pack (show doubleValue))
        Error _ -> Nothing
