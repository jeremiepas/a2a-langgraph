-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The internal message surface the output and chat-model types need.
--
-- This is the part of @LangChain.Core.Messages@ that
-- @LangChain.Core.Outputs.ChatGeneration@ and
-- @LangChain.Core.LanguageModels.ChatModels@ read: the content, the common
-- message record fields, the message types and chunks, message-like input,
-- usage metadata and the text readings. The full message layer is ported by
-- @a2a-langgraph-core-messages@; this module keeps the output and chat-model
-- types compilable until that change is merged and matches the names that
-- change exposes. It is internal to this package and is re-exported through
-- the public output and chat-model modules.
module LangChain.Core.Messages
  ( Content (..)
  , contentToValue
  , contentFromValue
  , BaseMessage (..)
  , HumanMessage (..)
  , humanMessage
  , HumanMessageChunk (..)
  , humanMessageChunk
  , SystemMessage (..)
  , systemMessage
  , AIMessage (..)
  , aiMessage
  , AIMessageChunk (..)
  , aiMessageChunk
  , ToolCallChunk (..)
  , ChunkPosition (..)
  , Message (..)
  , MessageChunk (..)
  , MessageError (..)
  , MessageLike (..)
  , toMessages
  , messageFromValue
  , messageToValue
  , messageTypeName
  , UsageMetadata (..)
  , usageMetadataFromValue
  , usageMetadataToValue
  , messageUsageMetadata
  , mergeDicts
  , addMessageChunk
  , BufferFormat (..)
  , BufferOptions (..)
  , getBufferString
  , messageAdditionalKwargs
  , messageBase
  , messageContent
  , messageId
  , messageName
  , messageResponseMetadata
  , messageText
  ) where

import Control.Exception (Exception, displayException)
import Control.Monad (foldM)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), toJSON)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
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

-- | The usage metadata of an assistant message.
--
-- The record follows the Python @UsageMetadata@: the three required token
-- counts, the optional input and output detail objects and the optional total
-- cost. The chat-model cache zeroes the total cost on a hit while keeping the
-- token counts.
data UsageMetadata = UsageMetadata
  { usageInputTokens :: !Int
  -- ^ The input token count.
  , usageOutputTokens :: !Int
  -- ^ The output token count.
  , usageTotalTokens :: !Int
  -- ^ The total token count.
  , usageInputTokenDetails :: !(Maybe (Map Text Int))
  -- ^ The optional input detail counts.
  , usageOutputTokenDetails :: !(Maybe (Map Text Int))
  -- ^ The optional output detail counts.
  , usageTotalCost :: !(Maybe Double)
  -- ^ The optional total cost, when the provider reports one.
  }
  deriving stock (Eq, Show)

-- | The fields every message carries.
--
-- The additional data and the response metadata default to an empty object and
-- the name, identifier and usage metadata are optional, following the Python
-- @BaseMessage@.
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
  , baseMessageUsageMetadata :: !(Maybe UsageMetadata)
  -- ^ The optional usage metadata of an assistant message.
  }
  deriving stock (Eq, Show)

-- | A human message.
newtype HumanMessage = HumanMessage
  { humanMessageBase :: BaseMessage
  -- ^ The common message fields.
  }
  deriving stock (Eq, Show)

-- | Build a human message from its content.
humanMessage :: Content -> HumanMessage
humanMessage content = HumanMessage (emptyBaseMessage content)

-- | One piece of a human message.
newtype HumanMessageChunk = HumanMessageChunk
  { humanChunkMessage :: HumanMessage
  -- ^ The human message this piece belongs to.
  }
  deriving stock (Eq, Show)

-- | Build a human message chunk from its content.
humanMessageChunk :: Content -> HumanMessageChunk
humanMessageChunk = HumanMessageChunk . humanMessage

-- | A system message.
newtype SystemMessage = SystemMessage
  { systemMessageBase :: BaseMessage
  -- ^ The common message fields.
  }
  deriving stock (Eq, Show)

-- | Build a system message from its content.
systemMessage :: Content -> SystemMessage
systemMessage content = SystemMessage (emptyBaseMessage content)

-- | An assistant message.
data AIMessage = AIMessage
  { aiMessageBase :: !BaseMessage
  -- ^ The common message fields.
  }
  deriving stock (Eq, Show)

-- | Build an assistant message from its content.
aiMessage :: Content -> AIMessage
aiMessage content = AIMessage (emptyBaseMessage content)

-- | A tool call carried in pieces by an assistant message chunk.
data ToolCallChunk = ToolCallChunk
  { toolCallChunkId :: !(Maybe Text)
  -- ^ The identifier of the call.
  , toolCallChunkName :: !(Maybe Text)
  -- ^ The name of the function being called.
  , toolCallChunkArgs :: !(Maybe Text)
  -- ^ The raw arguments of the call.
  , toolCallChunkIndex :: !(Maybe Int)
  -- ^ The position of the call in a stream.
  }
  deriving stock (Eq, Show)

-- | Where a chunk sits in a streamed message.
data ChunkPosition
  = ChunkPositionFirst
  -- ^ The first chunk of the stream.
  | ChunkPositionMiddle
  -- ^ A chunk that is neither first nor last.
  | ChunkPositionLast
  -- ^ The last chunk of the stream.
  deriving stock (Eq, Ord, Show)

-- | One piece of an assistant message.
data AIMessageChunk = AIMessageChunk
  { aiChunkMessage :: !AIMessage
  -- ^ The assistant message this piece belongs to.
  , aiChunkToolCallChunks :: ![ToolCallChunk]
  -- ^ The tool calls opened by this piece.
  , aiChunkPosition :: !(Maybe ChunkPosition)
  -- ^ Where this piece sits in a stream, when known.
  }
  deriving stock (Eq, Show)

-- | Build an assistant message chunk from its content.
aiMessageChunk :: Content -> AIMessageChunk
aiMessageChunk content =
  AIMessageChunk
    { aiChunkMessage = aiMessage content
    , aiChunkToolCallChunks = []
    , aiChunkPosition = Nothing
    }

-- | A message of any type.
--
-- Only the assistant and human arms are needed by the output types; the other
-- arms are added by @a2a-langgraph-core-messages@.
data Message
  = AI !AIMessage
  -- ^ An assistant message.
  | Human !HumanMessage
  -- ^ A human message.
  | System !SystemMessage
  -- ^ A system message.
  deriving stock (Eq, Show)

-- | A message chunk of any type.
data MessageChunk
  = AIChunk !AIMessageChunk
  -- ^ A piece of an assistant message.
  | HumanChunk !HumanMessageChunk
  -- ^ A piece of a human message.
  deriving stock (Eq, Show)

-- | An error raised while merging message chunks.
newtype MessageError = MessageError
  { messageErrorText :: Text
  -- ^ A human-readable description of the failure.
  }
  deriving stock (Eq, Show)

-- | A message failure can abort a call.
instance Exception MessageError where
  displayException = Text.unpack . messageErrorText

-- | One value accepted where a message is expected.
--
-- This follows the Python message-like input: a message is used as is, a text
-- becomes a human message, a role/content pair becomes the message of that
-- role, and a raw JSON value is read as one of those forms.
data MessageLike
  = MessageLikeMessage !Message
  -- ^ A message used as is.
  | MessageLikeText !Text
  -- ^ A text that becomes one human message.
  | MessageLikeTuple !Text !Text
  -- ^ A role and a content that become the message of that role.
  | MessageLikeValue !Value
  -- ^ A raw JSON message-like value.
  deriving stock (Eq, Show)

-- | Convert message-like values into messages.
--
-- A message is kept, a text becomes a human message, a role/content pair
-- becomes the message of that role, and a raw value is read as a message or a
-- role/content pair. Values that are neither fail with a 'MessageError'.
toMessages :: [MessageLike] -> Either MessageError [Message]
toMessages = traverse toMessage
  where
    toMessage (MessageLikeMessage message) = Right message
    toMessage (MessageLikeText text) =
      Right (Human (humanMessage (TextContent text)))
    toMessage (MessageLikeTuple role content) = tupleMessage role content
    toMessage (MessageLikeValue value) =
      maybe
        ( Left
            ( MessageError
                { messageErrorText =
                    "a message-like value is not a message or a role/content pair"
                }
            )
        )
        Right
        (messageLikeValue value)

-- | Write a message-like value in its Python JSON form.
instance ToJSON MessageLike where
  toJSON (MessageLikeMessage message) = messageToValue message
  toJSON (MessageLikeText text) = String text
  toJSON (MessageLikeTuple role content) = toJSON [String role, String content]
  toJSON (MessageLikeValue value) = value

-- | Read a message-like value from its Python JSON form.
instance FromJSON MessageLike where
  parseJSON (String text) = pure (MessageLikeText text)
  parseJSON (Array values) =
    case toList values of
      [String role, String content] -> pure (MessageLikeTuple role content)
      _ -> pure (MessageLikeValue (Array values))
  parseJSON (Object object) =
    case messageFromValue (Object object) of
      Just message -> pure (MessageLikeMessage message)
      Nothing -> pure (MessageLikeValue (Object object))
  parseJSON value = pure (MessageLikeValue value)

-- | Read one raw value as a message-like value.
messageLikeValue :: Value -> Maybe Message
messageLikeValue (Object object) =
  case messageFromValue (Object object) of
    Just message -> Just message
    Nothing -> do
      role <- lookupString "role" object
      content <- lookupString "content" object
      either (const Nothing) Just (tupleMessage role content)
messageLikeValue (String text) = Just (Human (humanMessage (TextContent text)))
messageLikeValue (Array values) =
  case toList values of
    [String role, String content] -> either (const Nothing) Just (tupleMessage role content)
    _ -> Nothing
messageLikeValue _ = Nothing

-- | Turn a role/content pair into the message of that role.
tupleMessage :: Text -> Text -> Either MessageError Message
tupleMessage role content =
  case Text.toLower role of
    "human" -> Right (Human (humanMessage (TextContent content)))
    "user" -> Right (Human (humanMessage (TextContent content)))
    "ai" -> Right (AI (aiMessage (TextContent content)))
    "assistant" -> Right (AI (aiMessage (TextContent content)))
    "system" -> Right (System (systemMessage (TextContent content)))
    _ ->
      Left
        ( MessageError
            { messageErrorText =
                "a message-like role must be human, user, ai, assistant or system"
            }
        )

-- | Concatenate a message chunk with more chunks of the same type.
--
-- The content concatenates, the additional data and response metadata merge
-- and an assistant chunk keeps the highest-ranked identifier and the last
-- chunk position, following the Python @BaseMessageChunk.__add__@ and
-- @addMessageChunk@. Chunks of different types fail with a 'MessageError'.
addMessageChunk ::
  MessageChunk ->
  [MessageChunk] ->
  Either MessageError MessageChunk
addMessageChunk first rest = foldM addOne first rest
  where
    addOne (AIChunk left) (AIChunk right) =
      Right (AIChunk (addAIChunk left right))
    addOne (HumanChunk left) (HumanChunk right) =
      Right (HumanChunk (addHumanChunk left right))
    addOne left right =
      Left
        MessageError
          { messageErrorText =
              "cannot merge message chunks of types "
                <> chunkTypeName left
                <> " and "
                <> chunkTypeName right
          }

-- | The Python type name of a message chunk, used in a merge failure.
chunkTypeName :: MessageChunk -> Text
chunkTypeName (AIChunk _) = "ai"
chunkTypeName (HumanChunk _) = "human"

-- | Concatenate two assistant message chunks.
addAIChunk :: AIMessageChunk -> AIMessageChunk -> AIMessageChunk
addAIChunk left right =
  AIMessageChunk
    { aiChunkMessage =
        AIMessage (addBaseMessage (aiMessageBase (aiChunkMessage left)) (aiMessageBase (aiChunkMessage right)))
    , aiChunkToolCallChunks =
        aiChunkToolCallChunks left <> aiChunkToolCallChunks right
    , aiChunkPosition = mergeChunkPosition (aiChunkPosition left) (aiChunkPosition right)
    }

-- | Concatenate two human message chunks.
addHumanChunk :: HumanMessageChunk -> HumanMessageChunk -> HumanMessageChunk
addHumanChunk left right =
  HumanMessageChunk
    ( HumanMessage
        ( addBaseMessage
            (humanMessageBase (humanChunkMessage left))
            (humanMessageBase (humanChunkMessage right))
        )
    )

-- | Concatenate the common fields of two message chunks.
addBaseMessage :: BaseMessage -> BaseMessage -> BaseMessage
addBaseMessage left right =
  BaseMessage
    { baseMessageContent =
        mergeContent (baseMessageContent left) (baseMessageContent right)
    , baseMessageAdditionalKwargs =
        mergeMap (baseMessageAdditionalKwargs left) (baseMessageAdditionalKwargs right)
    , baseMessageResponseMetadata =
        mergeMap (baseMessageResponseMetadata left) (baseMessageResponseMetadata right)
    , baseMessageName =
        firstPresent (baseMessageName left) (baseMessageName right)
    , baseMessageId =
        preferId (baseMessageId left) (baseMessageId right)
    , baseMessageUsageMetadata =
        mergeUsage (baseMessageUsageMetadata left) (baseMessageUsageMetadata right)
    }

-- | Concatenate two message contents.
--
-- Two texts concatenate, a text before a block list goes first and two block
-- lists concatenate; a text after a block list extends a trailing string.
mergeContent :: Content -> Content -> Content
mergeContent (TextContent left) (TextContent right) =
  TextContent (left <> right)
mergeContent (TextContent left) (BlockContent right) =
  BlockContent (String left : right)
mergeContent (BlockContent left) (TextContent right) =
  BlockContent (appendText left right)
mergeContent (BlockContent left) (BlockContent right) =
  BlockContent (left <> right)

-- | Append a text to a block list, extending a trailing string when there is
-- one.
appendText :: [Value] -> Text -> [Value]
appendText blocks text
  | Text.null text = blocks
  | otherwise = case reverse blocks of
      String lastText : rest -> reverse (String (lastText <> text) : rest)
      _ -> blocks <> [String text]

-- | Merge two maps with the Python @merge_dicts@ special cases.
mergeMap :: Map Text Value -> Map Text Value -> Map Text Value
mergeMap = Map.unionWith mergeMapValue

-- | Merge one value pair inside a map.
mergeMapValue :: Value -> Value -> Value
mergeMapValue left right = case (left, right) of
  (Null, _) -> right
  (_, Null) -> left
  (String leftText, String rightText) -> String (leftText <> rightText)
  (Number leftNumber, Number rightNumber) -> Number (leftNumber + rightNumber)
  _ -> right

-- | Take the first name that is present.
firstPresent :: Maybe Text -> Maybe Text -> Maybe Text
firstPresent Nothing right = right
firstPresent left _ = left

-- | Merge the usage metadata of two message chunks.
--
-- The token counts add, the detail maps add key by key and the total costs
-- add, following the Python @UsageMetadata@ addition.
mergeUsage :: Maybe UsageMetadata -> Maybe UsageMetadata -> Maybe UsageMetadata
mergeUsage Nothing right = right
mergeUsage left Nothing = left
mergeUsage (Just left) (Just right) = Just (addUsageMetadata left right)

-- | Add two usage metadata records.
addUsageMetadata :: UsageMetadata -> UsageMetadata -> UsageMetadata
addUsageMetadata left right =
  UsageMetadata
    { usageInputTokens = usageInputTokens left + usageInputTokens right
    , usageOutputTokens = usageOutputTokens left + usageOutputTokens right
    , usageTotalTokens = usageTotalTokens left + usageTotalTokens right
    , usageInputTokenDetails =
        addDetails (usageInputTokenDetails left) (usageInputTokenDetails right)
    , usageOutputTokenDetails =
        addDetails (usageOutputTokenDetails left) (usageOutputTokenDetails right)
    , usageTotalCost = addMaybe (+) (usageTotalCost left) (usageTotalCost right)
    }
  where
    addDetails Nothing rightDetails = rightDetails
    addDetails leftDetails Nothing = leftDetails
    addDetails (Just leftDetails) (Just rightDetails) =
      Just (Map.unionWith (+) leftDetails rightDetails)

-- | Add two optional values with a combining function.
addMaybe :: (a -> a -> a) -> Maybe a -> Maybe a -> Maybe a
addMaybe _ Nothing right = right
addMaybe _ left Nothing = left
addMaybe combine (Just left) (Just right) = Just (combine left right)

-- | Choose the better of two message identifiers.
--
-- The provider identifier wins over an @lc_run-@ identifier, which wins over
-- another generated @lc_@ identifier.
preferId :: Maybe Text -> Maybe Text -> Maybe Text
preferId Nothing right = right
preferId left Nothing = left
preferId (Just left) (Just right)
  | left == right = Just left
  | idRank right < idRank left = Just right
  | otherwise = Just left

-- | The precedence rank of a message identifier; a provider identifier is
-- zero and a generated identifier is one or two.
idRank :: Text -> Int
idRank text
  | "lc_run-" `Text.isPrefixOf` text = 1
  | "lc_" `Text.isPrefixOf` text = 2
  | otherwise = 0

-- | Merge two chunk positions, keeping the last position when either side has
-- it.
mergeChunkPosition :: Maybe ChunkPosition -> Maybe ChunkPosition -> Maybe ChunkPosition
mergeChunkPosition (Just ChunkPositionLast) _ = Just ChunkPositionLast
mergeChunkPosition _ (Just ChunkPositionLast) = Just ChunkPositionLast
mergeChunkPosition (Just ChunkPositionFirst) _ = Just ChunkPositionFirst
mergeChunkPosition _ (Just ChunkPositionFirst) = Just ChunkPositionFirst
mergeChunkPosition (Just ChunkPositionMiddle) _ = Just ChunkPositionMiddle
mergeChunkPosition _ right = right

-- | Build a base message with an empty additional data and response metadata
-- map and no name or identifier.
emptyBaseMessage :: Content -> BaseMessage
emptyBaseMessage content =
  BaseMessage
    { baseMessageContent = content
    , baseMessageAdditionalKwargs = Map.empty
    , baseMessageResponseMetadata = Map.empty
    , baseMessageName = Nothing
    , baseMessageId = Nothing
    , baseMessageUsageMetadata = Nothing
    }

-- | Read the common fields of a message.
messageBase :: Message -> BaseMessage
messageBase (AI message) = aiMessageBase message
messageBase (Human message) = humanMessageBase message
messageBase (System message) = systemMessageBase message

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

-- | Read the additional provider data of a message.
messageAdditionalKwargs :: Message -> Map Text Value
messageAdditionalKwargs = baseMessageAdditionalKwargs . messageBase

-- | Read the response metadata of a message.
messageResponseMetadata :: Message -> Map Text Value
messageResponseMetadata = baseMessageResponseMetadata . messageBase

-- | Read the optional name of a message.
messageName :: Message -> Maybe Text
messageName = baseMessageName . messageBase

-- | Read the optional identifier of a message.
messageId :: Message -> Maybe Text
messageId = baseMessageId . messageBase

-- | Read the optional usage metadata of a message.
messageUsageMetadata :: Message -> Maybe UsageMetadata
messageUsageMetadata = baseMessageUsageMetadata . messageBase

-- | The output format of a buffered message list.
data BufferFormat
  = PrefixFormat
  -- ^ Write each message as @Role: content@.
  | XmlFormat
  -- ^ Write each message as an XML element.
  deriving stock (Eq, Show)

-- | The role prefixes and separator of a buffered message list.
--
-- The defaults are the Python ones: @Human@, @AI@, @System@, @Function@ and
-- @Tool@ prefixes, a newline separator and the prefix format.
data BufferOptions = BufferOptions
  { bufferHumanPrefix :: !Text
  -- ^ The prefix of a human message.
  , bufferAiPrefix :: !Text
  -- ^ The prefix of an assistant message.
  , bufferSystemPrefix :: !Text
  -- ^ The prefix of a system message.
  , bufferFunctionPrefix :: !Text
  -- ^ The prefix of a function message.
  , bufferToolPrefix :: !Text
  -- ^ The prefix of a tool message.
  , bufferSeparator :: !Text
  -- ^ The text placed between two buffered messages.
  , bufferFormat :: !BufferFormat
  -- ^ The output format.
  }
  deriving stock (Eq, Show)

-- | Write a message list as one text.
--
-- The prefix format writes @Role: content@ for every message and joins the
-- messages with the separator; the XML format writes one
-- @\<message type="role"\>content\</message\>@ element per message. Only the
-- text of a message is buffered, so non-text blocks contribute nothing.
getBufferString :: BufferOptions -> [Message] -> Either MessageError Text
getBufferString options messages =
  Right
    ( Text.intercalate
        (bufferSeparator options)
        (map (bufferMessage options) messages)
    )

-- | Write one message in the chosen buffer format.
bufferMessage :: BufferOptions -> Message -> Text
bufferMessage options message =
  case bufferFormat options of
    PrefixFormat -> messagePrefix options message <> ": " <> messageText message
    XmlFormat ->
      "<message type=\""
        <> Text.toLower (messagePrefix options message)
        <> "\">"
        <> escapeXml (messageText message)
        <> "</message>"

-- | The configured prefix of a message.
messagePrefix :: BufferOptions -> Message -> Text
messagePrefix options (Human _) = bufferHumanPrefix options
messagePrefix options (System _) = bufferSystemPrefix options
messagePrefix options (AI _) = bufferAiPrefix options

-- | Escape the three XML text characters.
escapeXml :: Text -> Text
escapeXml =
  Text.replace ">" "&gt;"
    . Text.replace "<" "&lt;"
    . Text.replace "&" "&amp;"

-- | The JSON form of one message at the runnable boundary.
--
-- The shape is the Python message JSON: a type, the content, the additional
-- data, the response metadata, the name, the identifier and the optional usage
-- metadata. It is the inverse of 'messageFromValue' for every message the port
-- can build.
messageToValue :: Message -> Value
messageToValue message =
  Object
    ( KeyMap.fromList
        ( [ ("type", String (messageTypeName message))
          , ("content", contentToValue (messageContent message))
          , ("additional_kwargs", toJSON (baseMessageAdditionalKwargs base))
          , ("response_metadata", toJSON (baseMessageResponseMetadata base))
          , ("name", toJSON (baseMessageName base))
          , ("id", toJSON (baseMessageId base))
          ]
            <> maybe [] (\usage -> [("usage_metadata", usageMetadataToValue usage)]) (baseMessageUsageMetadata base)
        )
    )
  where
    base = messageBase message

-- | Read one message from the runnable-boundary JSON form.
--
-- An object whose @type@ is @ai@, @human@ or @system@ becomes that message;
-- any other value is not a message.
messageFromValue :: Value -> Maybe Message
messageFromValue (Object object) = do
  messageType <- lookupString "type" object
  let base =
        BaseMessage
          { baseMessageContent =
              contentFromValue
                (fromMaybe (String "") (KeyMap.lookup "content" object))
          , baseMessageAdditionalKwargs =
              objectMap
                (fromMaybe (Object KeyMap.empty) (KeyMap.lookup "additional_kwargs" object))
          , baseMessageResponseMetadata =
              objectMap
                (fromMaybe (Object KeyMap.empty) (KeyMap.lookup "response_metadata" object))
          , baseMessageName = lookupString "name" object
          , baseMessageId = lookupString "id" object
          , baseMessageUsageMetadata =
              KeyMap.lookup "usage_metadata" object >>= usageMetadataFromValue
          }
  case messageType of
    "ai" -> Just (AI (AIMessage base))
    "human" -> Just (Human (HumanMessage base))
    "system" -> Just (System (SystemMessage base))
    _ -> Nothing
messageFromValue _ = Nothing

-- | The Python type name of a message, used in a cache key.
messageTypeName :: Message -> Text
messageTypeName (AI _) = "ai"
messageTypeName (Human _) = "human"
messageTypeName (System _) = "system"

-- | Read usage metadata from its Python JSON form.
usageMetadataFromValue :: Value -> Maybe UsageMetadata
usageMetadataFromValue (Object object) = do
  input <- lookupInt "input_tokens" object
  output <- lookupInt "output_tokens" object
  total <- lookupInt "total_tokens" object
  let details key = case KeyMap.lookup key object of
        Just (Object values) ->
          Just
            ( Map.fromList
                [ (Key.toText name, truncate value)
                | (name, Number value) <- KeyMap.toList values
                ]
            )
        _ -> Nothing
      cost = case KeyMap.lookup "total_cost" object of
        Just (Number value) -> Just (realToFrac value)
        _ -> Nothing
  pure
    UsageMetadata
      { usageInputTokens = input
      , usageOutputTokens = output
      , usageTotalTokens = total
      , usageInputTokenDetails = details "input_token_details"
      , usageOutputTokenDetails = details "output_token_details"
      , usageTotalCost = cost
      }
usageMetadataFromValue _ = Nothing

-- | Write usage metadata in its Python JSON form.
usageMetadataToValue :: UsageMetadata -> Value
usageMetadataToValue usage =
  Object
    ( KeyMap.fromList
        ( [ ("input_tokens", toJSON (usageInputTokens usage))
          , ("output_tokens", toJSON (usageOutputTokens usage))
          , ("total_tokens", toJSON (usageTotalTokens usage))
          ]
            <> maybe [] (\details -> [("input_token_details", toJSON details)]) (usageInputTokenDetails usage)
            <> maybe [] (\details -> [("output_token_details", toJSON details)]) (usageOutputTokenDetails usage)
            <> maybe [] (\cost -> [("total_cost", toJSON cost)]) (usageTotalCost usage)
        )
    )

-- | Merge message dictionaries recursively.
--
-- A later object wins at a leaf and nested objects merge, which is the
-- @mergeDicts@ behaviour the message layer exposes to the output types.
mergeDicts :: [Map Text Value] -> Map Text Value
mergeDicts = foldl (Map.unionWith mergeValue) Map.empty
  where
    mergeValue (Object left) (Object right) =
      Object (KeyMap.unionWith mergeValue left right)
    mergeValue _ right = right

-- | Read a JSON object as a text-keyed map.
objectMap :: Value -> Map Text Value
objectMap (Object object) =
  Map.fromList
    [(Key.toText key, value) | (key, value) <- KeyMap.toList object]
objectMap _ = Map.empty

-- | Read an integer member from a JSON object.
lookupInt :: Key -> KeyMap.KeyMap Value -> Maybe Int
lookupInt key object = case KeyMap.lookup key object of
  Just (Number value) -> Just (truncate value)
  _ -> Nothing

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
