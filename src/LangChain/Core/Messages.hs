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
  , FunctionMessage (..)
  , functionMessage
  , ToolCallChunk (..)
  , ChunkPosition (..)
  , Message (..)
  , MessageChunk (..)
  , MessageError (..)
  , addMessageChunk
  , BufferFormat (..)
  , BufferOptions (..)
  , getBufferString
  , messageBase
  , messageContent
  , messageText
  ) where

import Control.Monad (foldM)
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

-- | A message that carries the result of an executed function.
--
-- A function message adds the required name of the executed function to the
-- common message fields, following the Python @FunctionMessage@.
data FunctionMessage = FunctionMessage
  { functionMessageBase :: !BaseMessage
  -- ^ The common message fields.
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
  | Function !FunctionMessage
  -- ^ A function message.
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
    }

-- | Read the common fields of a message.
messageBase :: Message -> BaseMessage
messageBase (AI message) = aiMessageBase message
messageBase (Human message) = humanMessageBase message
messageBase (System message) = systemMessageBase message
messageBase (Function message) = functionMessageBase message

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
messagePrefix options (Function _) = bufferFunctionPrefix options

-- | Escape the three XML text characters.
escapeXml :: Text -> Text
escapeXml =
  Text.replace ">" "&gt;"
    . Text.replace "<" "&lt;"
    . Text.replace "&" "&amp;"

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
