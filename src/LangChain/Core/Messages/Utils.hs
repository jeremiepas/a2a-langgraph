-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The conversation utilities: conversion, filtering, merging, trimming, the
-- buffer string, the OpenAI format and the approximate token counter.
--
-- This module currently ports the accepted message-like input forms, their
-- conversion to messages, the buffer string, message filtering, the merge of
-- consecutive message runs, message trimming, the OpenAI format, the
-- approximate token counter and the runnable wrappers over the filter, run
-- merge and trim utilities. The remaining utilities are added by later tasks.
module LangChain.Core.Messages.Utils
  ( MessageLike (..)
  , convertToMessage
  , toMessages
  , MessageView (..)
  , toMessageView
  , contentBlocks
  , Translator (..)
  , TranslatorRegistry (..)
  , defaultRegistry
  , lookupTranslator
  , extractReasoningFromAdditionalKwargs
  , ContentNormalizable (..)
  , normalizeMessage
  , normalizeMessages
  , messageWithContentBlocks
  , messageFromJson
  , messagesFromJson
  , messageChunkToMessage
  , BufferFormat (..)
  , BufferOptions (..)
  , defaultBufferOptions
  , bufferFormatFromText
  , getBufferString
  , MessageType (..)
  , ToolCallFilter (..)
  , FilterOptions (..)
  , defaultFilterOptions
  , filterMessages
  , filterMessagesRunnable
  , mergeMessageRuns
  , mergeMessageRunsRunnable
  , TrimStrategy (..)
  , trimStrategyFromText
  , TokenCounter (..)
  , tokenCounterFromText
  , TrimOptions (..)
  , defaultTrimOptions
  , defaultTextSplitter
  , trimMessages
  , trimMessagesRunnable
  , MessageRunnable (..)
  , TextFormat (..)
  , textFormatFromText
  , OpenAIOptions (..)
  , defaultOpenAIOptions
  , convertToOpenAIMessages
  , convertToOpenAIMessagesList
  , TokenCountOptions (..)
  , defaultTokenCountOptions
  , countTokensApproximately
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecodeStrict', encode, fromJSON, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Pair, Result (..))
import qualified Data.ByteString.Lazy as Lazy
import Data.Foldable (foldlM, toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import qualified LangChain.Core.Messages.AI as AI
import LangChain.Core.Messages.Base
  ( BaseMessage (..)
  , Content (..)
  , ContentNormalizable (..)
  , MessageError (..)
  , contentFromValue
  , contentToValue
  , mergeContent
  , messageText
  , messageWithContentBlocks
  , normalizeMessage
  , normalizeMessages
  )
import qualified LangChain.Core.Messages.Chat as Chat
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , NonStandardContentBlock (..)
  , TextContentBlock (..)
  , blocksToValue
  , contentBlockToValue
  )
import qualified LangChain.Core.Messages.Function as Function
import qualified LangChain.Core.Messages.Human as Human
import LangChain.Core.Messages.Merge
  ( MergeError (..)
  , mergeDicts
  )
import qualified LangChain.Core.Messages.Modifier as Modifier
import qualified LangChain.Core.Messages.System as System
import qualified LangChain.Core.Messages.Tool as Tool
import LangChain.Core.Messages.Types
  ( Message (..)
  , MessageChunk (..)
  , messageChunkToMessage
  )
import qualified LangChain.Core.Messages.Types as Types

-- | The accepted message-like input forms.
--
-- The five constructors mirror the Python @MessageLikeRepresentation@: a
-- message passes through unchanged, a text becomes a human message, a pair of a
-- role and a content becomes a message of that role, an object is read from its
-- @role@ or @type@ key, and a serializable constructor envelope is read
-- structurally through the class-name allowlist.
data MessageLike
  = LikeMessage !Message
  -- ^ A message, returned unchanged.
  | LikeText !Text
  -- ^ A bare text, converted to a human message.
  | LikePair !Text !Content
  -- ^ A role and a content, converted to a message of that role.
  | LikeObject !Value
  -- ^ A message object, read from its @role@ or @type@ key.
  | LikeEnvelope !Value
  -- ^ A serializable constructor envelope, read structurally.
  deriving stock (Eq, Show)

-- | Write a message in its Python JSON form.
messageToValue :: Message -> Value
messageToValue (MessageHuman message) = Human.humanMessageToJson message
messageToValue (MessageSystem message) = System.systemMessageToJson message
messageToValue (MessageAI message) = AI.aiMessageToJson message
messageToValue (MessageTool message) = Tool.toolMessageToJson message
messageToValue (MessageChat message) = Chat.chatMessageToJson message
messageToValue (MessageFunction message) = Function.functionMessageToJson message
messageToValue (MessageRemove message) = Modifier.removeMessageToJson message

-- | Write a message-like value in its Python JSON form.
instance ToJSON MessageLike where
  toJSON (LikeMessage message) = messageToValue message
  toJSON (LikeText text) = String text
  toJSON (LikePair role content) =
    toJSON [String role, contentToValue content]
  toJSON (LikeObject value) = value
  toJSON (LikeEnvelope value) = value

-- | Read a message-like value from its Python JSON form.
instance FromJSON MessageLike where
  parseJSON (String text) = pure (LikeText text)
  parseJSON (Array values) =
    case toList values of
      [String role, content] ->
        pure (LikePair role (contentFromValue content))
      _ -> pure (LikeObject (Array values))
  parseJSON (Object objectValue) =
    case messageFromJson (Object objectValue) of
      Right message -> pure (LikeMessage message)
      Left _ -> pure (LikeObject (Object objectValue))
  parseJSON value = pure (LikeObject value)

-- | Convert a list of message-like inputs to messages.
--
-- Every input is converted with 'convertToMessage'; the first failure aborts
-- the conversion, following the Python @convert_to_messages@.
toMessages :: [MessageLike] -> Either MessageError [Message]
toMessages = traverse convertToMessage

-- | The view of a message that a provider content-block translator reads.
--
-- The view carries the content and the keyword maps as their Python JSON
-- forms, the tool calls as their Python dictionaries, and the chunk flag and
-- position. It is the boundary the content-blocks change's translators read,
-- so a translator never has to import the message records.
data MessageView = MessageView
  { viewContent :: !Value
  -- ^ The content as a JSON string or array.
  , viewToolCalls :: ![Value]
  -- ^ The valid tool calls as Python dictionaries.
  , viewToolCallChunks :: ![Value]
  -- ^ The tool-call fragments as Python dictionaries.
  , viewInvalidToolCalls :: ![Value]
  -- ^ The invalid tool calls as Python dictionaries.
  , viewAdditionalKwargs :: !(Map Text Value)
  -- ^ The provider-specific additional data.
  , viewResponseMetadata :: !(Map Text Value)
  -- ^ The response metadata.
  , viewChunkPosition :: !(Maybe AI.ChunkPosition)
  -- ^ The position of the chunk in the stream, when it is a chunk.
  , viewIsChunk :: !Bool
  -- ^ Whether the view came from a chunk.
  }
  deriving stock (Eq, Show)

-- | Build the translator view of a message.
--
-- The content is encoded as its Python JSON value, the tool calls and invalid
-- calls are written as their Python dictionaries, the keyword maps are copied
-- and a whole message has no chunk position, following the view the content
-- translators expect.
toMessageView :: Message -> MessageView
toMessageView message =
  MessageView
    { viewContent = contentToValue (Types.messageContent message)
    , viewToolCalls = map Tool.toolCallToJson (Types.messageToolCalls message)
    , viewToolCallChunks = []
    , viewInvalidToolCalls =
        map Tool.invalidToolCallToJson (Types.messageInvalidToolCalls message)
    , viewAdditionalKwargs = Types.messageAdditionalKwargs message
    , viewResponseMetadata = Types.messageResponseMetadata message
    , viewChunkPosition = Nothing
    , viewIsChunk = False
    }

-- | A provider content-block translator.
--
-- The function returns 'Nothing' when the translator declines the message, so
-- the caller falls back to its own best-effort parse.
newtype Translator = Translator
  { translateMessage :: MessageView -> Maybe [ContentBlock]
  -- ^ Translate a whole message.
  }

-- | The registered provider translators, keyed by model provider name.
newtype TranslatorRegistry = TranslatorRegistry (Map Text Translator)

-- | The registry of provider translators.
--
-- The content-blocks change supplies the provider translators; until then the
-- registry is empty, and every provider lookup falls back to the best-effort
-- parse of 'contentBlocks'.
defaultRegistry :: TranslatorRegistry
defaultRegistry = TranslatorRegistry Map.empty

-- | Look up the translator named by a model provider.
lookupTranslator :: Text -> TranslatorRegistry -> Maybe Translator
lookupTranslator provider (TranslatorRegistry registry) = Map.lookup provider registry

-- | Return the typed content blocks of a message.
--
-- An AI message uses the provider translator when its response metadata names
-- one, and otherwise falls back to the best-effort parse: the text blocks of
-- the content, the tool calls that are missing from the content and the
-- reasoning text kept in the additional data. When the response metadata marks
-- @output_version = v1@ and the content is already a block list, that list is
-- returned unchanged, following the Python @content_blocks@ property.
contentBlocks :: Message -> [ContentBlock]
contentBlocks message =
  case message of
    MessageAI ai -> aiContentBlocks ai
    _ -> baseContentBlocks (Types.messageContent message)

-- | Best-effort content blocks of a common content.
--
-- A non-empty text becomes one text block, an empty text and every empty list
-- become no blocks, and a block list is kept as the message store it.
baseContentBlocks :: Content -> [ContentBlock]
baseContentBlocks (TextContent text)
  | Text.null text = []
  | otherwise = [plainTextBlock text]
baseContentBlocks (BlockContent blocks) = blocks

-- | The typed content blocks of an AI message.
aiContentBlocks :: AI.AIMessage -> [ContentBlock]
aiContentBlocks message
  | isOutputVersionV1 metadata && isBlockContent content =
      baseContentBlocks content
  | Just provider <- modelProvider metadata
  , Just translator <- lookupTranslator provider defaultRegistry
  , Just blocks <- translateMessage translator (toMessageView (MessageAI message)) =
      blocks
  | otherwise =
      addReasoningBlock additional (addToolCallBlocks message (baseContentBlocks content))
  where
    base = AI.aiMessageBase message
    content = messageContent base
    metadata = messageResponseMetadata base
    additional = messageAdditionalKwargs base

-- | Whether response metadata marks an @output_version@ of @v1@.
isOutputVersionV1 :: Map Text Value -> Bool
isOutputVersionV1 metadata =
  Map.lookup "output_version" metadata == Just (String "v1")

-- | Read the model provider named by response metadata.
modelProvider :: Map Text Value -> Maybe Text
modelProvider metadata =
  case Map.lookup "model_provider" metadata of
    Just (String provider)
      | not (Text.null provider) -> Just provider
    _ -> Nothing

-- | Whether a content is already a block list.
isBlockContent :: Content -> Bool
isBlockContent (BlockContent _) = True
isBlockContent (TextContent _) = False

-- | Append the AI tool calls that the content does not already carry.
--
-- Every valid call that has an identifier and whose identifier is not already
-- present in a @tool_call@ content block becomes one more non-standard block,
-- following the Python fallback parser.
addToolCallBlocks :: AI.AIMessage -> [ContentBlock] -> [ContentBlock]
addToolCallBlocks message blocks = blocks <> map toolCallBlock newCalls
  where
    contentIds = mapMaybe toolCallBlockId blocks
    newCalls =
      [ call
      | call <- AI.aiToolCalls message
      , Just callId <- [Tool.toolCallId call]
      , callId `notElem` contentIds
      ]
    toolCallBlock call =
      NonStandardBlock
        NonStandardContentBlock
          { nonStandardBlockTyped = False
          , nonStandardBlockValue = Tool.toolCallToJson call
          , nonStandardBlockId = Tool.toolCallId call
          , nonStandardBlockIndex = Nothing
          }

-- | Read the identifier of a @tool_call@ content block.
toolCallBlockId :: ContentBlock -> Maybe Text
toolCallBlockId (NonStandardBlock block) =
  case nonStandardBlockValue block of
    Object fields
      | blockType fields == "tool_call" ->
          case KeyMap.lookup "id" fields of
            Just (String callId) -> Just callId
            _ -> Nothing
    _ -> Nothing
toolCallBlockId _ = Nothing

-- | Insert the reasoning text of the additional data at the front.
--
-- The reasoning block is only added when the content does not already carry a
-- reasoning block, following the Python fallback parser.
addReasoningBlock :: Map Text Value -> [ContentBlock] -> [ContentBlock]
addReasoningBlock additional blocks
  | any isReasoningBlock blocks = blocks
  | Just reasoning <- extractReasoningFromAdditionalKwargs additional =
      reasoningContentBlock reasoning : blocks
  | otherwise = blocks

-- | Whether a content block is a reasoning block.
isReasoningBlock :: ContentBlock -> Bool
isReasoningBlock (NonStandardBlock block) =
  blockValueType (nonStandardBlockValue block) == Just "reasoning"
isReasoningBlock (ReasoningBlock _) = True
isReasoningBlock _ = False

-- | Read the type of a non-standard block value.
blockValueType :: Value -> Maybe Text
blockValueType (Object fields) = Just (blockType fields)
blockValueType _ = Nothing

-- | Build a reasoning block from its text.
reasoningContentBlock :: Text -> ContentBlock
reasoningContentBlock reasoning =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockTyped = False
      , nonStandardBlockValue =
          object
            [ "type" .= ("reasoning" :: Text)
            , "reasoning" .= reasoning
            ]
      , nonStandardBlockId = Nothing
      , nonStandardBlockIndex = Nothing
      }

-- | Extract the reasoning text kept in the additional data.
--
-- The Python message layer reads @additional_kwargs["reasoning_content"]@, a
-- string that providers such as Ollama, DeepSeek, XAI and Groq set. A missing
-- key or a value that is not text gives 'Nothing'.
extractReasoningFromAdditionalKwargs :: Map Text Value -> Maybe Text
extractReasoningFromAdditionalKwargs additional =
  case Map.lookup "reasoning_content" additional of
    Just (String reasoning) -> Just reasoning
    _ -> Nothing

-- | Build a plain text block.
plainTextBlock :: Text -> ContentBlock
plainTextBlock text =
  TextBlock
    TextContentBlock
      { textBlockText = text
      , textBlockAnnotations = []
      , textBlockId = Nothing
      , textBlockIndex = Nothing
      , textBlockExtras = Map.empty
      }

-- | Read a message from its Python @{type, data}@ envelope.
--
-- The reader dispatches on the @type@ key over the six message types, the
-- remove message and the six chunk types. A chunk is converted to its parent
-- message with 'messageChunkToMessage', so the result is always a 'Message'. A
-- bare data object is accepted too, because it carries the same @type@ key. A
-- serializable constructor envelope is read structurally through
-- 'convertEnvelope'.
messageFromJson :: Value -> Either MessageError Message
messageFromJson value
  | isEnvelope value = convertEnvelope value
  | otherwise = do
      typeName <- messageTypeField value
      case typeName of
        "human" -> MessageHuman <$> Human.humanMessageFromJson value
        "system" -> MessageSystem <$> System.systemMessageFromJson value
        "ai" -> MessageAI <$> AI.aiMessageFromJson value
        "tool" -> MessageTool <$> Tool.toolMessageFromJson value
        "chat" -> MessageChat <$> Chat.chatMessageFromJson value
        "function" -> MessageFunction <$> Function.functionMessageFromJson value
        "remove" -> MessageRemove <$> Modifier.removeMessageFromJson value
        _
          | isChunkTypeName typeName ->
              messageChunkToMessage <$> messageChunkFromJson value
          | otherwise -> Left (unexpectedMessageType typeName)

-- | Read a list of messages from their Python dictionary forms.
--
-- Every value is read with 'messageFromJson'; the first failure aborts the
-- conversion, following the Python @messages_from_dict@.
messagesFromJson :: [Value] -> Either MessageError [Message]
messagesFromJson = traverse messageFromJson

-- | The output form of 'getBufferString'.
data BufferFormat
  = PrefixFormat
  -- ^ Render each message as a @Role: content@ line.
  | XmlFormat
  -- ^ Render each message as a @\<message type="role"\>@ element.
  deriving stock (Eq, Show)

-- | The options of 'getBufferString'.
--
-- The five prefixes and the separator default to the Python values through
-- 'defaultBufferOptions'; every field is configurable. The format selects the
-- prefix or the XML renderer.
data BufferOptions = BufferOptions
  { bufferHumanPrefix :: !Text
  -- ^ The prefix or type name of a human message.
  , bufferAiPrefix :: !Text
  -- ^ The prefix or type name of an AI message.
  , bufferSystemPrefix :: !Text
  -- ^ The prefix or type name of a system message.
  , bufferFunctionPrefix :: !Text
  -- ^ The prefix or type name of a function message.
  , bufferToolPrefix :: !Text
  -- ^ The prefix or type name of a tool message.
  , bufferSeparator :: !Text
  -- ^ The separator between two rendered messages.
  , bufferFormat :: !BufferFormat
  -- ^ The output form, prefix or XML.
  }
  deriving stock (Eq, Show)

-- | The Python defaults of the buffer string.
--
-- The prefixes are @Human@, @AI@, @System@, @Function@ and @Tool@, the
-- separator is a newline and the format is the prefix form.
defaultBufferOptions :: BufferOptions
defaultBufferOptions =
  BufferOptions
    { bufferHumanPrefix = "Human"
    , bufferAiPrefix = "AI"
    , bufferSystemPrefix = "System"
    , bufferFunctionPrefix = "Function"
    , bufferToolPrefix = "Tool"
    , bufferSeparator = "\n"
    , bufferFormat = PrefixFormat
    }

-- | Read a buffer format from its Python text.
--
-- The two supported names are @prefix@ and @xml@; any other name is a
-- 'MessageError' naming both, following the Python @ValueError@.
bufferFormatFromText :: Text -> Either MessageError BufferFormat
bufferFormatFromText "prefix" = Right PrefixFormat
bufferFormatFromText "xml" = Right XmlFormat
bufferFormatFromText other =
  Left
    ( MessageError
        ( "Unrecognized format="
            <> bufferPythonRepr (String other)
            <> ". Supported formats are 'prefix' and 'xml'."
        )
    )

-- | Render a list of messages as one text.
--
-- The prefix form writes @prefix: text@ for every message and joins them with
-- the separator; an AI message appends its tool calls, or its legacy function
-- call when it has no tool calls. The XML form wraps every message in a
-- @\<message type="role"\>@ element, escapes the content and the attribute
-- values, and abbreviates a call identifier longer than 64 characters. A
-- remove message has no speaker and is refused in both forms.
getBufferString :: BufferOptions -> [Message] -> Either MessageError Text
getBufferString options messages =
  Text.intercalate (bufferSeparator options)
    <$> traverse (renderMessage options) messages

-- | Render one message in the selected format.
renderMessage :: BufferOptions -> Message -> Either MessageError Text
renderMessage options message =
  case bufferFormat options of
    PrefixFormat -> renderPrefix options message
    XmlFormat -> renderXml options message

-- | Render one message in the prefix form.
renderPrefix :: BufferOptions -> Message -> Either MessageError Text
renderPrefix options message = do
  role <- prefixRole options message
  let content = messageText (messageContentOf message)
      toolInfo = prefixToolInfo message
  pure (role <> ": " <> content <> toolInfo)

-- | Read the prefix of a message in the prefix form.
prefixRole :: BufferOptions -> Message -> Either MessageError Text
prefixRole options message =
  case message of
    MessageHuman _ -> Right (bufferHumanPrefix options)
    MessageAI _ -> Right (bufferAiPrefix options)
    MessageSystem _ -> Right (bufferSystemPrefix options)
    MessageFunction _ -> Right (bufferFunctionPrefix options)
    MessageTool _ -> Right (bufferToolPrefix options)
    MessageChat chat -> Right (Chat.chatMessageRole chat)
    MessageRemove _ -> Left (unsupportedBufferMessage message)

-- | The tool information the prefix form appends to an AI message.
--
-- The Python function appends @str(tool_calls)@ when the message has tool
-- calls and, only when it has none, @str(additional_kwargs["function_call"])@.
prefixToolInfo :: Message -> Text
prefixToolInfo (MessageAI message) =
  case AI.aiToolCalls message of
    [] ->
      case Map.lookup "function_call" (messageAdditionalKwargs (AI.aiMessageBase message)) of
        Just functionCall -> bufferPythonRepr functionCall
        Nothing -> ""
    calls -> bufferPythonRepr (toJSON (map toolCallValue calls))
prefixToolInfo _ = ""

-- | Write a tool call as the Python dictionary the prefix form prints.
--
-- The keys follow the Python @tool_call@ factory order so that the printed
-- text keeps the same shape as @str(message.tool_calls)@.
toolCallValue :: Tool.ToolCall -> Value
toolCallValue call =
  object
    ( [ "name" .= Tool.toolCallName call
      , "args" .= Tool.toolCallArgs call
      , "id" .= Tool.toolCallId call
      ]
        <> maybe [] (\marker -> ["type" .= marker]) (Tool.toolCallType call)
    )

-- | Render one message in the XML form.
renderXml :: BufferOptions -> Message -> Either MessageError Text
renderXml options message = do
  messageType <- xmlRole options message
  let contentParts = xmlContentParts (messageContentOf message)
  case message of
    MessageAI ai ->
      let toolCalls = AI.aiToolCalls ai
          hasToolCalls = not (null toolCalls)
          hasFunctionCall =
            null toolCalls
              && Map.member
                "function_call"
                (messageAdditionalKwargs (AI.aiMessageBase ai))
       in if hasToolCalls || hasFunctionCall
            then pure (renderXmlNested messageType contentParts toolCalls hasFunctionCall ai)
            else pure (renderXmlSimple messageType contentParts)
    _ -> pure (renderXmlSimple messageType contentParts)

-- | Read the XML type attribute of a message.
--
-- The five standard prefixes are lowercased; a chat message keeps its own role
-- unchanged, following the Python @_get_message_type_str@.
xmlRole :: BufferOptions -> Message -> Either MessageError Text
xmlRole options message =
  case message of
    MessageHuman _ -> Right (Text.toLower (bufferHumanPrefix options))
    MessageAI _ -> Right (Text.toLower (bufferAiPrefix options))
    MessageSystem _ -> Right (Text.toLower (bufferSystemPrefix options))
    MessageFunction _ -> Right (Text.toLower (bufferFunctionPrefix options))
    MessageTool _ -> Right (Text.toLower (bufferToolPrefix options))
    MessageChat chat -> Right (Chat.chatMessageRole chat)
    MessageRemove _ -> Left (unsupportedBufferMessage message)

-- | Render a message without tool calls as a flat XML element.
renderXmlSimple :: Text -> [Text] -> Text
renderXmlSimple messageType contentParts =
  "<message type="
    <> quoteAttribute messageType
    <> ">"
    <> Text.intercalate " " contentParts
    <> "</message>"

-- | Render an AI message with tool calls or a legacy function call.
renderXmlNested :: Text -> [Text] -> [Tool.ToolCall] -> Bool -> AI.AIMessage -> Text
renderXmlNested messageType contentParts toolCalls hasFunctionCall message =
  Text.intercalate
    "\n"
    ( ["<message type=" <> quoteAttribute messageType <> ">"]
        <> contentElement
        <> toolCallElements
        <> ["</message>"]
    )
  where
    contentElement
      | null contentParts = []
      | otherwise =
          ["  <content>" <> Text.intercalate " " contentParts <> "</content>"]

    toolCallElements
      | not (null toolCalls) = map renderToolCall toolCalls
      | hasFunctionCall = [renderFunctionCall message]
      | otherwise = []

-- | Render one tool call as a nested XML element.
renderToolCall :: Tool.ToolCall -> Text
renderToolCall call =
  "  <tool_call id="
    <> quoteAttribute (abbreviateToolCallId (maybe "" id (Tool.toolCallId call)))
    <> " name="
    <> quoteAttribute (Tool.toolCallName call)
    <> ">"
    <> escapeXml (pythonJson (Tool.toolCallArgs call))
    <> "</tool_call>"

-- | Render the legacy function call of an AI message.
renderFunctionCall :: AI.AIMessage -> Text
renderFunctionCall message =
  "  <function_call name="
    <> quoteAttribute functionName
    <> ">"
    <> escapeXml functionArguments
    <> "</function_call>"
  where
    (functionName, functionArguments) =
      case Map.lookup "function_call" (messageAdditionalKwargs (AI.aiMessageBase message)) of
        Just (Object fields) ->
          ( pythonStr (orEmpty (KeyMap.lookup "name" fields))
          , pythonStr (orDefault (String "{}") (KeyMap.lookup "arguments" fields))
          )
        _ -> ("", "{}")

-- | Read the content of a message.
messageContentOf :: Message -> Content
messageContentOf (MessageHuman message) = messageContent (Human.humanMessageBase message)
messageContentOf (MessageSystem message) = messageContent (System.systemMessageBase message)
messageContentOf (MessageAI message) = messageContent (AI.aiMessageBase message)
messageContentOf (MessageTool message) = messageContent (Tool.toolMessageBase message)
messageContentOf (MessageChat message) = messageContent (Chat.chatMessageBase message)
messageContentOf (MessageFunction message) = messageContent (Function.functionMessageBase message)
messageContentOf (MessageRemove _) = TextContent ""

-- | The error raised for a message type the buffer string does not support.
unsupportedBufferMessage :: Message -> MessageError
unsupportedBufferMessage message =
  MessageError ("Got unsupported message type: " <> Text.pack (show message))

-- | Format the content blocks of a message for the XML form.
--
-- A text block contributes its escaped text when non-empty. A non-standard
-- block is formatted by 'formatContentBlockXml' when the block type is one of
-- the supported multimodal or server-tool arms, and skipped otherwise.
xmlContentParts :: Content -> [Text]
xmlContentParts (TextContent text)
  | Text.null text = []
  | otherwise = [escapeXml text]
xmlContentParts (BlockContent blocks) = concatMap blockParts blocks
  where
    blockParts (TextBlock block)
      | Text.null (textBlockText block) = []
      | otherwise = [escapeXml (textBlockText block)]
    blockParts (NonStandardBlock block) =
      maybe [] pure (formatContentBlockXml (nonStandardBlockValue block))
    blockParts _ = []

-- | Format one non-standard content block as XML.
--
-- The port follows the Python @_format_content_block_xml@: base64 payloads are
-- skipped, text, reasoning, image, audio and video blocks render their payload
-- or URL, a plain-text document and the server tool call and result truncate
-- their payload to 500 characters, and an unknown block is skipped.
formatContentBlockXml :: Value -> Maybe Text
formatContentBlockXml (Object fields)
  | hasBase64Data fields = Nothing
  | otherwise =
      case blockType fields of
        "text" -> nonEmptyText (KeyMap.lookup "text" fields) escapeXml
        "reasoning" ->
          case KeyMap.lookup "reasoning" fields of
            Just (String reasoning)
              | not (Text.null reasoning) ->
                  Just ("<reasoning>" <> escapeXml reasoning <> "</reasoning>")
            _ -> Nothing
        "image" -> mediaElement "image" fields
        "audio" -> mediaElement "audio" fields
        "video" -> mediaElement "video" fields
        "image_url" -> openAIImageElement fields
        "text-plain" ->
          nonEmptyText
            (KeyMap.lookup "text" fields)
            (escapeXml . truncateXmlPayload)
        "server_tool_call" -> serverToolCallElement fields
        "server_tool_result" -> serverToolResultElement fields
        _ -> Nothing
formatContentBlockXml _ = Nothing

-- | Render a text field, escaping it, when it is a non-empty string.
nonEmptyText :: Maybe Value -> (Text -> Text) -> Maybe Text
nonEmptyText (Just (String text)) renderer
  | not (Text.null text) = Just (renderer text)
nonEmptyText _ _ = Nothing

-- | Render an image, audio or video block whose payload is a URL or a file id.
mediaElement :: Text -> KeyMap.KeyMap Value -> Maybe Text
mediaElement elementName fields =
  case KeyMap.lookup "url" fields of
    Just (String url)
      | not (Text.null url) ->
          Just
            ( "<"
                <> elementName
                <> " url="
                <> quoteAttribute url
                <> " />"
            )
    _ ->
      case KeyMap.lookup "file_id" fields of
        Just (String fileId)
          | not (Text.null fileId) ->
              Just
                ( "<"
                    <> elementName
                    <> " file_id="
                    <> quoteAttribute fileId
                    <> " />"
                )
        _ -> Nothing

-- | Render an OpenAI-style @image_url@ block when its URL is not inline data.
openAIImageElement :: KeyMap.KeyMap Value -> Maybe Text
openAIImageElement fields =
  case KeyMap.lookup "image_url" fields of
    Just (Object imageUrl) ->
      case KeyMap.lookup "url" imageUrl of
        Just (String url)
          | not (Text.null url)
          , not ("data:" `Text.isPrefixOf` url) ->
              Just ("<image url=" <> quoteAttribute url <> " />")
        _ -> Nothing
    _ -> Nothing

-- | Render a server tool call block, truncating its argument JSON.
serverToolCallElement :: KeyMap.KeyMap Value -> Maybe Text
serverToolCallElement fields =
  Just
    ( "<server_tool_call id="
        <> quoteAttribute (pythonStr (orEmpty (KeyMap.lookup "id" fields)))
        <> " name="
        <> quoteAttribute (pythonStr (orEmpty (KeyMap.lookup "name" fields)))
        <> ">"
        <> escapeXml (truncateXmlPayload argumentText)
        <> "</server_tool_call>"
    )
  where
    argumentText =
      pythonJson (orDefault (Object mempty) (KeyMap.lookup "args" fields))

-- | Render a server tool result block, truncating its output JSON.
serverToolResultElement :: KeyMap.KeyMap Value -> Maybe Text
serverToolResultElement fields =
  Just
    ( "<server_tool_result tool_call_id="
        <> quoteAttribute (pythonStr (orEmpty (KeyMap.lookup "tool_call_id" fields)))
        <> " status="
        <> quoteAttribute (pythonStr (orEmpty (KeyMap.lookup "status" fields)))
        <> ">"
        <> outputText
        <> "</server_tool_result>"
    )
  where
    outputText =
      case KeyMap.lookup "output" fields of
        Just output
          | isTruthy output ->
              escapeXml (truncateXmlPayload (pythonJson output))
        _ -> ""

-- | Read the type of a content block, defaulting to the empty text.
blockType :: KeyMap.KeyMap Value -> Text
blockType fields =
  case KeyMap.lookup "type" fields of
    Just (String text) -> text
    _ -> ""

-- | Whether a content block carries base64-encoded data.
hasBase64Data :: KeyMap.KeyMap Value -> Bool
hasBase64Data fields =
  isTruthy (orDefault Null (KeyMap.lookup "base64" fields))
    || isDataUrl (KeyMap.lookup "url" fields)
    || case KeyMap.lookup "image_url" fields of
      Just (Object imageUrl) -> isDataUrl (KeyMap.lookup "url" imageUrl)
      _ -> False

-- | Whether a value is a @data:@ URL.
isDataUrl :: Maybe Value -> Bool
isDataUrl (Just (String url)) = "data:" `Text.isPrefixOf` url
isDataUrl _ = False

-- | The maximum length of a truncated XML payload.
xmlPayloadLimit :: Int
xmlPayloadLimit = 500

-- | Truncate a payload to 500 characters, appending an ellipsis when cut.
truncateXmlPayload :: Text -> Text
truncateXmlPayload text
  | Text.length text <= xmlPayloadLimit = text
  | otherwise = Text.take xmlPayloadLimit text <> "..."

-- | The display limit of a tool call identifier in the XML form.
toolCallIdDisplayLimit :: Int
toolCallIdDisplayLimit = 64

-- | Abbreviate a tool call identifier longer than 64 characters.
abbreviateToolCallId :: Text -> Text
abbreviateToolCallId toolCallId
  | Text.length toolCallId > toolCallIdDisplayLimit =
      Text.take toolCallIdDisplayLimit toolCallId <> "..."
  | otherwise = toolCallId

-- | Escape the text content of an XML element.
escapeXml :: Text -> Text
escapeXml =
  Text.replace ">" "&gt;"
    . Text.replace "<" "&lt;"
    . Text.replace "&" "&amp;"

-- | Quote and escape an XML attribute value, following Python's @quoteattr@.
quoteAttribute :: Text -> Text
quoteAttribute value
  | Text.any (== '"') escaped =
      if Text.any (== '\'') escaped
        then "\"" <> Text.replace "\"" "&quot;" escaped <> "\""
        else "'" <> escaped <> "'"
  | otherwise = "\"" <> escaped <> "\""
  where
    escaped = escapeXml value

-- | Render a JSON value as Python's @json.dumps@ does by default.
pythonJson :: Value -> Text
pythonJson (Object fields) =
  "{"
    <> Text.intercalate
      ", "
      [ jsonString (Key.toText key) <> ": " <> pythonJson value
      | (key, value) <- KeyMap.toList fields
      ]
    <> "}"
pythonJson (Array values) =
  "[" <> Text.intercalate ", " (map pythonJson (toList values)) <> "]"
pythonJson (String text) = jsonString text
pythonJson value@(Number _) = decodeUtf8 (Lazy.toStrict (encode value))
pythonJson (Bool True) = "true"
pythonJson (Bool False) = "false"
pythonJson Null = "null"

-- | Render a text as a JSON string, keeping non-ASCII characters.
jsonString :: Text -> Text
jsonString = decodeUtf8 . Lazy.toStrict . encode

-- | Render a value as Python's @str@ does.
pythonStr :: Value -> Text
pythonStr (String text) = text
pythonStr value = bufferPythonRepr value

-- | Render a value as Python's @repr@ does.
bufferPythonRepr :: Value -> Text
bufferPythonRepr (String text) =
  "'" <> Text.replace "'" "\\'" (Text.replace "\\" "\\\\" text) <> "'"
bufferPythonRepr Null = "None"
bufferPythonRepr (Bool True) = "True"
bufferPythonRepr (Bool False) = "False"
bufferPythonRepr value@(Number _) = pythonJson value
bufferPythonRepr (Array values) =
  "[" <> Text.intercalate ", " (map bufferPythonRepr (toList values)) <> "]"
bufferPythonRepr (Object fields) =
  "{"
    <> Text.intercalate
      ", "
      [ bufferPythonRepr (String (Key.toText key))
          <> ": "
          <> bufferPythonRepr value
      | (key, value) <- KeyMap.toList fields
      ]
    <> "}"

-- | The Python @value or ""@ default.
orEmpty :: Maybe Value -> Value
orEmpty Nothing = String ""
orEmpty (Just value)
  | isTruthy value = value
  | otherwise = String ""

-- | The Python @value or default@ default.
orDefault :: Value -> Maybe Value -> Value
orDefault fallback Nothing = fallback
orDefault fallback (Just value)
  | isTruthy value = value
  | otherwise = fallback

-- | Test whether a JSON value is truthy in the Python sense.
isTruthy :: Value -> Bool
isTruthy Null = False
isTruthy (Bool value) = value
isTruthy (Number number) = number /= 0
isTruthy (String text) = not (Text.null text)
isTruthy (Array values) = not (null values)
isTruthy (Object values) = not (KeyMap.null values)

-- | Read a message chunk from its Python @{type, data}@ envelope.
--
-- The reader dispatches on the chunk type name; an unexpected name is a
-- 'MessageError' that names it. The chunk parsers keep the tool-call fragments
-- and the chunk position.
messageChunkFromJson :: Value -> Either MessageError MessageChunk
messageChunkFromJson value = do
  typeName <- messageTypeField value
  case typeName of
    "HumanMessageChunk" -> HumanChunk <$> Human.humanMessageChunkFromJson value
    "SystemMessageChunk" -> SystemChunk <$> System.systemMessageChunkFromJson value
    "AIMessageChunk" -> AIChunk <$> AI.aiMessageChunkFromJson value
    "ToolMessageChunk" -> ToolChunk <$> Tool.toolMessageChunkFromJson value
    "ChatMessageChunk" -> ChatChunk <$> Chat.chatMessageChunkFromJson value
    "FunctionMessageChunk" ->
      FunctionChunk <$> Function.functionMessageChunkFromJson value
    _ -> Left (unexpectedMessageType typeName)

-- | Read the Python type name of a message object.
--
-- The name is read from the top-level @type@ key of an envelope and, for a
-- bare data object, from its own @type@ key.
messageTypeField :: Value -> Either MessageError Text
messageTypeField (Object envelope) =
  case KeyMap.lookup "type" envelope of
    Just (String typeName) -> Right typeName
    _ ->
      case KeyMap.lookup "data" envelope of
        Just (Object dataObject) ->
          case KeyMap.lookup "type" dataObject of
            Just (String typeName) -> Right typeName
            _ -> Left missingMessageType
        _ -> Left missingMessageType
messageTypeField _ = Left missingMessageType

-- | The error raised when an object has no message type.
missingMessageType :: MessageError
missingMessageType =
  MessageError
    "messageFromJson: the message object has no type field"

-- | The error raised for a type name outside the dispatch, copied from Python.
unexpectedMessageType :: Text -> MessageError
unexpectedMessageType typeName =
  MessageError ("Got unexpected message type: " <> typeName)

-- | Whether a Python type name is one of the six chunk type names.
isChunkTypeName :: Text -> Bool
isChunkTypeName typeName =
  typeName
    `elem` [ "HumanMessageChunk"
           , "SystemMessageChunk"
           , "AIMessageChunk"
           , "ToolMessageChunk"
           , "ChatMessageChunk"
           , "FunctionMessageChunk"
           ]

-- | Convert one message-like input to a message.
--
-- A message is returned unchanged, a text becomes a human message, a pair
-- becomes a message of the named role, and an object or an envelope is read
-- structurally. A role that is not one of the accepted names is a
-- 'MessageError' naming them.
convertToMessage :: MessageLike -> Either MessageError Message
convertToMessage (LikeMessage message) = Right message
convertToMessage (LikeText text) =
  Right (MessageHuman (Human.HumanMessage (bareBaseMessage (TextContent text))))
convertToMessage (LikePair role content) =
  createTypedMessage role content Map.empty Map.empty Nothing Nothing Nothing Nothing
convertToMessage (LikeObject value) = convertObject value
convertToMessage (LikeEnvelope value) = convertEnvelope value

-- | Convert an object, detecting the constructor envelope structurally.
convertObject :: Value -> Either MessageError Message
convertObject value
  | isEnvelope value = convertEnvelope value
  | otherwise = objectToMessage value

-- | Convert a message object read from its @role@ or @type@ key.
objectToMessage :: Value -> Either MessageError Message
objectToMessage (Object fields) = do
  role <- readRole fields
  let content = readContent fields
      name = optionalText "name" fields
      toolCallId = optionalText "tool_call_id" fields
      identifier = optionalText "id" fields
      response = readObjectField "response_metadata" fields
      extra = readExtraFields fields
  toolCalls <- readToolCallsField fields
  createTypedMessage
    role
    content
    extra
    response
    name
    toolCallId
    identifier
    toolCalls
objectToMessage _ =
  Left (MessageError "convertToMessage: expected a JSON object")

-- | Convert a serializable constructor envelope.
--
-- The envelope has the Python shape
-- @{"lc": 1, "type": "constructor", "id": [..., ClassName], "kwargs": {...}}@.
-- The last identifier is looked up in a hardcoded allowlist of the message and
-- chunk class names, and the keyword arguments are handed to the concrete
-- reader for that class. A chunk is converted to its parent message with
-- 'messageChunkToMessage', so the result is always a 'Message'. A value that
-- is not an envelope is read as an object.
convertEnvelope :: Value -> Either MessageError Message
convertEnvelope value@(Object envelope) =
  case
      ( KeyMap.lookup "lc" envelope
      , KeyMap.lookup "type" envelope
      , KeyMap.lookup "id" envelope
      , KeyMap.lookup "kwargs" envelope
      )
    of
      (Just (Number 1), Just (String "constructor"), Just (Array identifiers), Just (Object fields))
        | not (null identifiers) ->
            case constructorMessage (lastText (toList identifiers)) of
              Just reader -> reader (Object fields)
              Nothing -> objectToMessage value
      _ -> objectToMessage value
convertEnvelope value = objectToMessage value

-- | Read the role of an object, preferring @role@ over @type@.
readRole :: KeyMap.KeyMap Value -> Either MessageError Text
readRole fields =
  case KeyMap.lookup "role" fields of
    Just (String role) -> Right role
    Just _ -> missingRole
    Nothing ->
      case KeyMap.lookup "type" fields of
        Just (String role) -> Right role
        _ -> missingRole
  where
    missingRole =
      Left
        ( MessageError
            "convertToMessage: the message object has no role or type field"
        )

-- | Read the content of an object, defaulting to an empty text.
readContent :: KeyMap.KeyMap Value -> Content
readContent fields =
  case KeyMap.lookup "content" fields of
    Nothing -> TextContent ""
    Just Null -> TextContent ""
    Just value -> contentFromValue value

-- | Read the leftover object fields as the additional data.
--
-- The reserved keys are removed, and a nested @additional_kwargs@ object is
-- merged on top, matching the Python @_create_message_from_message_type@.
readExtraFields :: KeyMap.KeyMap Value -> Map Text Value
readExtraFields fields =
  Map.union nested (mapFromKeyMap leftover)
  where
    leftover =
      KeyMap.fromList
        [ (key, value)
        | (key, value) <- KeyMap.toList fields
        , Key.toText key `notElem` reservedFields
        ]

    nested =
      case KeyMap.lookup "additional_kwargs" fields of
        Just (Object values) -> mapFromKeyMap values
        _ -> Map.empty

-- | The keys the conversion reads as fields rather than additional data.
reservedFields :: [Text]
reservedFields =
  [ "role"
  , "type"
  , "content"
  , "name"
  , "tool_call_id"
  , "tool_calls"
  , "id"
  , "response_metadata"
  , "additional_kwargs"
  ]

-- | Read an object field as a map, defaulting to the empty map.
readObjectField :: Key -> KeyMap.KeyMap Value -> Map Text Value
readObjectField key fields =
  case KeyMap.lookup key fields of
    Just (Object values) -> mapFromKeyMap values
    _ -> Map.empty

-- | Read the @tool_calls@ field and parse each entry.
readToolCallsField ::
  KeyMap.KeyMap Value ->
  Either MessageError (Maybe [Tool.ToolCall])
readToolCallsField fields =
  case KeyMap.lookup "tool_calls" fields of
    Nothing -> Right Nothing
    Just Null -> Right Nothing
    Just (Array values) -> Just <$> traverse parseToolCall (toList values)
    Just _ ->
      Left
        ( MessageError
            "convertToMessage: the tool_calls field is not an array"
        )

-- | Parse one tool call, converting the OpenAI @function@ shape.
parseToolCall :: Value -> Either MessageError Tool.ToolCall
parseToolCall (Object call) =
  case KeyMap.lookup "function" call of
    Just (Object functionObject) -> do
      name <- requiredFunctionName functionObject
      arguments <- parseArguments (KeyMap.lookup "arguments" functionObject)
      pure
        Tool.ToolCall
          { Tool.toolCallId = optionalText "id" call
          , Tool.toolCallName = name
          , Tool.toolCallArgs = arguments
          , Tool.toolCallType = Just Tool.toolCallTypeName
          }
    _ -> Tool.toolCallFromJson (Object call)
parseToolCall value = Tool.toolCallFromJson value

-- | Read the required name of an OpenAI @function@ tool call.
requiredFunctionName :: KeyMap.KeyMap Value -> Either MessageError Text
requiredFunctionName functionObject =
  case KeyMap.lookup "name" functionObject of
    Just (String name) -> Right name
    _ ->
      Left
        ( MessageError
            "convertToMessage: an OpenAI tool call needs a function name"
        )

-- | Parse the @arguments@ text of an OpenAI tool call as JSON.
parseArguments :: Maybe Value -> Either MessageError Value
parseArguments Nothing = Right (Object mempty)
parseArguments (Just (String rawArguments)) =
  case eitherDecodeStrict' (encodeUtf8 rawArguments) :: Either String Value of
    Right arguments -> Right arguments
    Left _ ->
      Left
        ( MessageError
            "convertToMessage: the tool call arguments are not valid JSON"
        )
parseArguments (Just arguments) = Right arguments

-- | Build a message of the given role from the common fields.
createTypedMessage ::
  Text ->
  Content ->
  Map Text Value ->
  Map Text Value ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe [Tool.ToolCall] ->
  Either MessageError Message
createTypedMessage role content extra response name toolCallId identifier toolCalls =
  case role of
    "human" -> humanMessage
    "user" -> humanMessage
    "ai" -> aiMessage
    "assistant" -> aiMessage
    "system" -> systemMessage extra
    "developer" ->
      systemMessage
        (Map.insert "__openai_role__" (String "developer") extra)
    "function" -> do
      functionName <- requireName
      Right
        ( MessageFunction
            (Function.FunctionMessage (baseMessage extra) functionName)
        )
    "tool" -> do
      callId <- requireToolCallId
      status <- readStatus extra
      let artifact = readArtifact extra
          toolExtra = Map.delete "artifact" (Map.delete "status" extra)
      Right
        ( MessageTool
            Tool.ToolMessage
              { Tool.toolMessageBase = baseMessage toolExtra
              , Tool.toolMessageCallId = callId
              , Tool.toolMessageArtifact = artifact
              , Tool.toolMessageStatus = status
              }
        )
    "remove" -> do
      removeId <- requireIdentifier
      Right (MessageRemove (Modifier.newRemoveMessage removeId))
    _ -> Left (unexpectedRole role)
  where
    humanMessage =
      Right
        ( MessageHuman
            (Human.HumanMessage (baseMessage (Map.delete "example" extra)))
        )

    aiMessage =
      Right
        ( MessageAI
            ( AI.newAIMessage
                (baseMessage (Map.delete "example" extra))
                (maybe [] id toolCalls)
                []
                Nothing
            )
        )

    systemMessage additionalData =
      Right
        ( MessageSystem
            (System.SystemMessage (baseMessage additionalData))
        )

    requireName =
      case name of
        Just functionName -> Right functionName
        Nothing ->
          Left
            ( MessageError
                "convertToMessage: a function message needs a name"
            )

    requireToolCallId =
      case toolCallId of
        Just callId -> Right callId
        Nothing ->
          Left
            ( MessageError
                "convertToMessage: a tool message needs a tool_call_id"
            )

    requireIdentifier =
      case identifier of
        Just removeId -> Right removeId
        Nothing ->
          Left
            ( MessageError
                "convertToMessage: a remove message needs an id"
            )

    baseMessage additionalData =
      BaseMessage
        { messageContent = content
        , messageAdditionalKwargs = additionalData
        , messageResponseMetadata = response
        , messageName = name
        , messageId = identifier
        }

-- | Read the optional artifact of a tool message.
readArtifact :: Map Text Value -> Maybe Value
readArtifact extra =
  case Map.lookup "artifact" extra of
    Nothing -> Nothing
    Just Null -> Nothing
    Just artifact -> Just artifact

-- | Read the status of a tool message, defaulting to success.
readStatus :: Map Text Value -> Either MessageError Tool.MessageStatus
readStatus extra =
  case Map.lookup "status" extra of
    Nothing -> Right Tool.MessageSuccess
    Just Null -> Right Tool.MessageSuccess
    Just (String status) ->
      case Tool.messageStatusFromText status of
        Just parsed -> Right parsed
        Nothing ->
          Left
            ( MessageError
                "convertToMessage: the tool status is not success or error"
            )
    Just _ ->
      Left
        ( MessageError
            "convertToMessage: the tool status is not success or error"
        )

-- | The error raised for an unrecognised role, copied from the Python text.
unexpectedRole :: Text -> MessageError
unexpectedRole role =
  MessageError
    ( "Unexpected message type: '"
        <> role
        <> "'. Use one of 'human', 'user', 'ai', 'assistant', 'function', "
        <> "'tool', 'system', or 'developer'."
    )

-- | The empty common fields of a bare text conversion.
bareBaseMessage :: Content -> BaseMessage
bareBaseMessage content =
  BaseMessage
    { messageContent = content
    , messageAdditionalKwargs = Map.empty
    , messageResponseMetadata = Map.empty
    , messageName = Nothing
    , messageId = Nothing
    }

-- | Map an envelope class name to the reader for its keyword arguments.
--
-- The allowlist covers the base message classes, the chat message class and the
-- six chunk classes. A chunk is read by 'messageChunkFromJson' and converted to
-- its parent message; the class name is forced into the data object so the
-- chunk dispatch does not depend on the keyword object's own type field.
constructorMessage :: Maybe Text -> Maybe (Value -> Either MessageError Message)
constructorMessage (Just "HumanMessage") =
  Just (fmap MessageHuman . Human.humanMessageFromJson)
constructorMessage (Just "AIMessage") =
  Just (fmap MessageAI . AI.aiMessageFromJson)
constructorMessage (Just "SystemMessage") =
  Just (fmap MessageSystem . System.systemMessageFromJson)
constructorMessage (Just "FunctionMessage") =
  Just (fmap MessageFunction . Function.functionMessageFromJson)
constructorMessage (Just "ToolMessage") =
  Just (fmap MessageTool . Tool.toolMessageFromJson)
constructorMessage (Just "ChatMessage") =
  Just (fmap MessageChat . Chat.chatMessageFromJson)
constructorMessage (Just "RemoveMessage") =
  Just (fmap MessageRemove . Modifier.removeMessageFromJson)
constructorMessage (Just "HumanMessageChunk") = Just (chunkMessage "HumanMessageChunk")
constructorMessage (Just "AIMessageChunk") = Just (chunkMessage "AIMessageChunk")
constructorMessage (Just "SystemMessageChunk") = Just (chunkMessage "SystemMessageChunk")
constructorMessage (Just "FunctionMessageChunk") = Just (chunkMessage "FunctionMessageChunk")
constructorMessage (Just "ToolMessageChunk") = Just (chunkMessage "ToolMessageChunk")
constructorMessage (Just "ChatMessageChunk") = Just (chunkMessage "ChatMessageChunk")
constructorMessage Nothing = Nothing
constructorMessage _ = Nothing

-- | Read a chunk class and convert it to its parent message.
chunkMessage :: Text -> Value -> Either MessageError Message
chunkMessage typeName value =
  messageChunkToMessage
    <$> messageChunkFromJson (withMessageType typeName value)

-- | Force the Python message type name on a data object.
withMessageType :: Text -> Value -> Value
withMessageType typeName (Object fields) =
  Object (KeyMap.insert "type" (String typeName) fields)
withMessageType _ value = value

-- | Detect the structural constructor-envelope wire shape.
isEnvelope :: Value -> Bool
isEnvelope (Object envelope) =
  isConstructor && hasIdentifiers && hasKeywordArguments
  where
    isConstructor =
      KeyMap.lookup "lc" envelope == Just (Number 1)
        && KeyMap.lookup "type" envelope == Just (String "constructor")

    hasIdentifiers =
      case KeyMap.lookup "id" envelope of
        Just (Array identifiers) -> not (null identifiers)
        _ -> False

    hasKeywordArguments =
      case KeyMap.lookup "kwargs" envelope of
        Just (Object _) -> True
        _ -> False
isEnvelope _ = False

-- | Read the last element of an identifier array as a class name.
lastText :: [Value] -> Maybe Text
lastText values =
  case reverse values of
    String text : _ -> Just text
    _ -> Nothing

-- | Convert a key map to a text map.
mapFromKeyMap :: KeyMap.KeyMap Value -> Map Text Value
mapFromKeyMap values =
  Map.fromList
    [(Key.toText key, value) | (key, value) <- KeyMap.toList values]

-- | Read an optional text field, accepting a number as its text.
optionalText :: Key -> KeyMap.KeyMap Value -> Maybe Text
optionalText key fields =
  case KeyMap.lookup key fields of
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

-- | A message type accepted by 'filterMessages'.
--
-- Python accepts either a type name such as @ai@ or a message class such as
-- @AIMessage@. The seven concrete constructors name the message classes and
-- 'NamedMessageType' carries any Python type name.
data MessageType
  = HumanMessageType
  -- ^ A human message.
  | SystemMessageType
  -- ^ A system message.
  | AIMessageType
  -- ^ An AI message.
  | ToolMessageType
  -- ^ A tool message.
  | ChatMessageType
  -- ^ A chat message.
  | FunctionMessageType
  -- ^ A function message.
  | RemoveMessageType
  -- ^ A remove message.
  | NamedMessageType !Text
  -- ^ A message type named by its Python type name.
  deriving stock (Eq, Ord, Show)

-- | How 'filterMessages' treats tool calls.
data ToolCallFilter
  = KeepToolCalls
  -- ^ Keep every tool call and every tool message.
  | DropAllToolCalls
  -- ^ Remove every AI message that has tool calls and every tool message.
  | DropToolCalls ![Text]
  -- ^ Remove the listed calls and the tool messages that answer them.
  deriving stock (Eq, Show)

-- | The include and exclude conditions of 'filterMessages'.
--
-- An empty list is no condition. With no include condition a message is
-- included unless it is excluded; with an include condition it is included
-- only when it matches one of the include lists.
data FilterOptions = FilterOptions
  { filterIncludeNames :: ![Text]
  -- ^ The message names to include.
  , filterExcludeNames :: ![Text]
  -- ^ The message names to exclude.
  , filterIncludeTypes :: ![MessageType]
  -- ^ The message types to include.
  , filterExcludeTypes :: ![MessageType]
  -- ^ The message types to exclude.
  , filterIncludeIds :: ![Text]
  -- ^ The message identifiers to include.
  , filterExcludeIds :: ![Text]
  -- ^ The message identifiers to exclude.
  , filterToolCalls :: !ToolCallFilter
  -- ^ How to treat tool calls and the messages that answer them.
  }
  deriving stock (Eq, Show)

-- | The empty filter: every message is kept and every tool call is kept.
defaultFilterOptions :: FilterOptions
defaultFilterOptions =
  FilterOptions
    { filterIncludeNames = []
    , filterExcludeNames = []
    , filterIncludeTypes = []
    , filterExcludeTypes = []
    , filterIncludeIds = []
    , filterExcludeIds = []
    , filterToolCalls = KeepToolCalls
    }

-- | Filter messages by name, type, identifier and tool call.
--
-- A message is excluded when it matches an exclude name, type or identifier.
-- With no include condition it is included unless excluded; with an include
-- condition it is included only when it matches one. The tool-call filter
-- removes whole AI and tool messages, or the listed calls together with the
-- tool messages that answer them and the matching provider @tool_use@ blocks.
-- The input messages are never changed.
filterMessages :: FilterOptions -> [Message] -> [Message]
filterMessages options = mapMaybe (filterMessage options)

-- | Filter one message, returning 'Nothing' when it is removed.
filterMessage :: FilterOptions -> Message -> Maybe Message
filterMessage options message
  | isExcluded options message = Nothing
  | otherwise = do
      kept <- applyToolCallFilter (filterToolCalls options) message
      if isIncluded options kept then Just kept else Nothing

-- | Whether a message matches an exclude name, type or identifier.
isExcluded :: FilterOptions -> Message -> Bool
isExcluded options message =
  matchesName (filterExcludeNames options) message
    || any (`messageMatchesType` message) (filterExcludeTypes options)
    || matchesId (filterExcludeIds options) message

-- | Whether a message satisfies the include conditions.
isIncluded :: FilterOptions -> Message -> Bool
isIncluded options message =
  noIncludeConditions
    || matchesName (filterIncludeNames options) message
    || any (`messageMatchesType` message) (filterIncludeTypes options)
    || matchesId (filterIncludeIds options) message
  where
    noIncludeConditions =
      null (filterIncludeNames options)
        && null (filterIncludeTypes options)
        && null (filterIncludeIds options)

-- | Whether a message carries one of the given names.
matchesName :: [Text] -> Message -> Bool
matchesName names message =
  case Types.messageName message of
    Just name -> name `elem` names
    Nothing -> False

-- | Whether a message carries one of the given identifiers.
matchesId :: [Text] -> Message -> Bool
matchesId identifiers message =
  case Types.messageId message of
    Just identifier -> identifier `elem` identifiers
    Nothing -> False

-- | Whether a message belongs to a filter message type.
messageMatchesType :: MessageType -> Message -> Bool
messageMatchesType messageType message =
  case filterMessageTypeName messageType of
    Just typeName -> Types.messageType message == typeName
    Nothing -> False

-- | The Python type name a filter condition names.
filterMessageTypeName :: MessageType -> Maybe Text
filterMessageTypeName HumanMessageType = Just "human"
filterMessageTypeName SystemMessageType = Just "system"
filterMessageTypeName AIMessageType = Just "ai"
filterMessageTypeName ToolMessageType = Just "tool"
filterMessageTypeName ChatMessageType = Just "chat"
filterMessageTypeName FunctionMessageType = Just "function"
filterMessageTypeName RemoveMessageType = Just "remove"
filterMessageTypeName (NamedMessageType typeName) = Just typeName

-- | Apply the tool-call filter to one message.
applyToolCallFilter :: ToolCallFilter -> Message -> Maybe Message
applyToolCallFilter KeepToolCalls message = Just message
applyToolCallFilter DropAllToolCalls message =
  case message of
    MessageAI message'
      | not (null (AI.aiToolCalls message')) -> Nothing
    MessageTool _ -> Nothing
    _ -> Just message
applyToolCallFilter (DropToolCalls excluded) message =
  case message of
    MessageAI message'
      | not (null (AI.aiToolCalls message')) ->
          let keptCalls = filter (keepToolCall excluded) (AI.aiToolCalls message')
           in if null keptCalls
                then Nothing
                else
                  let base = AI.aiMessageBase message'
                      keptContent =
                        dropToolUseBlocks excluded (messageContent base)
                   in Just
                        ( MessageAI
                            message'
                              { AI.aiToolCalls = keptCalls
                              , AI.aiMessageBase =
                                  base {messageContent = keptContent}
                              }
                        )
    MessageTool message'
      | Tool.toolMessageCallId message' `elem` excluded -> Nothing
    _ -> Just message

-- | Whether a tool call is kept by a list filter.
--
-- A call without an identifier cannot match the excluded identifiers, so it
-- stays, following the Python @tool_call["id"] not in exclude_tool_calls@
-- test.
keepToolCall :: [Text] -> Tool.ToolCall -> Bool
keepToolCall excluded call =
  case Tool.toolCallId call of
    Nothing -> True
    Just callId -> callId `notElem` excluded

-- | Remove the provider @tool_use@ blocks that answer an excluded call.
dropToolUseBlocks :: [Text] -> Content -> Content
dropToolUseBlocks excluded (BlockContent blocks) =
  BlockContent (filter (keepContentBlock excluded) blocks)
dropToolUseBlocks _ content = content

-- | Whether a content block survives a tool-call filter.
keepContentBlock :: [Text] -> ContentBlock -> Bool
keepContentBlock excluded (NonStandardBlock block) =
  not (isExcludedToolUseBlock excluded block)
keepContentBlock _ _ = True

-- | Whether a non-standard block is an excluded provider @tool_use@ block.
isExcludedToolUseBlock :: [Text] -> NonStandardContentBlock -> Bool
isExcludedToolUseBlock excluded block =
  blockTypeName == Just "tool_use"
    && maybe False (`elem` excluded) blockId
  where
    objectValue =
      case nonStandardBlockValue block of
        Object fields -> Just fields
        _ -> Nothing

    blockTypeName = do
      fields <- objectValue
      case KeyMap.lookup "type" fields of
        Just (String text) -> Just text
        _ -> Nothing

    blockId =
      case objectValue >>= KeyMap.lookup "id" of
        Just (String text) -> Just text
        _ -> nonStandardBlockId block

-- | Merge consecutive messages of the same type into one message.
--
-- A run of two or more messages of one type becomes a single message, except
-- that two tool messages are never merged because each answers a distinct call.
-- When both contents are non-empty texts the separator is inserted between them
-- before the contents are merged; when at least one content is a list the result
-- is a list. The later message's response metadata is cleared before the merge,
-- so the first message's response metadata and identifier are kept. Tool calls
-- are concatenated. The input messages are never changed, following the Python
-- @merge_message_runs@.
mergeMessageRuns ::
  Text ->
  [Message] ->
  Either MessageError [Message]
mergeMessageRuns separator messages =
  reverse <$> foldlM mergeRun [] messages
  where
    mergeRun [] message = Right [message]
    mergeRun accumulated@(lastMessage : earlier) message
      | staysApart message lastMessage = Right (message : accumulated)
      | otherwise = do
          merged <- mergeMessagePair separator lastMessage message
          Right (merged : earlier)

-- | Whether a message starts a new run rather than joining the previous one.
--
-- A tool message always starts a new run, even next to another tool message,
-- and a message of a different type starts a new run too.
staysApart :: Message -> Message -> Bool
staysApart message lastMessage =
  isToolMessage message
    || Types.messageType message /= Types.messageType lastMessage

-- | Whether a message is a tool message.
isToolMessage :: Message -> Bool
isToolMessage (MessageTool _) = True
isToolMessage _ = False

-- | Merge two consecutive messages of the same type into the first one.
mergeMessagePair ::
  Text ->
  Message ->
  Message ->
  Either MessageError Message
mergeMessagePair separator left right = do
  base <- mergeRunBase separator left right
  case left of
    MessageHuman _ -> Right (MessageHuman (Human.HumanMessage base))
    MessageSystem _ -> Right (MessageSystem (System.SystemMessage base))
    MessageAI leftAI ->
      case right of
        MessageAI rightAI ->
          Right
            ( MessageAI
                leftAI
                  { AI.aiMessageBase = base
                  , AI.aiToolCalls =
                      AI.aiToolCalls leftAI <> AI.aiToolCalls rightAI
                  , AI.aiInvalidToolCalls =
                      AI.aiInvalidToolCalls leftAI
                        <> AI.aiInvalidToolCalls rightAI
                  , AI.aiUsageMetadata =
                      mergeRunUsage
                        (AI.aiUsageMetadata leftAI)
                        (AI.aiUsageMetadata rightAI)
                  }
            )
        _ -> Right left
    MessageTool _ -> Right left
    MessageChat leftChat ->
      Right (MessageChat leftChat{Chat.chatMessageBase = base})
    MessageFunction leftFunction ->
      Right
        ( MessageFunction
            leftFunction{Function.functionMessageBase = base}
        )
    MessageRemove _ -> Right left

-- | Merge the common fields of two messages of a run.
--
-- The separator joins two non-empty text contents before 'Base.mergeContent'
-- merges them. The additional data merge with the dictionary rules, while the
-- response metadata, name and identifier are taken from the first message, as
-- the Python run merge clears the later response metadata and keeps the first
-- identifier.
mergeRunBase ::
  Text ->
  Message ->
  Message ->
  Either MessageError BaseMessage
mergeRunBase separator left right = do
  content <- mergeContent adjustedLeft [rightContent]
  additional <-
    case
        mergeDicts
          (Types.messageAdditionalKwargs left)
          [Types.messageAdditionalKwargs right]
      of
      Left err -> Left (mergeRunError err)
      Right merged -> Right merged
  pure
    BaseMessage
      { messageContent = content
      , messageAdditionalKwargs = additional
      , messageResponseMetadata = Types.messageResponseMetadata left
      , messageName = Types.messageName left
      , messageId = Types.messageId left
      }
  where
    leftContent = Types.messageContent left
    rightContent = Types.messageContent right
    adjustedLeft =
      case (leftContent, rightContent) of
        (TextContent leftText, TextContent rightText)
          | not (Text.null leftText)
          , not (Text.null rightText) ->
              TextContent (leftText <> separator)
        _ -> leftContent

-- | Sum the usage metadata of two merged AI messages.
--
-- Two absent usages stay absent; otherwise the optional usages add recursively
-- through 'AI.addUsage', following the Python chunk addition.
mergeRunUsage ::
  Maybe AI.UsageMetadata ->
  Maybe AI.UsageMetadata ->
  Maybe AI.UsageMetadata
mergeRunUsage Nothing Nothing = Nothing
mergeRunUsage left right = Just (AI.addUsage left right)

-- | Recover a message error from a refused run merge.
mergeRunError :: MergeError -> MessageError
mergeRunError (MergeTypeError text) = MessageError text
mergeRunError (MergeValueError text) = MessageError text

-- | The trimming strategy of 'trimMessages'.
data TrimStrategy
  = TrimFirst
  -- ^ Keep the first messages that fit within the budget.
  | TrimLast
  -- ^ Keep the last messages that fit within the budget.
  deriving stock (Eq, Show)

-- | Read a trimming strategy from its Python text.
--
-- The two supported names are @first@ and @last@; any other name is a
-- 'MessageError' naming both, following the Python @ValueError@.
trimStrategyFromText :: Text -> Either MessageError TrimStrategy
trimStrategyFromText "first" = Right TrimFirst
trimStrategyFromText "last" = Right TrimLast
trimStrategyFromText other =
  Left
    ( MessageError
        ( "Unrecognized strategy="
            <> bufferPythonRepr (String other)
            <> ". Supported strategies are 'last' and 'first'."
        )
    )

-- | How 'trimMessages' counts the tokens of a conversation.
--
-- The list and message counters are the two Python function forms. The
-- approximate shortcut uses 'countTokensApproximately' with the default
-- options. A caller that has a model counter wraps it as a list counter; the
-- chat-model module is built after this one.
data TokenCounter
  = CounterList ([Message] -> Int)
  -- ^ Count the tokens of a whole list of messages.
  | CounterMessage (Message -> Int)
  -- ^ Count the tokens of one message; the per-message counts are summed.
  | CounterApproximate
  -- ^ Count with 'countTokensApproximately' and the default options.

-- | Read a token-counter shortcut from its Python text.
--
-- The only supported shortcut is @approximate@; any other name is a
-- 'MessageError' naming it, following the Python @ValueError@.
tokenCounterFromText :: Text -> Either MessageError TokenCounter
tokenCounterFromText "approximate" = Right CounterApproximate
tokenCounterFromText other =
  Left
    ( MessageError
        ( "Invalid token_counter shortcut "
            <> bufferPythonRepr (String other)
            <> ". Available shortcuts: 'approximate'."
        )
    )

-- | The options of 'trimMessages'.
--
-- The maximum token count and the token counter are required. The strategy
-- defaults to @last@, a partial message is not allowed, no start or end type
-- is imposed, a system message at index 0 is not kept and the text splitter is
-- 'defaultTextSplitter'.
data TrimOptions = TrimOptions
  { trimMaxTokens :: !Int
  -- ^ The maximum number of tokens the result may hold.
  , trimCounter :: !TokenCounter
  -- ^ How to count the tokens of a message list.
  , trimStrategy :: !TrimStrategy
  -- ^ Whether to keep the first or the last messages.
  , trimAllowPartial :: !Bool
  -- ^ Whether to split the first message that does not fit.
  , trimStartOn :: ![MessageType]
  -- ^ The message types to start on under the @last@ strategy.
  , trimEndOn :: ![MessageType]
  -- ^ The message types to end on.
  , trimIncludeSystem :: !Bool
  -- ^ Whether to keep a system message at index 0 under the @last@ strategy.
  , trimTextSplitter :: !(Text -> [Text])
  -- ^ How to split the text of a partial message.
  }

-- | The default trimming options.
--
-- The budget is empty and the counter is the approximate shortcut; a caller
-- overrides both. The strategy is @last@ and no optional rule is enabled,
-- following the shape of the other option records of this module.
defaultTrimOptions :: TrimOptions
defaultTrimOptions =
  TrimOptions
    { trimMaxTokens = 0
    , trimCounter = CounterApproximate
    , trimStrategy = TrimLast
    , trimAllowPartial = False
    , trimStartOn = []
    , trimEndOn = []
    , trimIncludeSystem = False
    , trimTextSplitter = defaultTextSplitter
    }

-- | Split a text on newlines, keeping the newline on every piece but the last.
--
-- The splitter mirrors the Python @_default_text_splitter@, so concatenating
-- the pieces gives back the original text.
defaultTextSplitter :: Text -> [Text]
defaultTextSplitter text =
  case Text.splitOn "\n" text of
    [] -> [text]
    splits -> map (<> "\n") (init splits) <> [last splits]

-- | Trim a conversation to a maximum token count.
--
-- The @first@ strategy keeps the first messages within the budget and the
-- @last@ strategy keeps the last ones. The @endOn@ types drop every message
-- after the last occurrence of one of them, the @startOn@ types drop every
-- message before the first occurrence under @last@, and @includeSystem@ keeps a
-- system message at index 0 under @last@. When @allowPartial@ is set, the first
-- message that does not fit is split with the configured text splitter, keeping
-- its first part under @first@ and its last part under @last@. The @startOn@ and
-- @includeSystem@ rules are refused with @first@. A caller that needs the
-- Python shortcut reads it with 'tokenCounterFromText' and the strategy with
-- 'trimStrategyFromText'.
trimMessages :: TrimOptions -> [Message] -> Either MessageError [Message]
trimMessages options messages
  | trimStrategy options == TrimFirst
  , not (null (trimStartOn options)) =
      Left
        ( MessageError
            "start_on parameter is only valid with strategy='last'"
        )
  | trimStrategy options == TrimFirst
  , trimIncludeSystem options =
      Left
        ( MessageError
            "include_system parameter is only valid with strategy='last'"
        )
  | otherwise =
      Right
        ( case trimStrategy options of
            TrimFirst -> firstMaxTokens options messages
            TrimLast -> lastMaxTokens options messages
        )

-- | A message transformation built with 'runnableLambda'.
--
-- This is the local form of the @Runnable@ that the Python no-argument
-- utilities return. The pure utilities stay independent of the runnable layer;
-- a caller builds one of the wrappers below and runs it with
-- 'invokeMessageRunnable'.
newtype MessageRunnable input output = MessageRunnable
  { invokeMessageRunnable :: input -> Either MessageError output
  -- ^ Run the transformation on one input.
  }

-- | Build a 'MessageRunnable' from one function.
--
-- This is the local form of the runnable layer's @runnableLambda@: the wrapper
-- stores the function and 'invokeMessageRunnable' applies it.
runnableLambda :: (input -> Either MessageError output) -> MessageRunnable input output
runnableLambda = MessageRunnable

-- | The runnable form of 'filterMessages'.
--
-- The wrapper is built with 'runnableLambda' and applies 'filterMessages' to
-- the same list, so invoking it returns the pure result.
filterMessagesRunnable :: FilterOptions -> MessageRunnable [Message] [Message]
filterMessagesRunnable options =
  runnableLambda (Right . filterMessages options)

-- | The runnable form of 'mergeMessageRuns'.
--
-- The wrapper is built with 'runnableLambda' and applies 'mergeMessageRuns'
-- with the same separator, so invoking it returns the pure result.
mergeMessageRunsRunnable :: Text -> MessageRunnable [Message] [Message]
mergeMessageRunsRunnable separator =
  runnableLambda (mergeMessageRuns separator)

-- | The runnable form of 'trimMessages'.
--
-- The wrapper is built with 'runnableLambda' and applies 'trimMessages' with
-- the same options, so invoking it returns the pure result.
trimMessagesRunnable :: TrimOptions -> MessageRunnable [Message] [Message]
trimMessagesRunnable options =
  runnableLambda (trimMessages options)

-- | Count a message list with a token counter.
trimTokenCounter :: TrimOptions -> [Message] -> Int
trimTokenCounter options = countWith (trimCounter options)
  where
    countWith :: TokenCounter -> [Message] -> Int
    countWith (CounterList counter) = counter
    countWith (CounterMessage counter) = sum . map counter
    countWith CounterApproximate =
      countTokensApproximately defaultTokenCountOptions . map LikeMessage

-- | The @first@ strategy of 'trimMessages'.
--
-- Messages are kept from the front while they fit. A partial message is tried
-- when it would otherwise be the first one that does not fit, and the @endOn@
-- types then drop a trailing run that does not end on one of them.
firstMaxTokens :: TrimOptions -> [Message] -> [Message]
firstMaxTokens options messages
  | null messages = []
  | trimTokenCounter options messages <= trimMaxTokens options =
      trimAfterEndOn (trimEndOn options) messages
  | otherwise =
      let completeCount =
            maxTokenPrefix
              (trimTokenCounter options)
              (trimMaxTokens options)
              messages
          (partialMessages, count) = applyPartial options completeCount messages
       in trimAfterEndOn (trimEndOn options) (take count partialMessages)

-- | The @last@ strategy of 'trimMessages'.
--
-- The @endOn@ types drop a trailing run first, a system message at index 0 is
-- kept aside, and the remaining messages are reversed so that the @first@
-- strategy keeps the newest ones. The @startOn@ types drop the oldest messages
-- that do not end on one of them, and the system message is put back in front.
lastMaxTokens :: TrimOptions -> [Message] -> [Message]
lastMaxTokens options messages =
  case trimAfterEndOn (trimEndOn options) messages of
    [] -> []
    filtered ->
      let (systemMessage, rest) =
            case filtered of
              system@(MessageSystem _) : more
                | trimIncludeSystem options -> (Just system, more)
              _ -> (Nothing, filtered)
          reversedMessages = reverse rest
          remainingTokens =
            case systemMessage of
              Nothing -> trimMaxTokens options
              Just system ->
                max
                  0
                  ( trimMaxTokens options
                      - trimTokenCounter options [system]
                  )
          firstOptions =
            options
              { trimMaxTokens = remainingTokens
              , trimEndOn = trimStartOn options
              }
          reversedResult = firstMaxTokens firstOptions reversedMessages
       in case systemMessage of
            Nothing -> reverse reversedResult
            Just system -> system : reverse reversedResult

-- | The largest prefix of a message list whose token count fits the budget.
--
-- The search mirrors the Python binary search: a prefix that fits moves the
-- lower bound up, a prefix that does not fit moves the upper bound down.
maxTokenPrefix :: ([Message] -> Int) -> Int -> [Message] -> Int
maxTokenPrefix counter limit messages = go 0 (length messages)
  where
    go left right
      | left >= right = left
      | otherwise =
          let mid = (left + right + 1) `div` 2
           in if counter (take mid messages) <= limit
                then go mid right
                else go left (mid - 1)

-- | The largest count of text pieces whose joined content fits the budget.
--
-- This is the same binary search as 'maxTokenPrefix', over the number of pieces
-- a text splitter returned.
maxSplitPrefix :: (Int -> Bool) -> Int -> Int
maxSplitPrefix fits upper = go 0 upper
  where
    go left right
      | left >= right = left
      | otherwise =
          let mid = (left + right + 1) `div` 2
           in if fits mid then go mid right else go left (mid - 1)

-- | Drop trailing messages until the last one has one of the given types.
--
-- An empty type list means no filtering. When no message has one of the types,
-- every message is dropped.
trimAfterEndOn :: [MessageType] -> [Message] -> [Message]
trimAfterEndOn [] messages = messages
trimAfterEndOn types messages = go (reverse messages)
  where
    go [] = []
    go (message : rest)
      | any (`messageMatchesType` message) types = reverse (message : rest)
      | otherwise = go rest

-- | Try to keep a partial message when the complete messages do not fill the
-- budget.
--
-- The block-content rule is tried first, then the text-splitter rule. A
-- message that cannot be split is left out, and the returned count is the
-- number of messages the caller may take.
applyPartial :: TrimOptions -> Int -> [Message] -> ([Message], Int)
applyPartial options index messages
  | not (trimAllowPartial options) = (messages, index)
  | index >= length messages = (messages, index)
  | otherwise =
      case messageAt index messages of
        Nothing -> (messages, index)
        Just candidate ->
          case tryPartialBlocks options index messages candidate of
            Just result -> result
            Nothing ->
              case tryPartialText options index messages candidate of
                Just result -> result
                Nothing -> (messages, index)

-- | Split a block content by dropping blocks from the end.
--
-- The block list is reversed under the @last@ strategy, so dropping from its
-- end removes the earliest blocks of the original list and the kept blocks are
-- reversed back before they are stored. The first attempt removes one block
-- and the last attempt leaves one block, following the Python loop.
tryPartialBlocks ::
  TrimOptions ->
  Int ->
  [Message] ->
  Message ->
  Maybe ([Message], Int)
tryPartialBlocks options index messages candidate =
  case messageContentOf candidate of
    BlockContent blocks
      | not (null blocks) -> try blocks 1 (orient blocks)
    _ -> Nothing
  where
    orient blocks =
      case trimStrategy options of
        TrimFirst -> blocks
        TrimLast -> reverse blocks

    keep kept =
      case trimStrategy options of
        TrimFirst -> kept
        TrimLast -> reverse kept

    try blocks attempt current
      | attempt >= length blocks = Nothing
      | otherwise =
          let shrunk = dropLastBlock current
              partialMessage =
                setMessageContent (BlockContent (keep shrunk)) candidate
              prefix = take index messages
           in if trimTokenCounter options (prefix <> [partialMessage])
                <= trimMaxTokens options
                then Just (prefix <> [partialMessage], index + 1)
                else try blocks (attempt + 1) shrunk

-- | Split a text content with the configured text splitter.
--
-- The text is the content itself or the first text block of a block content.
-- The pieces are reversed under the @last@ strategy so that the kept part is
-- the end of the original text. A non-empty count of pieces becomes one partial
-- message.
tryPartialText ::
  TrimOptions ->
  Int ->
  [Message] ->
  Message ->
  Maybe ([Message], Int)
tryPartialText options index messages candidate =
  case firstTextContent (messageContentOf candidate) of
    Just text
      | not (Text.null text) ->
          let pieces =
                case trimStrategy options of
                  TrimFirst -> trimTextSplitter options text
                  TrimLast -> reverse (trimTextSplitter options text)
              baseCount = trimTokenCounter options (take index messages)
              fits count =
                baseCount
                  + trimTokenCounter options
                    [ setMessageContent
                        (TextContent (Text.concat (take count pieces)))
                        candidate
                    ]
                  <= trimMaxTokens options
              keptCount = maxSplitPrefix fits (length pieces)
           in if keptCount > 0
                then
                  let kept =
                        case trimStrategy options of
                          TrimFirst -> take keptCount pieces
                          TrimLast -> reverse (take keptCount pieces)
                      partialMessage =
                        setMessageContent
                          (TextContent (Text.concat kept))
                          candidate
                      prefix = take index messages
                   in Just (prefix <> [partialMessage], index + 1)
                else Nothing
    _ -> Nothing

-- | Read the first text of a content, as the partial text splitter does.
firstTextContent :: Content -> Maybe Text
firstTextContent (TextContent text) = Just text
firstTextContent (BlockContent blocks) =
  case [textBlockText block | TextBlock block <- blocks] of
    text : _ -> Just text
    [] -> Nothing

-- | Replace the content of a message, keeping every other field.
setMessageContent :: Content -> Message -> Message
setMessageContent content message =
  case message of
    MessageHuman message' ->
      MessageHuman message'{Human.humanMessageBase = withContent (Human.humanMessageBase message')}
    MessageSystem message' ->
      MessageSystem message'{System.systemMessageBase = withContent (System.systemMessageBase message')}
    MessageAI message' ->
      MessageAI message'{AI.aiMessageBase = withContent (AI.aiMessageBase message')}
    MessageTool message' ->
      MessageTool message'{Tool.toolMessageBase = withContent (Tool.toolMessageBase message')}
    MessageChat message' ->
      MessageChat message'{Chat.chatMessageBase = withContent (Chat.chatMessageBase message')}
    MessageFunction message' ->
      MessageFunction message'{Function.functionMessageBase = withContent (Function.functionMessageBase message')}
    MessageRemove message' -> MessageRemove message'
  where
    withContent base = base{messageContent = content}

-- | Read a message at an index, returning 'Nothing' when the index is absent.
messageAt :: Int -> [Message] -> Maybe Message
messageAt index messages =
  case drop index messages of
    message : _ -> Just message
    [] -> Nothing

-- | Drop the last element of a list, returning the empty list for the empty
-- list.
dropLastBlock :: [a] -> [a]
dropLastBlock [] = []
dropLastBlock values = take (length values - 1) values

-- | The format of a text content in the OpenAI projection.
--
-- The Python @text_format@ has two values: @string@ keeps a text and joins a
-- list of text blocks with a newline, while @block@ wraps a text in one text
-- block and keeps a list of blocks as it is.
data TextFormat
  = TextFormatString
  -- ^ Keep a text as a string and join all-text blocks with a newline.
  | TextFormatBlock
  -- ^ Wrap a text in one text block and keep a block list unchanged.
  deriving stock (Eq, Show)

-- | The options of 'convertToOpenAIMessages'.
--
-- The text format selects the content shape, the identifier flag copies the
-- message identifier when requested, and the pass-through flag mirrors the
-- Python @convert_to_openai_messages@ argument. The projection keeps the
-- content blocks as the message layer stores them, so the pass-through flag
-- does not refuse a block here.
data OpenAIOptions = OpenAIOptions
  { openAITextFormat :: !TextFormat
  -- ^ How a text or a block list is written as content.
  , openAIIncludeId :: !Bool
  -- ^ Whether to copy the message identifier when present.
  , openAIPassThroughUnknownBlocks :: !Bool
  -- ^ The Python pass-through flag, kept for argument parity.
  }
  deriving stock (Eq, Show)

-- | The Python defaults of the OpenAI conversion.
--
-- The text format is @string@, the identifier is not copied and unknown content
-- blocks pass through.
defaultOpenAIOptions :: OpenAIOptions
defaultOpenAIOptions =
  OpenAIOptions
    { openAITextFormat = TextFormatString
    , openAIIncludeId = False
    , openAIPassThroughUnknownBlocks = True
    }

-- | Read a text format from its Python text.
--
-- The two supported names are @string@ and @block@; any other name is a
-- 'MessageError' naming both, following the Python @ValueError@.
textFormatFromText :: Text -> Either MessageError TextFormat
textFormatFromText "string" = Right TextFormatString
textFormatFromText "block" = Right TextFormatBlock
textFormatFromText other =
  Left
    ( MessageError
        ( "Unrecognized text_format="
            <> bufferPythonRepr (String other)
            <> ", expected one of 'string' or 'block'."
        )
    )

-- | Convert one message-like input to an OpenAI message object.
--
-- The input is first converted with 'convertToMessage' and then projected with
-- the role table, the optional name, the AI tool calls, the tool call
-- identifier, the refusal, the identifier flag and the selected text format.
convertToOpenAIMessages ::
  OpenAIOptions ->
  MessageLike ->
  Either MessageError Value
convertToOpenAIMessages options messageLike = do
  message <- convertToMessage messageLike
  openAIMessageValue options message

-- | Convert a sequence of message-like inputs to OpenAI message objects.
--
-- Every input is converted with 'convertToOpenAIMessages'; the first failure
-- aborts the conversion.
convertToOpenAIMessagesList ::
  OpenAIOptions ->
  [MessageLike] ->
  Either MessageError [Value]
convertToOpenAIMessagesList options =
  traverse (convertToOpenAIMessages options)

-- | Project one message onto the OpenAI message object.
openAIMessageValue :: OpenAIOptions -> Message -> Either MessageError Value
openAIMessageValue options message = do
  role <- openAIRole message
  content <- openAIContentValue (openAITextFormat options) (messageContentOf message)
  pure
    ( object
        ( [ "role" .= role
          , "content" .= content
          ]
            <> openAINameField message
            <> openAIToolCallsField message
            <> openAIRefusalField message
            <> openAIToolCallIdField message
            <> openAIIdField options message
        )
    )

-- | Read the OpenAI role of a message.
--
-- An AI message is @assistant@, a human one @user@, a tool one @tool@, a
-- function one @function@ and a chat one its own role. A system message is its
-- @__openai_role__@ when that additional data holds a string, and @system@
-- otherwise. A remove message has no OpenAI role and is refused.
openAIRole :: Message -> Either MessageError Text
openAIRole message =
  case message of
    MessageAI _ -> Right "assistant"
    MessageHuman _ -> Right "user"
    MessageTool _ -> Right "tool"
    MessageFunction _ -> Right "function"
    MessageChat chat -> Right (Chat.chatMessageRole chat)
    MessageSystem system ->
      case
          Map.lookup
            "__openai_role__"
            (messageAdditionalKwargs (System.systemMessageBase system))
        of
          Nothing -> Right "system"
          Just (String role) -> Right role
          Just _ ->
            Left
              ( MessageError
                  "Expected '__openai_role__' to be a str, got a non-string value"
              )
    MessageRemove _ ->
      Left (MessageError "Unknown BaseMessage type RemoveMessage.")

-- | Write the optional name of a message.
openAINameField :: Message -> [Pair]
openAINameField message =
  case Types.messageName message of
    Nothing -> []
    Just name -> ["name" .= name]

-- | Write the OpenAI @tool_calls@ array of an AI message.
--
-- Every tool call becomes a @function@ object whose @arguments@ are the JSON
-- text of the call arguments.
openAIToolCallsField :: Message -> [Pair]
openAIToolCallsField (MessageAI message)
  | not (null calls) = ["tool_calls" .= map openAIToolCall calls]
  where
    calls = AI.aiToolCalls message
openAIToolCallsField _ = []

-- | Write one tool call as an OpenAI @function@ object.
openAIToolCall :: Tool.ToolCall -> Value
openAIToolCall call =
  object
    [ "type" .= ("function" :: Text)
    , "id" .= Tool.toolCallId call
    , "function"
        .= object
          [ "name" .= Tool.toolCallName call
          , "arguments" .= pythonJson (Tool.toolCallArgs call)
          ]
    ]

-- | Write the refusal held in the additional data of a message.
--
-- The Python conversion copies a truthy @refusal@ and ignores an absent or
-- falsy one.
openAIRefusalField :: Message -> [Pair]
openAIRefusalField message =
  case Map.lookup "refusal" (Types.messageAdditionalKwargs message) of
    Just refusal
      | isTruthy refusal -> ["refusal" .= refusal]
    _ -> []

-- | Write the call identifier of a tool message.
openAIToolCallIdField :: Message -> [Pair]
openAIToolCallIdField (MessageTool message) =
  ["tool_call_id" .= Tool.toolMessageCallId message]
openAIToolCallIdField _ = []

-- | Write the identifier of a message when the option requests it.
openAIIdField :: OpenAIOptions -> Message -> [Pair]
openAIIdField options message
  | openAIIncludeId options =
      case Types.messageId message of
        Nothing -> []
        Just identifier -> ["id" .= identifier]
  | otherwise = []

-- | Write a content in the selected OpenAI format.
--
-- A text is kept as a string under @string@ and wrapped in one text block under
-- @block@. A block list is joined with a newline under @string@ when every
-- block is a text block, and kept as a block array otherwise. An empty content
-- is an empty text under @string@ and an empty array under @block@.
openAIContentValue :: TextFormat -> Content -> Either MessageError Value
openAIContentValue format content =
  case content of
    TextContent text ->
      case format of
        TextFormatString -> Right (String text)
        TextFormatBlock
          | Text.null text -> Right (Array mempty)
          | otherwise ->
              Right
                ( toJSON
                    [ object
                        [ "type" .= ("text" :: Text)
                        , "text" .= text
                        ]
                    ]
                )
    BlockContent blocks
      | null blocks -> openAIContentValue format (TextContent "")
      | otherwise ->
          case format of
            TextFormatBlock -> Right (blocksToValue blocks)
            TextFormatString
              | all isTextBlock blocks ->
                  Right (String (Text.intercalate "\n" (map textBlockContent blocks)))
              | otherwise -> Right (blocksToValue blocks)

-- | Whether a content block is a text block.
isTextBlock :: ContentBlock -> Bool
isTextBlock (TextBlock _) = True
isTextBlock _ = False

-- | Read the text of a text block.
textBlockContent :: ContentBlock -> Text
textBlockContent (TextBlock block) = textBlockText block
textBlockContent _ = ""

-- | The options of 'countTokensApproximately'.
--
-- The defaults follow the Python @count_tokens_approximately@: four characters
-- per token, three extra tokens per message, names counted, 85 tokens per
-- image, no usage scaling and no tools.
data TokenCountOptions = TokenCountOptions
  { tokenCharsPerToken :: !Double
  -- ^ The number of characters one token approximates.
  , tokenExtraPerMessage :: !Double
  -- ^ The number of extra tokens added for every message.
  , tokenCountName :: !Bool
  -- ^ Whether a message name is counted.
  , tokenTokensPerImage :: !Int
  -- ^ The fixed token cost of an image block.
  , tokenUseUsageScaling :: !Bool
  -- ^ Whether to scale by the most recent provider total token count.
  , tokenTools :: ![Value]
  -- ^ The tool schemas whose JSON encoding is counted.
  }
  deriving stock (Eq, Show)

-- | The Python defaults of the approximate token counter.
defaultTokenCountOptions :: TokenCountOptions
defaultTokenCountOptions =
  TokenCountOptions
    { tokenCharsPerToken = 4.0
    , tokenExtraPerMessage = 3.0
    , tokenCountName = True
    , tokenTokensPerImage = 85
    , tokenUseUsageScaling = False
    , tokenTools = []
    }

-- | Approximate the token count of a conversation.
--
-- Every message contributes the characters of its content, its OpenAI role and
-- optionally its name. An AI message with a text content also contributes the
-- repr of its tool calls, and a tool message contributes its call identifier.
-- In a block content an image block costs 'tokenTokensPerImage' instead of its
-- characters, a text block counts its text, and any other block counts its
-- value. The character total is divided by 'tokenCharsPerToken' and rounded up
-- per message, then 'tokenExtraPerMessage' is added. The JSON encoding of every
-- tool schema is counted once. When 'tokenUseUsageScaling' is set, there is
-- more than one message and every AI message names the same model provider,
-- the count up to the most recent AI message with usage metadata is scaled by
-- its total over the approximate count, clamped to @[1.0, 1.25]@, following the
-- Python @count_tokens_approximately@. The result is a whole number.
countTokensApproximately :: TokenCountOptions -> [MessageLike] -> Int
countTokensApproximately options messages =
  ceiling (scale finalState)
  where
    converted = either (const []) id (toMessages messages)
    charsPerToken = tokenCharsPerToken options
    extras = tokenExtraPerMessage options
    perImage = tokenTokensPerImage options
    toolsTokens = countToolsTokens options charsPerToken

    finalState =
      foldl
        (countMessages options charsPerToken extras perImage)
        (toolsTokens, Nothing, False, Nothing, Nothing)
        converted

    scale (count, provider, invalid, lastTotal, approxAtLast)
      | tokenUseUsageScaling options
      , length converted > 1
      , not invalid
      , Just (Just _) <- provider
      , Just total <- lastTotal
      , Just approx <- approxAtLast
      , approx > 0 =
          approx
            * min 1.25 (max 1.0 (fromIntegral total / approx))
            + (count - approx)
      | otherwise = count

-- | The token count contributed by the tool schemas.
--
-- The Python function counts the JSON encoding of every tool and divides the
-- total by the characters per token, rounding up once.
countToolsTokens :: TokenCountOptions -> Double -> Double
countToolsTokens options charsPerToken =
  case tokenTools options of
    [] -> 0
    tools ->
      fromIntegral
        ( ceiling
            ( fromIntegral (sum (map (Text.length . pythonJson) tools))
                / charsPerToken
            )
            :: Int
        )

-- | Fold one message into the approximate token counter state.
--
-- The state carries the running count, the model provider of the first AI
-- message, whether a later AI message disagreed with it, the total token count
-- of the most recent AI message with usage metadata, and the approximate count
-- at that message.
countMessages ::
  TokenCountOptions ->
  Double ->
  Double ->
  Int ->
  (Double, Maybe (Maybe Value), Bool, Maybe Int, Maybe Double) ->
  Message ->
  (Double, Maybe (Maybe Value), Bool, Maybe Int, Maybe Double)
countMessages options charsPerToken extras perImage
  (count, provider, invalid, lastTotal, approxAtLast) message =
    (countAfterMessage, providerAfter, invalidAfter, lastTotalAfter, approxAfter)
  where
    (contentChars, imageTokens) =
      contentCharacterCount perImage (messageContentOf message)

    toolCallChars =
      case (message, messageContentOf message) of
        (MessageAI ai, TextContent _) ->
          Text.length (toolCallsPythonRepr (AI.aiToolCalls ai))
        _ -> 0

    callIdChars =
      maybe 0 Text.length (Types.messageToolCallId message)

    roleChars =
      either (const 0) Text.length (openAIRole message)

    nameChars
      | tokenCountName options = maybe 0 Text.length (Types.messageName message)
      | otherwise = 0

    messageChars =
      contentChars + toolCallChars + callIdChars + roleChars + nameChars

    countAfterMessage =
      count
        + fromIntegral imageTokens
        + fromIntegral
          (ceiling (fromIntegral messageChars / charsPerToken) :: Int)
        + extras

    (providerAfter, invalidAfter) =
      case message of
        MessageAI _ ->
          let thisProvider =
                Map.lookup
                  "model_provider"
                  (Types.messageResponseMetadata message)
           in case provider of
                Nothing -> (Just thisProvider, invalid)
                Just existing ->
                  (Just existing, invalid || thisProvider /= existing)
        _ -> (provider, invalid)

    (lastTotalAfter, approxAfter) =
      case message of
        MessageAI ai ->
          case AI.aiUsageMetadata ai of
            Just usage ->
              (Just (AI.usageTotalTokens usage), Just countAfterMessage)
            Nothing -> (lastTotal, approxAtLast)
        _ -> (lastTotal, approxAtLast)

-- | Render tool calls as Python's @repr@ does.
--
-- The keys are written in the order of the Python @tool_call@ factory, which
-- keeps the character count of @repr(message.tool_calls)@ stable.
toolCallsPythonRepr :: [Tool.ToolCall] -> Text
toolCallsPythonRepr calls =
  "[" <> Text.intercalate ", " (map toolCallPythonRepr calls) <> "]"

-- | Render one tool call as Python's @repr@ does.
toolCallPythonRepr :: Tool.ToolCall -> Text
toolCallPythonRepr call =
  "{'name': "
    <> bufferPythonRepr (String (Tool.toolCallName call))
    <> ", 'args': "
    <> bufferPythonRepr (Tool.toolCallArgs call)
    <> ", 'id': "
    <> maybe "None" (bufferPythonRepr . String) (Tool.toolCallId call)
    <> ( case Tool.toolCallType call of
           Nothing -> ""
           Just marker -> ", 'type': " <> bufferPythonRepr (String marker)
       )
    <> "}"

-- | Count the characters and image penalties of a content.
--
-- A text content contributes its characters. In a block content a text block
-- contributes its text, an image or image URL block contributes one image
-- penalty, and any other block contributes the length of its JSON encoding.
contentCharacterCount :: Int -> Content -> (Int, Int)
contentCharacterCount _perImage (TextContent text) = (Text.length text, 0)
contentCharacterCount perImage (BlockContent blocks) =
  foldl step (0, 0) blocks
  where
    step (chars, images) (TextBlock block) =
      (chars + Text.length (textBlockText block), images)
    step (chars, images) (ImageBlock _) =
      (chars, images + perImage)
    step (chars, images) (NonStandardBlock block) =
      case nonStandardBlockValue block of
        Object fields ->
          case blockType fields of
            "image" -> (chars, images + perImage)
            "image_url" -> (chars, images + perImage)
            "text" -> (chars + textFieldLength fields, images)
            _ -> (chars + blockValueLength block, images)
        _ -> (chars + blockValueLength block, images)
    step (chars, images) block =
      (chars + Text.length (pythonJson (contentBlockToValue block)), images)

    textFieldLength fields =
      case KeyMap.lookup "text" fields of
        Just (String text) -> Text.length text
        _ -> 0

    blockValueLength block =
      Text.length (pythonJson (nonStandardBlockValue block))
