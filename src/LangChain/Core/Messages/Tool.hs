-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The tool call, tool-call chunk, invalid tool call and tool message records.
--
-- An AI message asks a model to call a tool with a 'ToolCall', a streaming
-- model yields fragments of one with a 'ToolCallChunk', and a call whose raw
-- arguments could not be read as an object becomes an 'InvalidToolCall'. A
-- 'ToolMessage' answers a call with its result. The factories set the Python
-- @type@ marker and the writers emit the JSON keys of @messages/tool.py@ and
-- @messages/content.py@.
module LangChain.Core.Messages.Tool
  ( ToolCall (..)
  , ToolCallChunk (..)
  , InvalidToolCall (..)
  , ToolMessage (..)
  , ToolMessageChunk (..)
  , MessageStatus (..)
  , toolCallTypeName
  , toolCallChunkTypeName
  , invalidToolCallTypeName
  , toolMessageType
  , toolMessageChunkType
  , toolCall
  , toolCallChunk
  , invalidToolCall
  , defaultToolParser
  , defaultToolChunkParser
  , messageStatusText
  , messageStatusFromText
  , coerceToolMessageContent
  , coerceToolMessageCallId
  , toolCallToJson
  , toolCallFromJson
  , toolCallChunkToJson
  , toolCallChunkFromJson
  , invalidToolCallToJson
  , invalidToolCallFromJson
  , toolMessageToJson
  , toolMessageFromJson
  , toolMessageChunkToJson
  , toolMessageChunkFromJson
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict', fromJSON, object, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Pair, Result (..))
import Data.Foldable (toList)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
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
  , MessageError (messageErrorText)
  , messageFromJson
  , messageToObject
  )
import qualified LangChain.Core.Messages.Base as Base
import LangChain.Core.Messages.Content (contentBlockFromValue)

-- | The Python type marker of a tool call.
toolCallTypeName :: Text
toolCallTypeName = "tool_call"

-- | The Python type marker of a tool-call chunk.
toolCallChunkTypeName :: Text
toolCallChunkTypeName = "tool_call_chunk"

-- | The Python type marker of an invalid tool call.
invalidToolCallTypeName :: Text
invalidToolCallTypeName = "invalid_tool_call"

-- | The Python type name of a tool message.
toolMessageType :: Text
toolMessageType = "tool"

-- | The Python type name of a tool message chunk.
toolMessageChunkType :: Text
toolMessageChunkType = "ToolMessageChunk"

-- | The status of a tool invocation.
--
-- A tool message reports either a successful result or an error; the status
-- defaults to 'MessageSuccess' and an error wins when two chunks merge.
data MessageStatus
  = MessageSuccess
  -- ^ The tool invocation succeeded.
  | MessageStatusError
  -- ^ The tool invocation failed.
  deriving stock (Eq, Ord, Show)

-- | Write a message status as the Python string.
messageStatusText :: MessageStatus -> Text
messageStatusText MessageSuccess = "success"
messageStatusText MessageStatusError = "error"

-- | Read a message status from its Python string.
messageStatusFromText :: Text -> Maybe MessageStatus
messageStatusFromText "success" = Just MessageSuccess
messageStatusFromText "error" = Just MessageStatusError
messageStatusFromText _ = Nothing

-- | A message that answers a tool call.
--
-- The call identifier associates the answer with the call it answers, the
-- content is the result the model receives, the artifact is data kept beside
-- the result and not sent to the model, and the status reports whether the
-- invocation succeeded.
data ToolMessage = ToolMessage
  { toolMessageBase :: !BaseMessage
  -- ^ The common fields of the message.
  , toolMessageCallId :: !Text
  -- ^ The identifier of the call this message answers.
  , toolMessageArtifact :: !(Maybe Value)
  -- ^ The optional artifact that is not sent to the model.
  , toolMessageStatus :: !MessageStatus
  -- ^ Whether the tool invocation succeeded or failed.
  }
  deriving stock (Eq, Show)

-- | A streamed fragment of a tool message.
newtype ToolMessageChunk = ToolMessageChunk
  { toolChunkMessage :: ToolMessage
  -- ^ The tool message the chunk continues.
  }
  deriving stock (Eq, Show)

-- | The content normalisation view of the tool message.
instance ContentNormalizable ToolMessage where
  normalizableContent = normalizableContent . toolMessageBase
  withNormalizableContent value message =
    message {toolMessageBase = withNormalizableContent value (toolMessageBase message)}
  normalizableResponseMetadata = normalizableResponseMetadata . toolMessageBase
  withNormalizableResponseMetadata metadata message =
    message {toolMessageBase = withNormalizableResponseMetadata metadata (toolMessageBase message)}

-- | The content normalisation view of the tool message chunk.
instance ContentNormalizable ToolMessageChunk where
  normalizableContent = normalizableContent . toolChunkMessage
  withNormalizableContent value (ToolMessageChunk message) =
    ToolMessageChunk (withNormalizableContent value message)
  normalizableResponseMetadata = normalizableResponseMetadata . toolChunkMessage
  withNormalizableResponseMetadata metadata (ToolMessageChunk message) =
    ToolMessageChunk (withNormalizableResponseMetadata metadata message)

-- | The serializable declaration of the tool message.
instance LCSerializable ToolMessage where
  lcId _ = ["langchain_core", "messages", "tool", "ToolMessage"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (toolMessageToJson message)
  lcFromKwargs kwargs =
    case toolMessageFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | The serializable declaration of the tool message chunk.
instance LCSerializable ToolMessageChunk where
  lcId _ = ["langchain_core", "messages", "tool", "ToolMessageChunk"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (toolMessageChunkToJson message)
  lcFromKwargs kwargs =
    case toolMessageChunkFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | A request from an AI message to call a tool.
--
-- The name is the tool to call, the arguments are the JSON object the tool
-- receives and the identifier associates the request with its answer. The type
-- field holds the @tool_call@ marker the factory sets; a call read from a plain
-- provider object may leave it absent until the message completes it.
data ToolCall = ToolCall
  { toolCallId :: !(Maybe Text)
  -- ^ The optional identifier of the call.
  , toolCallName :: !Text
  -- ^ The name of the tool to call.
  , toolCallArgs :: !Value
  -- ^ The arguments of the call as a JSON object.
  , toolCallType :: !(Maybe Text)
  -- ^ The optional @tool_call@ type marker.
  }
  deriving stock (Eq, Show)

-- | A fragment of a tool call, as a streaming model yields it.
--
-- Every field is optional because a provider may send the name in one chunk,
-- the arguments in the next and only the index in both. The index joins the
-- fragments that belong to the same call.
data ToolCallChunk = ToolCallChunk
  { toolCallChunkId :: !(Maybe Text)
  -- ^ The optional identifier of the call.
  , toolCallChunkName :: !(Maybe Text)
  -- ^ The optional name of the tool to call.
  , toolCallChunkArgs :: !(Maybe Text)
  -- ^ The optional raw argument text of the call.
  , toolCallChunkIndex :: !(Maybe Int)
  -- ^ The optional position of the call in the stream.
  }
  deriving stock (Eq, Show)

-- | A tool call whose arguments could not be read.
--
-- The record keeps the raw argument text and the error a provider or parser
-- reported, so a caller can show or retry the call instead of losing it.
data InvalidToolCall = InvalidToolCall
  { invalidToolCallId :: !(Maybe Text)
  -- ^ The optional identifier of the call.
  , invalidToolCallName :: !(Maybe Text)
  -- ^ The optional name of the tool to call.
  , invalidToolCallArgs :: !(Maybe Text)
  -- ^ The raw argument text of the call.
  , invalidToolCallError :: !(Maybe Text)
  -- ^ The optional error text reported for the call.
  }
  deriving stock (Eq, Show)

-- | Create a tool call and set its @tool_call@ type marker.
toolCall :: Maybe Text -> Text -> Value -> ToolCall
toolCall identifier name args =
  ToolCall
    { toolCallId = identifier
    , toolCallName = name
    , toolCallArgs = args
    , toolCallType = Just toolCallTypeName
    }

-- | Create a tool-call chunk.
--
-- The @tool_call_chunk@ marker is written by 'toolCallChunkToJson'; the record
-- itself has no type field because a chunk only gathers the optional pieces of
-- a call.
toolCallChunk :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Int -> ToolCallChunk
toolCallChunk = ToolCallChunk

-- | Create an invalid tool call.
--
-- The @invalid_tool_call@ marker is written by 'invalidToolCallToJson'; the
-- record keeps the raw arguments and the optional error.
invalidToolCall :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> InvalidToolCall
invalidToolCall = InvalidToolCall

-- | Parse raw provider tool calls in the OpenAI @function@ shape.
--
-- A raw call that carries a @function@ object is read: the tool name, the raw
-- @arguments@ text and the top-level identifier. When the argument text reads
-- as JSON it becomes a 'ToolCall' whose arguments are the parsed value (an
-- absent or empty value becomes an empty object); when it does not read, the
-- call becomes an 'InvalidToolCall' that keeps the raw text and no error. A raw
-- call without a @function@ object is skipped, matching the Python parser.
defaultToolParser :: [Value] -> ([ToolCall], [InvalidToolCall])
defaultToolParser rawCalls = (toolCalls, invalidCalls)
  where
    parsed = mapMaybe parseRawToolCall rawCalls
    toolCalls = [call | Left call <- parsed]
    invalidCalls = [call | Right call <- parsed]

-- | Parse one raw provider call in the OpenAI @function@ shape.
--
-- The result is a 'Left' for a valid call and a 'Right' for an invalid one, so
-- the caller can gather both lists in one pass. A raw value that is not an
-- object, or that has no @function@ object, is skipped.
parseRawToolCall :: Value -> Maybe (Either ToolCall InvalidToolCall)
parseRawToolCall (Object rawCall) =
  case KeyMap.lookup "function" rawCall of
    Just (Object functionObject) ->
      Just $ case parseToolArguments (KeyMap.lookup "arguments" functionObject) of
        Right args ->
          Left
            ToolCall
              { toolCallId = optionalText "id" rawCall
              , toolCallName = maybe "" id (optionalText "name" functionObject)
              , toolCallArgs = args
              , toolCallType = Just toolCallTypeName
              }
        Left rawArguments ->
          Right
            InvalidToolCall
              { invalidToolCallId = optionalText "id" rawCall
              , invalidToolCallName = optionalText "name" functionObject
              , invalidToolCallArgs = rawArguments
              , invalidToolCallError = Nothing
              }
    _ -> Nothing
parseRawToolCall _ = Nothing

-- | Parse the raw @arguments@ text of a tool call as JSON.
--
-- Text that reads as JSON is returned as the parsed value with the Python
-- @or {}@ default applied. Text that does not read, and any absent or non-text
-- argument, is a 'Left' carrying the raw text when there is one.
parseToolArguments :: Maybe Value -> Either (Maybe Text) Value
parseToolArguments (Just (String rawArguments)) =
  case eitherDecodeStrict' (encodeUtf8 rawArguments) :: Either String Value of
    Right value -> Right (argumentsOrDefault value)
    Left _ -> Left (Just rawArguments)
parseToolArguments _ = Left Nothing

-- | Replace a falsy parsed argument value with an empty object.
--
-- The Python parser writes @args=function_args or {}@, so a JSON @null@, an
-- empty string, an empty list or another falsy value becomes @{}@.
argumentsOrDefault :: Value -> Value
argumentsOrDefault value
  | isFalsy value = Object mempty
  | otherwise = value

-- | Test whether a JSON value is falsy in the Python sense.
isFalsy :: Value -> Bool
isFalsy Null = True
isFalsy (Bool False) = True
isFalsy (Bool True) = False
isFalsy (Number number) = number == 0
isFalsy (String text) = Text.null text
isFalsy (Array values) = null values
isFalsy (Object values) = KeyMap.null values

-- | Parse raw provider tool calls in the OpenAI @function@ shape into chunks.
--
-- Every raw call that is an object becomes a 'ToolCallChunk'. A call that
-- carries a @function@ object takes that object's name and raw argument text;
-- a call without one leaves both absent. The top-level identifier and index are
-- read when present, matching the Python chunk parser.
defaultToolChunkParser :: [Value] -> [ToolCallChunk]
defaultToolChunkParser = mapMaybe parseRawToolCallChunk

-- | Parse one raw provider call in the OpenAI @function@ shape into a chunk.
--
-- A raw value that is not an object is skipped. The @function@ object is
-- optional: when it is absent the name and the arguments are absent too.
parseRawToolCallChunk :: Value -> Maybe ToolCallChunk
parseRawToolCallChunk (Object rawCall) =
  Just
    ToolCallChunk
      { toolCallChunkId = optionalText "id" rawCall
      , toolCallChunkName = functionField "name"
      , toolCallChunkArgs = functionField "arguments"
      , toolCallChunkIndex = optionalInt "index" rawCall
      }
  where
    functionField :: Key -> Maybe Text
    functionField key =
      case KeyMap.lookup "function" rawCall of
        Just (Object functionObject) -> optionalText key functionObject
        _ -> Nothing
parseRawToolCallChunk _ = Nothing

-- | Write a tool call in the Python JSON form.
--
-- The writer emits the @name@, @args@ and @id@ keys and the @type@ key when
-- the call carries its marker, matching the dictionary @tool_call@ returns.
toolCallToJson :: ToolCall -> Value
toolCallToJson call =
  object
    ( [ "name" .= toolCallName call
      , "args" .= toolCallArgs call
      , "id" .= toolCallId call
      ]
        <> optionalType (toolCallType call)
    )

-- | Read a tool call from the Python JSON form.
--
-- The name is required. The arguments default to an empty object when absent,
-- and the identifier accepts a number as text.
toolCallFromJson :: Value -> Either MessageError ToolCall
toolCallFromJson (Object objectValue) = do
  name <- requiredText "toolCallFromJson" "name" objectValue
  pure
    ToolCall
      { toolCallId = optionalText "id" objectValue
      , toolCallName = name
      , toolCallArgs =
          maybe (Object mempty) id (KeyMap.lookup "args" objectValue)
      , toolCallType = optionalText "type" objectValue
      }
toolCallFromJson _ =
  Left (Base.MessageError "toolCallFromJson: expected a JSON object")

-- | Write a tool-call chunk in the Python JSON form.
--
-- The writer emits every key of the Python @tool_call_chunk@ dictionary,
-- including the @tool_call_chunk@ type marker and the absent fields as null.
toolCallChunkToJson :: ToolCallChunk -> Value
toolCallChunkToJson chunk =
  object
    [ "name" .= toolCallChunkName chunk
    , "args" .= toolCallChunkArgs chunk
    , "id" .= toolCallChunkId chunk
    , "index" .= toolCallChunkIndex chunk
    , "type" .= toolCallChunkTypeName
    ]

-- | Read a tool-call chunk from the Python JSON form.
--
-- The type marker is accepted and not stored. Every other field is optional,
-- and the identifier accepts a number as text.
toolCallChunkFromJson :: Value -> Either MessageError ToolCallChunk
toolCallChunkFromJson (Object objectValue) =
  Right
    ToolCallChunk
      { toolCallChunkId = optionalText "id" objectValue
      , toolCallChunkName = optionalText "name" objectValue
      , toolCallChunkArgs = optionalText "args" objectValue
      , toolCallChunkIndex = optionalInt "index" objectValue
      }
toolCallChunkFromJson _ =
  Left (Base.MessageError "toolCallChunkFromJson: expected a JSON object")

-- | Write an invalid tool call in the Python JSON form.
--
-- The writer emits every key of the Python @invalid_tool_call@ dictionary,
-- including the @invalid_tool_call@ type marker and the absent fields as null.
invalidToolCallToJson :: InvalidToolCall -> Value
invalidToolCallToJson call =
  object
    [ "name" .= invalidToolCallName call
    , "args" .= invalidToolCallArgs call
    , "id" .= invalidToolCallId call
    , "error" .= invalidToolCallError call
    , "type" .= invalidToolCallTypeName
    ]

-- | Read an invalid tool call from the Python JSON form.
--
-- The type marker is accepted and not stored. Every other field is optional,
-- and the identifier accepts a number as text.
invalidToolCallFromJson :: Value -> Either MessageError InvalidToolCall
invalidToolCallFromJson (Object objectValue) =
  Right
    InvalidToolCall
      { invalidToolCallId = optionalText "id" objectValue
      , invalidToolCallName = optionalText "name" objectValue
      , invalidToolCallArgs = optionalText "args" objectValue
      , invalidToolCallError = optionalText "error" objectValue
      }
invalidToolCallFromJson _ =
  Left (Base.MessageError "invalidToolCallFromJson: expected a JSON object")

-- | Coerce a Python content value into a 'Content'.
--
-- A text is kept as a text. A tuple or list becomes a block list: a string or
-- object element is kept as a block and every other element is converted to
-- text. A content that is neither text nor a list is converted to text.
coerceToolMessageContent :: Value -> Content
coerceToolMessageContent (Array values) =
  BlockContent (map coerceElement (toList values))
  where
    coerceElement value@(String _) = contentBlockFromValue value
    coerceElement value@(Object _) = contentBlockFromValue value
    coerceElement value = contentBlockFromValue (String (valueText value))
coerceToolMessageContent (String text) = TextContent text
coerceToolMessageContent value = TextContent (valueText value)

-- | Coerce a call identifier to text.
--
-- A number or a UUID is stored as its text; a UUID arrives as a JSON string.
coerceToolMessageCallId :: Value -> Text
coerceToolMessageCallId = valueText

-- | Render a JSON value as the text Python's @str@ gives for it.
valueText :: Value -> Text
valueText (String text) = text
valueText value = pythonRepr value

-- | Render a JSON value as Python's @repr@ would.
pythonRepr :: Value -> Text
pythonRepr (String text) =
  "'" <> Text.replace "'" "\\'" (Text.replace "\\" "\\\\" text) <> "'"
pythonRepr Null = "None"
pythonRepr (Bool True) = "True"
pythonRepr (Bool False) = "False"
pythonRepr value@(Number _) =
  maybe (Text.pack (show value)) id (numberText value)
pythonRepr (Array values) =
  "[" <> Text.intercalate ", " (map pythonRepr (toList values)) <> "]"
pythonRepr (Object values) =
  "{"
    <> Text.intercalate
      ", "
      [ pythonRepr (String (Key.toText key)) <> ": " <> pythonRepr value
      | (key, value) <- KeyMap.toList values
      ]
    <> "}"

-- | Write a tool message as the Python @{type, data}@ envelope.
toolMessageToJson :: ToolMessage -> Value
toolMessageToJson = toolMessageEnvelope toolMessageType

-- | Read a tool message from its Python @{type, data}@ envelope.
--
-- The content and the call identifier are coerced with
-- 'coerceToolMessageContent' and 'coerceToolMessageCallId', the artifact is
-- absent when the field is absent or null, and the status defaults to
-- 'MessageSuccess'.
toolMessageFromJson :: Value -> Either MessageError ToolMessage
toolMessageFromJson value = do
  base <- messageFromJson value
  callId <- toolCallIdField value
  status <- toolStatusField value
  let content =
        maybe
          (messageContent base)
          coerceToolMessageContent
          (dataField "content" value)
  pure
    ToolMessage
      { toolMessageBase = base {messageContent = content}
      , toolMessageCallId = callId
      , toolMessageArtifact = toolArtifactField value
      , toolMessageStatus = status
      }

-- | Write a tool message chunk as the Python @{type, data}@ envelope.
toolMessageChunkToJson :: ToolMessageChunk -> Value
toolMessageChunkToJson (ToolMessageChunk message) =
  toolMessageEnvelope toolMessageChunkType message

-- | Read a tool message chunk from its Python @{type, data}@ envelope.
toolMessageChunkFromJson :: Value -> Either MessageError ToolMessageChunk
toolMessageChunkFromJson =
  fmap ToolMessageChunk . toolMessageFromJson

-- | Write a tool message under the given type name as its Python envelope.
toolMessageEnvelope :: Text -> ToolMessage -> Value
toolMessageEnvelope messageType message =
  object
    [ "type" .= messageType
    , "data" .= toolMessageDataObject messageType message
    ]

-- | Write the data object of a tool message.
toolMessageDataObject :: Text -> ToolMessage -> Value
toolMessageDataObject messageType message =
  insertFields
    [ ("tool_call_id", String (toolMessageCallId message))
    , ("artifact", maybe Null id (toolMessageArtifact message))
    , ("status", String (messageStatusText (toolMessageStatus message)))
    ]
    (messageToObject (toolMessageBase message) messageType)

-- | Insert fields into the data object of an envelope.
insertFields :: [(Key, Value)] -> Value -> Value
insertFields fields (Object objectValue) =
  Object
    ( foldr
        (\(key, fieldValue) accumulated -> KeyMap.insert key fieldValue accumulated)
        objectValue
        fields
    )
insertFields _ value = value

-- | Read a field from the data object of an envelope or from a bare data object.
dataField :: Key -> Value -> Maybe Value
dataField key (Object envelope) =
  case KeyMap.lookup "data" envelope of
    Just (Object dataObject) -> KeyMap.lookup key dataObject
    _ -> KeyMap.lookup key envelope
dataField _ _ = Nothing

-- | Read the required call identifier of a tool message.
toolCallIdField :: Value -> Either MessageError Text
toolCallIdField value =
  case dataField "tool_call_id" value of
    Just fieldValue@(String _) -> Right (coerceToolMessageCallId fieldValue)
    Just fieldValue@(Number _) -> Right (coerceToolMessageCallId fieldValue)
    _ ->
      Left
        ( Base.MessageError
            "toolMessageFromJson: the tool_call_id field is missing or not text"
        )

-- | Read the status of a tool message, defaulting to success.
toolStatusField :: Value -> Either MessageError MessageStatus
toolStatusField value =
  case dataField "status" value of
    Nothing -> Right MessageSuccess
    Just (String text) ->
      case messageStatusFromText text of
        Just status -> Right status
        Nothing ->
          Left
            ( Base.MessageError
                "toolMessageFromJson: the status field is not success or error"
            )
    Just _ ->
      Left
        ( Base.MessageError
            "toolMessageFromJson: the status field is not success or error"
        )

-- | Read the optional artifact of a tool message.
toolArtifactField :: Value -> Maybe Value
toolArtifactField value =
  case dataField "artifact" value of
    Nothing -> Nothing
    Just Null -> Nothing
    Just artifact -> Just artifact

-- | Write the optional type marker of a tool call.
optionalType :: Maybe Text -> [Pair]
optionalType Nothing = []
optionalType (Just marker) = ["type" .= marker]

-- | Read a required text field of a JSON object.
requiredText :: Text -> Key -> KeyMap.KeyMap Value -> Either MessageError Text
requiredText context key objectValue =
  case KeyMap.lookup key objectValue of
    Just (String text) -> Right text
    _ ->
      Left
        ( Base.MessageError
            ( context
                <> ": the "
                <> Key.toText key
                <> " field is missing or not text"
            )
        )

-- | Read an optional text field, accepting a number as its text.
optionalText :: Key -> KeyMap.KeyMap Value -> Maybe Text
optionalText key objectValue =
  case KeyMap.lookup key objectValue of
    Just (String text) -> Just text
    Just value@(Number _) -> numberText value
    _ -> Nothing

-- | Read an optional integer field.
optionalInt :: Key -> KeyMap.KeyMap Value -> Maybe Int
optionalInt key objectValue =
  case KeyMap.lookup key objectValue of
    Just value ->
      case fromJSON value of
        Success intValue -> Just intValue
        Error _ -> Nothing
    Nothing -> Nothing

-- | Render a JSON number as text, following the identifier coercion.
numberText :: Value -> Maybe Text
numberText value =
  case (fromJSON value :: Result Int) of
    Success intValue -> Just (Text.pack (show intValue))
    Error _ ->
      case (fromJSON value :: Result Double) of
        Success doubleValue -> Just (Text.pack (show doubleValue))
        Error _ -> Nothing
