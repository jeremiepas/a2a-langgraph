-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The conversation utilities: conversion, filtering, merging, trimming, the
-- buffer string, the OpenAI format and the approximate token counter.
--
-- This module currently ports the accepted message-like input forms and their
-- conversion to messages. The other utilities are added by later tasks.
module LangChain.Core.Messages.Utils
  ( MessageLike (..)
  , convertToMessage
  , toMessages
  , messageFromJson
  , messagesFromJson
  , messageChunkToMessage
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict', fromJSON)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..))
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import qualified LangChain.Core.Messages.AI as AI
import LangChain.Core.Messages.Base
  ( BaseMessage (..)
  , Content (..)
  , MessageError (..)
  , contentFromValue
  )
import qualified LangChain.Core.Messages.Chat as Chat
import qualified LangChain.Core.Messages.Function as Function
import qualified LangChain.Core.Messages.Human as Human
import qualified LangChain.Core.Messages.Modifier as Modifier
import qualified LangChain.Core.Messages.System as System
import qualified LangChain.Core.Messages.Tool as Tool
import LangChain.Core.Messages.Types (Message (..), MessageChunk (..))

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

-- | Convert a list of message-like inputs to messages.
--
-- Every input is converted with 'convertToMessage'; the first failure aborts
-- the conversion, following the Python @convert_to_messages@.
toMessages :: [MessageLike] -> Either MessageError [Message]
toMessages = traverse convertToMessage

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

-- | Convert a message chunk to its parent message.
--
-- The chunk's common fields, its parsed tool calls and its extra data are kept.
-- The chunk type, the tool-call fragments and the chunk position are dropped,
-- following the Python @message_chunk_to_message@.
messageChunkToMessage :: MessageChunk -> Message
messageChunkToMessage (HumanChunk chunk) =
  MessageHuman (Human.humanChunkMessage chunk)
messageChunkToMessage (SystemChunk chunk) =
  MessageSystem (System.systemChunkMessage chunk)
messageChunkToMessage (AIChunk chunk) =
  MessageAI (AI.aiChunkMessage chunk)
messageChunkToMessage (ToolChunk chunk) =
  MessageTool (Tool.toolChunkMessage chunk)
messageChunkToMessage (ChatChunk chunk) =
  MessageChat (Chat.chatChunkMessage chunk)
messageChunkToMessage (FunctionChunk chunk) =
  MessageFunction (Function.functionChunkMessage chunk)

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
-- chunk class names, and the call is routed through the object branch with the
-- mapped message type. A value that is not an envelope is read as an object.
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
            case constructorType (lastText (toList identifiers)) of
              Just messageType ->
                objectToMessage
                  ( Object
                      ( if KeyMap.member "type" fields
                          then fields
                          else KeyMap.insert "type" (String messageType) fields
                      )
                  )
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

-- | Map an envelope class name to a message type, rejecting every other name.
constructorType :: Maybe Text -> Maybe Text
constructorType (Just "HumanMessage") = Just "human"
constructorType (Just "HumanMessageChunk") = Just "human"
constructorType (Just "AIMessage") = Just "ai"
constructorType (Just "AIMessageChunk") = Just "ai"
constructorType (Just "SystemMessage") = Just "system"
constructorType (Just "SystemMessageChunk") = Just "system"
constructorType (Just "FunctionMessage") = Just "function"
constructorType (Just "FunctionMessageChunk") = Just "function"
constructorType (Just "ToolMessage") = Just "tool"
constructorType (Just "ToolMessageChunk") = Just "tool"
constructorType (Just "RemoveMessage") = Just "remove"
constructorType _ = Nothing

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
