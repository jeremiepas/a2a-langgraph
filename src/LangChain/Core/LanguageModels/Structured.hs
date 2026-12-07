-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | Structured output with the tool-call strategy.
--
-- This module ports the @with_structured_output@ surface of
-- @libs/core/langchain_core/language_models/chat_models.py@ of
-- @langchain-core@ 1.8.6. A caller supplies a JSON schema and a set of options;
-- the wrapper binds the schema as one tool with 'ChoiceAny', invokes the model
-- and reads the first tool call whose name is the schema name. The parsed value
-- is the argument object of that call, so no typed schema is required: a caller
-- that wants a typed value decodes the JSON itself.
--
-- The tool call may live in the standard @tool_call@ content block or in the
-- provider @tool_calls@ additional data (the OpenAI @function.name@ and
-- @function.arguments@ shape is understood). A refusal is checked before the
-- tool call, as Python's @raise_if_refused@ does. With
-- 'structuredIncludeRaw' a failure is a value carried by 'StructuredRaw';
-- without it the failure is raised.
module LangChain.Core.LanguageModels.Structured
  ( StructuredStrategy (..)
  , StructuredOptions (..)
  , defaultStructuredOptions
  , StructuredOutput (..)
  , StructuredCall
  , StructuredError (..)
  , ModelRefusalError (..)
  , withStructuredOutput
  , resolveSchemaName
  , refusalFromMessage
  ) where

import Control.Exception (Exception, SomeException, throwIO, toException)
import Data.Aeson (Value (..), eitherDecodeStrict')
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import LangChain.Core.LanguageModels.ChatModels
  ( CallOptions
  , ChatModel (..)
  , ChatModelError (..)
  , ModelInput
  , StructuredStrategy (..)
  , ToolChoice (..)
  , ToolDefinition (..)
  , bindTools
  , invokeChatModel
  )
import LangChain.Core.Messages
  ( BaseMessage (..)
  , Content (..)
  , Message
  , messageBase
  , messageContent
  , messageText
  )

-- | The options of a structured-output wrapper.
--
-- The strategy selects the provider technique. The remaining options carry the
-- @include_raw@ shape, an optional schema name, the provider @strict@ flag and
-- any extra provider keys.
data StructuredOptions = StructuredOptions
  { structuredIncludeRaw :: !Bool
  -- ^ Return a 'StructuredRaw' value instead of a 'StructuredParsed' one.
  , structuredStrategy :: !StructuredStrategy
  -- ^ The structured-output strategy the wrapper asks the model for.
  , structuredName :: !(Maybe Text)
  -- ^ An explicit schema name; when absent the schema supplies the name.
  , structuredStrict :: !(Maybe Bool)
  -- ^ The provider @strict@ flag, kept for a provider that accepts one.
  , structuredExtra :: !(Map Text Value)
  -- ^ Extra provider keys, kept for a provider that accepts them.
  }
  deriving stock (Eq, Show)

-- | The default structured options: no raw message, the tool-call strategy, no
-- explicit name, no strict flag and no extra keys.
defaultStructuredOptions :: StructuredOptions
defaultStructuredOptions =
  StructuredOptions
    { structuredIncludeRaw = False
    , structuredStrategy = StructuredToolCall
    , structuredName = Nothing
    , structuredStrict = Nothing
    , structuredExtra = Map.empty
    }

-- | The result of a structured-output call.
--
-- Without the raw message the wrapper returns 'StructuredParsed': the parsed
-- value or 'Nothing' when the model made no matching tool call. With the raw
-- message it returns 'StructuredRaw', which keeps the message, the parsed value
-- or 'Nothing', and the parsing failure or 'Nothing'.
data StructuredOutput
  = StructuredParsed !(Maybe Value)
  -- ^ The parsed argument object, or 'Nothing' when no call matched.
  | StructuredRaw
      { structuredRawMessage :: !Message
      -- ^ The message the model returned.
      , structuredParsedValue :: !(Maybe Value)
      -- ^ The parsed argument object, or 'Nothing' when there was none.
      , structuredParsingError :: !(Maybe SomeException)
      -- ^ The parsing failure, or 'Nothing' when parsing succeeded.
      }
  deriving stock (Show)

-- | A callable that invokes a bound model and parses one structured result.
type StructuredCall = ModelInput -> CallOptions -> IO StructuredOutput

-- | A failure while reading the arguments of a structured-output tool call.
--
-- Only a JSON object is a valid schema value; a non-object argument value or a
-- string that does not decode to an object is refused.
newtype StructuredError
  = StructuredArgumentsNotJson Text
  -- ^ The arguments were not a JSON object; the text describes the value.

-- | Show the arguments that were not a JSON object.
instance Show StructuredError where
  show (StructuredArgumentsNotJson text) =
    "StructuredArgumentsNotJson: " <> Text.unpack text

-- | A structured-output argument failure can abort a call.
instance Exception StructuredError

-- | A refusal of the model.
--
-- The message holds the Python refusal text and the raw assistant message that
-- carried it.
data ModelRefusalError = ModelRefusalError
  { refusalErrorMessage :: !Text
  -- ^ The Python refusal message, including the category and refusal text.
  , refusalRawMessage :: !(Maybe Message)
  -- ^ The assistant message that refused.
  }

-- | Show the Python refusal message.
instance Show ModelRefusalError where
  show = Text.unpack . refusalErrorMessage

-- | A model refusal can abort a structured-output call.
instance Exception ModelRefusalError

-- | Build a structured-output wrapper for a model and a JSON schema.
--
-- The tool-call strategy needs a model with tool support: the schema is bound
-- as one 'DefinitionSchema' tool with 'ChoiceAny', and the returned
-- 'StructuredCall' invokes the bound model and parses the first matching tool
-- call. A model without tool support is refused with
-- 'StructuredOutputNotImplemented'. The JSON-mode and JSON-schema strategies
-- need a provider hook that this library does not have yet, so they are refused
-- with 'UnsupportedStructuredStrategy' naming the strategy.
withStructuredOutput ::
  ChatModel ->
  Value ->
  StructuredOptions ->
  Either ChatModelError StructuredCall
withStructuredOutput model schema options
  | not (chatModelSupportsTools model) =
      Left StructuredOutputNotImplemented
  | otherwise =
      case structuredStrategy options of
        StructuredToolCall -> do
          bound <- bindTools model [DefinitionSchema schema] ChoiceAny
          let schemaName = resolveSchemaName options schema
          pure (runStructured bound schemaName options)
        strategy -> Left (UnsupportedStructuredStrategy strategy)

-- | Resolve the name a tool call must carry.
--
-- The explicit 'structuredName' wins. Otherwise the name is the @function.name@
-- of the schema, then the JSON-schema @title@, then a top-level @name@. The
-- empty text means the schema supplies no name.
resolveSchemaName :: StructuredOptions -> Value -> Text
resolveSchemaName options schema =
  fromMaybe "" $
    firstJust
      [ structuredName options
      , functionString "name" schemaObject
      , lookupString "title" schemaObject
      , lookupString "name" schemaObject
      ]
  where
    schemaObject = case schema of
      Object object -> object
      _ -> KeyMap.empty

-- | Read a refusal from a message.
--
-- A standard @refusal@ content block wins; otherwise response metadata (or
-- additional data) with @stop_reason = "refusal"@ is a refusal. The category is
-- the block category, the @stop_details.category@ value, or @refusal@, and the
-- text is the block text, the @stop_details.explanation@ value, or the standard
-- message text.
refusalFromMessage :: Message -> Maybe ModelRefusalError
refusalFromMessage message =
  case refusalBlock (messageContent message) of
    Just (category, text) ->
      Just (ModelRefusalError (refusalMessage category text) (Just message))
    Nothing ->
      case firstJust
        [ stopRefusal (baseMessageResponseMetadata (messageBase message))
        , stopRefusal (baseMessageAdditionalKwargs (messageBase message))
        ] of
        Just (category, detailsText) ->
          Just
            ( ModelRefusalError
                (refusalMessage category (fromMaybe (messageText message) detailsText))
                (Just message)
            )
        Nothing -> Nothing

-- | Invoke a bound model and parse its structured result.
runStructured :: ChatModel -> Text -> StructuredOptions -> StructuredCall
runStructured model schemaName options input callOptions = do
  message <- invokeChatModel model input callOptions
  parseStructured options schemaName message

-- | Parse one structured result from the assistant message.
parseStructured :: StructuredOptions -> Text -> Message -> IO StructuredOutput
parseStructured options schemaName message =
  case refusalFromMessage message of
    Just refusal
      | structuredIncludeRaw options ->
          pure (StructuredRaw message Nothing (Just (toException refusal)))
      | otherwise -> throwIO refusal
    Nothing ->
      case firstMatchingToolCall schemaName (messageToolCalls message) of
        Nothing ->
          pure $
            if structuredIncludeRaw options
              then StructuredRaw message Nothing Nothing
              else StructuredParsed Nothing
        Just call ->
          case decodeArguments (extractedCallArguments call) of
            Right value ->
              pure $
                if structuredIncludeRaw options
                  then StructuredRaw message (Just value) Nothing
                  else StructuredParsed (Just value)
            Left failure
              | structuredIncludeRaw options ->
                  pure (StructuredRaw message Nothing (Just (toException failure)))
              | otherwise -> throwIO failure

-- | The tool calls carried by a message, in the order the message presents
-- them: standard content blocks first, then additional provider data.
data ExtractedToolCall = ExtractedToolCall
  { extractedCallName :: !Text
  , extractedCallArguments :: !Value
  }

-- | The calls a message carries.
messageToolCalls :: Message -> [ExtractedToolCall]
messageToolCalls message =
  contentToolCalls (messageContent message)
    <> additionalToolCalls (baseMessageAdditionalKwargs (messageBase message))

-- | The tool calls carried by standard content blocks.
contentToolCalls :: Content -> [ExtractedToolCall]
contentToolCalls (TextContent _) = []
contentToolCalls (BlockContent blocks) = mapMaybe blockToolCall blocks

-- | Read one standard content block as a tool call.
blockToolCall :: Value -> Maybe ExtractedToolCall
blockToolCall (Object object) =
  case lookupString "type" object of
    Just blockType
      | blockType == "tool_call" || blockType == "tool_use" ->
          toolCallFromObject object
    _ -> Nothing
blockToolCall _ = Nothing

-- | The tool calls carried by additional provider data.
additionalToolCalls :: Map Text Value -> [ExtractedToolCall]
additionalToolCalls values =
  case Map.lookup "tool_calls" values of
    Just (Array calls) -> mapMaybe valueToolCall (toList calls)
    _ -> maybe [] singleCall (Map.lookup "function_call" values)
  where
    singleCall value = maybe [] pure (valueToolCall value)

-- | Read one additional-data value as a tool call.
valueToolCall :: Value -> Maybe ExtractedToolCall
valueToolCall (Object object) = toolCallFromObject object
valueToolCall _ = Nothing

-- | Read a tool-call object in either the standard or the OpenAI shape.
toolCallFromObject :: KeyMap.KeyMap Value -> Maybe ExtractedToolCall
toolCallFromObject object = do
  name <-
    firstJust
      [ lookupString "name" object
      , functionString "name" object
      ]
  let arguments =
        fromMaybe
          (Object KeyMap.empty)
          ( firstJust
              [ KeyMap.lookup "args" object
              , KeyMap.lookup "arguments" object
              , KeyMap.lookup "input" object
              , functionValue "arguments" object
              , functionValue "args" object
              ]
          )
  pure (ExtractedToolCall name arguments)

-- | The @function@ object of a tool-call object, when present.
functionObject :: KeyMap.KeyMap Value -> Maybe (KeyMap.KeyMap Value)
functionObject object =
  case KeyMap.lookup "function" object of
    Just (Object function) -> Just function
    _ -> Nothing

-- | Look a string member up inside the @function@ object.
functionString :: Key -> KeyMap.KeyMap Value -> Maybe Text
functionString key object = functionObject object >>= lookupString key

-- | Look a member up inside the @function@ object.
functionValue :: Key -> KeyMap.KeyMap Value -> Maybe Value
functionValue key object = functionObject object >>= KeyMap.lookup key

-- | The first tool call whose name matches.
firstMatchingToolCall :: Text -> [ExtractedToolCall] -> Maybe ExtractedToolCall
firstMatchingToolCall name =
  listToMaybe . filter ((== name) . extractedCallName)

-- | Decode the arguments of a tool call.
--
-- An object is already the schema value. A string is decoded as JSON and must
-- produce an object; any other value is refused.
decodeArguments :: Value -> Either StructuredError Value
decodeArguments value@(Object _) = Right value
decodeArguments (String text) =
  case eitherDecodeStrict' (TextEncoding.encodeUtf8 text) of
    Right decoded@(Object _) -> Right decoded
    _ -> Left (StructuredArgumentsNotJson text)
decodeArguments value =
  Left (StructuredArgumentsNotJson (Text.pack (show value)))

-- | The first refusal block of a content.
refusalBlock :: Content -> Maybe (Text, Text)
refusalBlock (TextContent _) = Nothing
refusalBlock (BlockContent blocks) = firstJust (map blockRefusal blocks)

-- | Read one content block as a refusal carrying its category and text.
--
-- The standard block carries the text under @refusal@ and the category under
-- @extras.category@; the port also accepts the flat @text@ and @category@
-- spellings used by its tests and by older provider data.
blockRefusal :: Value -> Maybe (Text, Text)
blockRefusal (Object object)
  | lookupString "type" object == Just "refusal" =
      Just
        ( fromMaybe
            "refusal"
            ( firstJust
                [ lookupString "category" object
                , lookupString "refusal_category" object
                , nestedString "extras" "category" object
                ]
            )
        , fromMaybe
            ""
            ( firstJust
                [ lookupString "text" object
                , lookupString "refusal" object
                ]
            )
        )
blockRefusal _ = Nothing

-- | The category and optional text of a @stop_reason = "refusal"@ marker.
stopRefusal :: Map Text Value -> Maybe (Text, Maybe Text)
stopRefusal values
  | Map.lookup "stop_reason" values == Just (String "refusal") =
      Just (stopDetailsCategory values, stopDetailsText values)
  | otherwise = Nothing

-- | The category carried by @stop_details@, or @refusal@.
stopDetailsCategory :: Map Text Value -> Text
stopDetailsCategory values =
  fromMaybe "refusal" $
    case Map.lookup "stop_details" values of
      Just (Object details) -> lookupString "category" details
      _ -> Nothing

-- | The explanation carried by @stop_details@, when present.
stopDetailsText :: Map Text Value -> Maybe Text
stopDetailsText values =
  case Map.lookup "stop_details" values of
    Just (Object details) -> lookupString "explanation" details
    _ -> Nothing

-- | The Python refusal message.
refusalMessage :: Text -> Text -> Text
refusalMessage category text =
  "Model refused to produce the requested output"
    <> " (category='"
    <> category
    <> "')"
    <> (if Text.null text then "" else ": " <> text)

-- | The first present value.
firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Just value : _) = Just value
firstJust (Nothing : rest) = firstJust rest

-- | Look a string member up in a JSON object.
lookupString :: Key -> KeyMap.KeyMap Value -> Maybe Text
lookupString key object = case KeyMap.lookup key object of
  Just (String value) -> Just value
  _ -> Nothing

-- | Look a string member up inside a nested JSON object.
nestedString :: Key -> Key -> KeyMap.KeyMap Value -> Maybe Text
nestedString outer inner object =
  case KeyMap.lookup outer object of
    Just (Object nested) -> lookupString inner nested
    _ -> Nothing
