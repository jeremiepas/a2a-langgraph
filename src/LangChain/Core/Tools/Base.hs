-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The tool contract: a name, a description, an argument schema and a call.
--
-- This module ports @libs/core/langchain_core/tools/base.py@. A tool follows
-- the Python @BaseTool@. It carries the model-visible description, an argument
-- schema that is either a ready-made JSON object or a declaration, a
-- return-direct flag, one of the two response formats, optional provider extras
-- and the call that runs it.
--
-- The full argument schema and the tool-call schema differ: the model sees the
-- tool-call schema, which leaves out every injected argument, while the tool
-- itself still knows the injected argument's name and type. The callback
-- arguments @run_manager@ and @callbacks@ never reach either schema.
--
-- A run reports to the callback manager of its 'ToolRun', when it carries one:
-- the start event comes before the arguments are checked and the end or error
-- event comes after the call.
module LangChain.Core.Tools.Base
  ( ArgSpec (..)
  , ArgsSchema (..)
  , InjectedArg (..)
  , ResponseFormat (..)
  , ToolException (..)
  , ToolFailure (..)
  , ToolErrorHandler (..)
  , ValidationErrorHandler (..)
  , ToolRun (..)
  , ToolCall (..)
  , MessageStatus (..)
  , ToolMessage (..)
  , ToolInput (..)
  , ToolResult (..)
  , BaseTool (..)
  , toolArgs
  , toolCallSchema
  , argsSchema
  , validateArgs
  , invokeTool
  , runTool
  , normalizeContent
  ) where

import Control.Exception
  ( Exception
  , SomeException
  , displayException
  , fromException
  , throwIO
  , try
  )
import Data.Aeson (Result (..), ToJSON (toJSON), Value (..), encode, fromJSON)
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LazyBytes
import Data.Char (toUpper)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import LangChain.Core.Callbacks
  ( CallbackManager
  , RunManager
  , StartOptions (..)
  , onToolStart
  , toolEnd
  , toolErrorWith
  )

-- | The declaration of one argument and its JSON schema.
--
-- The name is the key in the schema's @properties@ object, the type is the
-- JSON type, the required flag decides whether the name is added to the
-- schema's @required@ list and the description is optional. An argument marked
-- as injected is declared here but hidden from the model.
data ArgSpec = ArgSpec
  { argSpecName :: !Text
  -- ^ The name of the argument, the key in the @properties@ object.
  , argSpecType :: !Text
  -- ^ The JSON type of the argument, such as @integer@ or @string@.
  , argSpecRequired :: !Bool
  -- ^ Whether the argument belongs to the schema's @required@ list.
  , argSpecDescription :: !(Maybe Text)
  -- ^ The optional description of the argument.
  , argSpecInjected :: !(Maybe InjectedArg)
  -- ^ The injection marker, when the argument does not come from the model.
  }
  deriving stock (Eq, Show)

-- | How an injected argument is supplied at run time.
--
-- An injected argument is declared on the tool but excluded from the schema a
-- model sees. The tool-call identifier is read from the tool call; every other
-- injected argument is read from the 'ToolRun' context.
data InjectedArg
  = -- | An argument supplied by the caller rather than by the model.
    InjectedToolArg
  | -- | The identifier of the tool call being run.
    InjectedToolCallId
  deriving stock (Eq, Show)

-- | The argument schema of a tool.
--
-- A schema is either a ready-made JSON object, used as it is, or a declaration
-- of the argument list. A declaration carries an optional title and
-- description and produces a JSON object with a @properties@ object and a
-- @required@ list.
data ArgsSchema
  = -- | A JSON object schema kept as it is.
    ArgsJson !Value
  | -- | A declared argument list and its optional schema title and description.
    ArgsDeclared
      { argsDeclaredTitle :: !(Maybe Text)
      -- ^ The optional title of the schema.
      , argsDeclaredDescription :: !(Maybe Text)
      -- ^ The optional description of the schema.
      , argsDeclaredArgs :: ![ArgSpec]
      -- ^ The declared arguments.
      }
  deriving stock (Eq, Show)

-- | The two response formats of a tool.
--
-- In the 'Content' format the call's value is the message content. In the
-- 'ContentAndArtifact' format the call returns a pair of the content and the
-- artifact.
data ResponseFormat
  = -- | The call's value is the message content.
    Content
  | -- | The call returns a pair of the content and the artifact.
    ContentAndArtifact
  deriving stock (Eq, Show)

-- | A failure raised by a tool itself.
--
-- The optional message is the text the tool chose to raise. It is also what
-- the boolean tool-error setting uses as the message content, or the fixed
-- @Tool execution error@ text when the message is absent.
newtype ToolException = ToolException
  { toolExceptionMessage :: Maybe Text
  -- ^ The optional message of the failure.
  }
  deriving stock (Eq, Show)

-- | A tool failure can abort a run.
instance Exception ToolException where
  displayException =
    Text.unpack . fromMaybe "Tool execution error" . toolExceptionMessage

-- | A failure raised while a tool is run.
--
-- The tool-exception arm covers a failure of the tool itself, the validation
-- arm covers arguments that do not fit the schema and the value arm covers a
-- malformed result such as a non-pair in the content-and-artifact format.
data ToolFailure
  = -- | The tool raised a tool exception.
    ToolFailureException !ToolException
  | -- | The arguments failed validation.
    ToolFailureValidation !Text
  | -- | The tool produced a malformed value.
    ToolFailureValue !Text
  deriving stock (Eq, Show)

-- | A tool failure can abort a run.
instance Exception ToolFailure where
  displayException = \case
    ToolFailureException exception -> displayException exception
    ToolFailureValidation text -> Text.unpack text
    ToolFailureValue text -> Text.unpack text

-- | How a tool treats an exception of the tool-exception kind.
--
-- 'ToolErrorRaise' re-raises the exception, 'ToolErrorMessage' uses the
-- exception message, 'ToolErrorText' uses the given text and
-- 'ToolErrorHandler' uses the handler's result. A handled failure becomes an
-- error tool message when the run has a tool-call identifier.
data ToolErrorHandler
  = -- | Re-raise the tool exception.
    ToolErrorRaise
  | -- | Use the exception message, or the fixed execution-error text.
    ToolErrorMessage
  | -- | Use the given text as the content.
    ToolErrorText !Text
  | -- | Use the handler's result as the content.
    ToolErrorHandler !(ToolException -> IO Value)

-- | How a tool treats an error raised while the arguments are validated.
--
-- 'ValidationErrorRaise' re-raises the error, 'ValidationErrorDefault' uses
-- the fixed validation-error text, 'ValidationErrorText' uses the given text
-- and 'ValidationErrorHandler' uses the handler's result.
data ValidationErrorHandler
  = -- | Re-raise the validation error.
    ValidationErrorRaise
  | -- | Use the fixed @Tool input validation error@ text.
    ValidationErrorDefault
  | -- | Use the given text as the content.
    ValidationErrorText !Text
  | -- | Use the handler's result as the content.
    ValidationErrorHandler !(Text -> IO Value)

-- | The run-time context supplied to a tool call.
--
-- The context carries the identifier of the full tool call, when the tool was
-- invoked with one, the values of the injected arguments the caller owns and
-- the optional callback manager the run reports to. A tool declared with
-- 'InjectedToolCallId' reads the identifier from here; every other injected
-- argument is read from 'toolRunInjectedArgs'. The callback manager receives
-- the start event before the call and the end or error event after it.
data ToolRun = ToolRun
  { toolRunCallId :: !(Maybe Text)
  -- ^ The identifier of the tool call, when the tool was invoked with one.
  , toolRunInjectedArgs :: !(Map Text Value)
  -- ^ The values of the injected arguments the caller supplies.
  , toolRunManager :: !(Maybe CallbackManager)
  -- ^ The callback manager of the run, when the caller supplied one.
  , toolRunStart :: !StartOptions
  -- ^ The options of the run start the callback manager receives.
  }

-- | A model tool call.
--
-- A tool call carries the identifier the model gave it, the name of the tool
-- the model selected and the arguments as a JSON object. The identifier is
-- optional because a provider may omit it; a call without one does not become
-- a tool message.
data ToolCall = ToolCall
  { toolCallId :: !(Maybe Text)
  -- ^ The identifier of the tool call.
  , toolCallName :: !Text
  -- ^ The name of the tool the model selected.
  , toolCallArgs :: !Value
  -- ^ The arguments of the call as a JSON object.
  }
  deriving stock (Eq, Show)

-- | The status of a tool message.
--
-- A run that succeeds produces 'MessageSuccess'; a handled error produces
-- 'MessageError'.
data MessageStatus
  = -- | The tool call succeeded.
    MessageSuccess
  | -- | The run handled an error.
    MessageError
  deriving stock (Eq, Show)

-- | The message a run returns when it was invoked with a tool call.
--
-- The message carries the identifier of the call, the name of the tool, the
-- content the run produced, an optional artifact and the run's status.
data ToolMessage = ToolMessage
  { toolMessageCallId :: !Text
  -- ^ The identifier of the tool call the message answers.
  , toolMessageName :: !Text
  -- ^ The name of the tool that ran.
  , toolMessageContent :: !Value
  -- ^ The content the tool produced.
  , toolMessageArtifact :: !(Maybe Value)
  -- ^ The optional artifact of a content-and-artifact tool.
  , toolMessageStatus :: !MessageStatus
  -- ^ The status of the run.
  }
  deriving stock (Eq, Show)

-- | The three forms a caller may pass to 'invokeTool'.
--
-- A text is the single input of a simple tool, an argument object is the
-- arguments of a structured tool and a tool call carries the identifier and
-- the arguments of a model call.
data ToolInput
  = -- | A single string argument.
    ToolInputText !Text
  | -- | An argument object.
    ToolInputArgs !Value
  | -- | A full model tool call.
    ToolInputCall !ToolCall
  deriving stock (Eq, Show)

-- | The result of a run.
--
-- A run invoked without a tool call returns the value its call produced; a run
-- invoked with a tool call returns a 'ToolMessage'. A call may also produce a
-- tool-output value itself: a 'ToolResultMessage', or a non-empty list of them,
-- is a result that is already a message and passes through unchanged.
data ToolResult
  = -- | The value the tool produced.
    ToolResultValue !Value
  | -- | The tool message the call produced or the run built.
    ToolResultMessage !ToolMessage
  | -- | The non-empty list of tool messages the call produced.
    ToolResultMessages ![ToolMessage]
  deriving stock (Eq, Show)

-- | A tool: a name, a description, an argument schema and a call.
--
-- The record follows the Python @BaseTool@. The argument schema is exposed
-- through 'toolArgs' and 'toolCallSchema'; the latter leaves out injected
-- arguments. The call receives the 'ToolRun' context and the arguments as a
-- JSON object and returns the call's value.
data BaseTool = BaseTool
  { baseToolName :: !Text
  -- ^ The name of the tool.
  , baseToolDescription :: !Text
  -- ^ The description of the tool.
  , baseToolArgsSchema :: !ArgsSchema
  -- ^ The full argument schema of the tool.
  , baseToolReturnDirect :: !Bool
  -- ^ Whether the tool's result ends the agent loop.
  , baseToolResponseFormat :: !ResponseFormat
  -- ^ The response format of the tool.
  , baseToolExtras :: !(Maybe Value)
  -- ^ Optional provider extras kept with the tool.
  , baseToolHandleToolError :: !ToolErrorHandler
  -- ^ The policy for a tool-exception failure.
  , baseToolHandleValidationError :: !ValidationErrorHandler
  -- ^ The policy for an argument-validation error.
  , baseToolRun :: !(ToolRun -> Value -> IO ToolResult)
  -- ^ Run the tool over its arguments.
  --
  -- A plain 'ToolResultValue' is formatted into content by the run. A
  -- 'ToolResultMessage', or a non-empty 'ToolResultMessages' list, is a
  -- tool-output value: the run returns it unchanged and builds no message.
  }

-- | The argument properties of a tool.
--
-- This is the @properties@ object of the full argument schema. A ready-made
-- JSON schema contributes the @properties@ member of its root object; a
-- declared schema contributes one property per declared argument, including
-- injected arguments. The callback arguments @run_manager@ and @callbacks@
-- are never listed.
toolArgs :: BaseTool -> Value
toolArgs tool =
  case baseToolArgsSchema tool of
    ArgsJson value -> schemaProperties value
    ArgsDeclared _ _ args -> declaredProperties args

-- | The schema a model sees.
--
-- A ready-made JSON schema is passed through. A declared schema keeps its
-- title, reuses the tool description when it has no description of its own and
-- lists only the arguments the model supplies: injected arguments and the
-- callback arguments are left out of both @properties@ and @required@.
toolCallSchema :: BaseTool -> Value
toolCallSchema tool =
  case baseToolArgsSchema tool of
    ArgsJson value -> value
    ArgsDeclared title description args ->
      argsSchema
        title
        (Just (fromMaybe (baseToolDescription tool) description))
        (modelVisibleArgs args)

-- | Validate an argument object against an argument schema.
--
-- Every required argument must be present and every argument that is present
-- must have the JSON type the schema declares. A declared schema ignores its
-- injected arguments and its callback arguments, which the model never
-- supplies; a ready-made JSON schema contributes its own @properties@ and
-- @required@ lists. A value that is not an object does not fit an object
-- schema.
validateArgs :: ArgsSchema -> Value -> Either Text ()
validateArgs schema arguments =
  case schema of
    ArgsJson value -> validateJsonArgs value arguments
    ArgsDeclared _ _ args ->
      validateDeclaredArgs
        (modelVisibleArgs (schemaArgs args))
        arguments

-- | Validate an argument object against a declared argument list.
validateDeclaredArgs :: [ArgSpec] -> Value -> Either Text ()
validateDeclaredArgs args arguments =
  case arguments of
    Object fields -> mapM_ (checkArg fields) args
    _ -> Left "tool arguments must be a JSON object"
  where
    checkArg fields arg =
      case KeyMap.lookup (fromText (argSpecName arg)) fields of
        Nothing
          | argSpecRequired arg ->
              Left ("missing required argument " <> argSpecName arg)
          | otherwise -> Right ()
        Just value ->
          checkJsonType (argSpecName arg) (Just (argSpecType arg)) value

-- | Validate an argument object against a ready-made JSON object schema.
validateJsonArgs :: Value -> Value -> Either Text ()
validateJsonArgs schema arguments =
  case (schema, arguments) of
    (Object schemaObject, Object fields) -> do
      mapM_ (checkRequired fields) (jsonRequiredNames schemaObject)
      mapM_ (checkProperty fields) (jsonProperties schemaObject)
    (Object _, _) -> Left "tool arguments must be a JSON object"
    _ -> Right ()
  where
    checkRequired fields name =
      case KeyMap.lookup (fromText name) fields of
        Nothing -> Left ("missing required argument " <> name)
        Just _ -> Right ()
    checkProperty fields (name, property) =
      case KeyMap.lookup (fromText name) fields of
        Nothing -> Right ()
        Just value -> checkJsonType name (jsonType property) value

-- | The @required@ names of a ready-made JSON schema.
jsonRequiredNames :: KeyMap.KeyMap Value -> [Text]
jsonRequiredNames schema =
  case KeyMap.lookup "required" schema of
    Just (Array values) -> [name | String name <- toList values]
    _ -> []

-- | The @properties@ object of a ready-made JSON schema.
jsonProperties :: KeyMap.KeyMap Value -> [(Text, Value)]
jsonProperties schema =
  case KeyMap.lookup "properties" schema of
    Just (Object properties) ->
      [(Key.toText key, value) | (key, value) <- KeyMap.toList properties]
    _ -> []

-- | The JSON type declared by a property schema, when it declares one.
jsonType :: Value -> Maybe Text
jsonType (Object property) =
  case KeyMap.lookup "type" property of
    Just (String name) -> Just name
    _ -> Nothing
jsonType _ = Nothing

-- | Check a value against a declared JSON type.
checkJsonType :: Text -> Maybe Text -> Value -> Either Text ()
checkJsonType name jsonTypeName value =
  case jsonTypeName of
    Nothing -> Right ()
    Just expected
      | matchesJsonType expected value -> Right ()
      | otherwise ->
          Left ("argument " <> name <> " must be of type " <> expected)

-- | Whether a value has the given JSON type.
matchesJsonType :: Text -> Value -> Bool
matchesJsonType expected value =
  case expected of
    "string" -> isString
    "integer" -> isInteger
    "number" -> isNumber
    "boolean" -> isBoolean
    "object" -> isObject
    "array" -> isArray
    "null" -> isNull
    _ -> True
  where
    isString = case value of
      String _ -> True
      _ -> False
    isInteger =
      case fromJSON value of
        Success (_ :: Int) -> True
        Error _ -> False
    isNumber = case value of
      Number _ -> True
      _ -> False
    isBoolean = case value of
      Bool _ -> True
      _ -> False
    isObject = case value of
      Object _ -> True
      _ -> False
    isArray = case value of
      Array _ -> True
      _ -> False
    isNull = case value of
      Null -> True
      _ -> False

-- | Run a tool over a text, an argument object or a tool call.
--
-- A text is passed to the call as a JSON string and is not validated against
-- an object schema: it is the single argument of a simple tool. An argument
-- object and the arguments of a full tool call are run by 'runTool', which
-- validates them and applies the simple-tool single-argument rule. A full tool
-- call also supplies its identifier to the 'ToolRun' context and produces a
-- 'ToolMessage' carrying the call identifier, the tool name, the result and a
-- success status. A call that already produced a 'ToolMessage', or a non-empty
-- list of them, is a tool-output value and is returned unchanged instead.
--
-- A tool that declares the injected tool-call identifier takes its value from
-- the full tool call: the identifier is written into the arguments under the
-- declared argument's name, overwriting any value the model supplied. A run
-- that is not a full tool call, or a call without an identifier, fails with a
-- value error naming the missing full tool call.
invokeTool :: BaseTool -> ToolInput -> ToolRun -> IO ToolResult
invokeTool tool input run =
  case input of
    ToolInputText text -> do
      requireFullToolCall tool
      runToolText tool (String text) run
    ToolInputArgs arguments -> do
      requireFullToolCall tool
      runTool tool arguments run
    ToolInputCall call ->
      case toolCallId call of
        Nothing -> do
          requireFullToolCall tool
          runTool tool (toolCallArgs call) run
        Just callId ->
          runTool
            tool
            (injectToolCallId tool callId (toolCallArgs call))
            run {toolRunCallId = Just callId}

-- | Fail when a tool needs a full tool call but was not given one.
--
-- A tool without an injected tool-call identifier runs from any input. A tool
-- that declares one takes the identifier from the call and cannot run from a
-- plain argument object or a text, so those inputs raise a value error.
requireFullToolCall :: BaseTool -> IO ()
requireFullToolCall tool =
  case injectedToolCallIdArgs tool of
    [] -> pure ()
    _ ->
      throwIO
        ( ToolFailureValue
            ( "A full tool call is required to supply the injected "
                <> "tool_call_id argument of tool "
                <> baseToolName tool
                <> "."
            )
        )

-- | Write the call's identifier into the injected argument of the arguments.
--
-- Only a tool that declares the injected tool-call identifier is changed; the
-- identifier replaces any value the model supplied for the argument under the
-- declared name.
injectToolCallId :: BaseTool -> Text -> Value -> Value
injectToolCallId tool callId arguments =
  case injectedToolCallIdArgs tool of
    [] -> arguments
    names ->
      case arguments of
        Object fields ->
          Object
            ( foldl
                (\current name -> KeyMap.insert (fromText name) (String callId) current)
                fields
                (map argSpecName names)
            )
        _ -> arguments

-- | The declared arguments that carry the injected tool-call identifier.
injectedToolCallIdArgs :: BaseTool -> [ArgSpec]
injectedToolCallIdArgs tool =
  case baseToolArgsSchema tool of
    ArgsDeclared _ _ args ->
      [ arg
      | arg <- args
      , argSpecInjected arg == Just InjectedToolCallId
      ]
    ArgsJson _ -> []

-- | The declared arguments the caller supplies through the run context.
--
-- This is the generic 'InjectedToolArg' marker. The tool-call identifier has
-- its own marker and is supplied by 'invokeTool' from the full tool call.
injectedToolArgs :: BaseTool -> [ArgSpec]
injectedToolArgs tool =
  case baseToolArgsSchema tool of
    ArgsDeclared _ _ args ->
      [ arg
      | arg <- args
      , argSpecInjected arg == Just InjectedToolArg
      ]
    ArgsJson _ -> []

-- | Write the caller-supplied injected arguments into the arguments.
--
-- Only arguments declared with 'InjectedToolArg' are changed. Their value is
-- read from 'toolRunInjectedArgs' under the declared name and never from the
-- model arguments: any value the model supplied is removed first and replaced
-- only when the caller supplied one.
injectToolArgs :: BaseTool -> ToolRun -> Value -> Value
injectToolArgs tool run arguments =
  case injectedToolArgs tool of
    [] -> arguments
    args ->
      case arguments of
        Object fields ->
          let names = map argSpecName args
              supplied =
                [ (name, value)
                | name <- names
                , Just value <-
                    [Map.lookup name (toolRunInjectedArgs run)]
                ]
              stripped =
                foldl
                  (\current name -> KeyMap.delete (fromText name) current)
                  fields
                  names
           in Object
                ( foldl
                    ( \current (name, value) ->
                        KeyMap.insert (fromText name) value current
                    )
                    stripped
                    supplied
                )
        _ -> arguments

-- | Run a tool over a text input without argument validation.
--
-- A text is the single input of a simple tool, so it is passed to the call as
-- it is. A tool exception the call raises is still subject to the tool error
-- policy of 'runTool'; the result of a successful call is returned unchanged,
-- including a tool-output value the call produced. The callback manager of the
-- run receives a start event before the call and a success or error event
-- after it.
runToolText :: BaseTool -> Value -> ToolRun -> IO ToolResult
runToolText tool value run = do
  started <- startToolRun tool run value
  outcome <- try (runToolTextCore tool value run)
  case outcome of
    Left exception -> do
      reportToolError run started exception
      throwIO exception
    Right result -> do
      reportToolEnd started result
      pure result

-- | Run a tool over a text without the callback events.
runToolTextCore :: BaseTool -> Value -> ToolRun -> IO ToolResult
runToolTextCore tool value run = do
  outcome <- try (baseToolRun tool run value)
  case outcome of
    Left exception -> applyToolError tool run exception
    Right result -> pure result

-- | Run a tool over its arguments as a JSON object.
--
-- A simple tool, which carries the single default argument @tool_input@,
-- accepts exactly one argument and raises a 'ToolException' naming the tool and
-- its arguments when it is given more or fewer. Every other tool validates its
-- arguments against the schema before the call. The injected arguments the
-- caller supplies in 'toolRunInjectedArgs' are written into the argument object
-- first, replacing any value the model supplied for them. The value the call
-- produced is split according to the response format by 'formatOutput'. When
-- the 'ToolRun' context carries a tool-call identifier, the content and artifact
-- become a 'ToolMessage' of success status; otherwise the content is the
-- result.
--
-- A 'ToolException' raised by the call is subject to the tool error policy
-- 'baseToolHandleToolError': an unhandled exception is re-raised, a handled one
-- becomes the run's content, and a handled error invoked with a full tool call
-- becomes an error 'ToolMessage'. A validation failure raised while the
-- arguments are checked is subject to the validation error policy
-- 'baseToolHandleValidationError'. Every exception that is neither a tool
-- exception nor a validation failure propagates unchanged, whatever either
-- policy says.
--
-- The callback manager of the run receives a start event before the arguments
-- are checked and the end event when the run produced a result, including a
-- handled failure. An exception that aborts the run is reported through the
-- error event before it propagates.
runTool :: BaseTool -> Value -> ToolRun -> IO ToolResult
runTool tool arguments run = do
  let resolved = injectToolArgs tool run arguments
  started <- startToolRun tool run resolved
  outcome <- try (runToolCore tool resolved run)
  case outcome of
    Left exception -> do
      reportToolError run started exception
      throwIO exception
    Right result -> do
      reportToolEnd started result
      pure result

-- | Run a tool over its resolved arguments without the callback events.
runToolCore :: BaseTool -> Value -> ToolRun -> IO ToolResult
runToolCore tool resolved run = do
  parsed <- try (parseArguments tool resolved)
  case parsed of
    Left exception -> applyRunError tool run exception
    Right () -> do
      outcome <- try (baseToolRun tool run resolved)
      case outcome of
        Left exception -> applyToolError tool run exception
        Right result -> finalizeResult tool run result

-- | Report the start of a run to its callback manager.
--
-- A run without a callback manager reports nothing. The start event carries the
-- serialized tool, the input string and the argument object; the returned run
-- manager receives the end or error event after the call.
startToolRun :: BaseTool -> ToolRun -> Value -> IO (Maybe RunManager)
startToolRun tool run input =
  case toolRunManager run of
    Nothing -> pure Nothing
    Just manager -> do
      let options = toolRunStart run
      runManager <-
        onToolStart
          manager
          options {startToolCallId = maybe (toolRunCallId run) Just (startToolCallId options)}
          ( Object
              ( KeyMap.fromList
                  [ ("name", String (baseToolName tool))
                  , ("description", String (baseToolDescription tool))
                  ]
              )
          )
          (toolInputText input)
          (Just input)
      pure (Just runManager)

-- | Report the successful end of a run to its callback manager.
--
-- A run without a run manager reports nothing. The content of the result is the
-- value the handler receives.
reportToolEnd :: Maybe RunManager -> ToolResult -> IO ()
reportToolEnd Nothing _ = pure ()
reportToolEnd (Just manager) result =
  toolEnd manager (toolResultContent result)

-- | Report the failure of a run to its callback manager.
--
-- A run without a run manager reports nothing; the caller re-raises the
-- exception after this report. The event carries the tool-call identifier of
-- the run, when there is one.
reportToolError :: ToolRun -> Maybe RunManager -> SomeException -> IO ()
reportToolError _ Nothing _ = pure ()
reportToolError run (Just manager) exception =
  toolErrorWith manager exception (toolRunCallId run)

-- | The value a result contributes to the end event.
toolResultContent :: ToolResult -> Value
toolResultContent = \case
  ToolResultValue value -> value
  ToolResultMessage message -> toolMessageContent message
  ToolResultMessages messages -> toJSON (map toolMessageContent messages)

-- | The input text of a start event.
--
-- A text input is used as it is; every other input is rendered as its JSON
-- text, as the Python @str@ of a tool input does.
toolInputText :: Value -> Text
toolInputText (String text) = text
toolInputText value = jsonText value

-- | Check the arguments of a run before the call.
--
-- The single-input rule and argument validation run here. A tool exception the
-- single-input rule raises is subject to the tool error policy, a validation
-- failure is subject to the validation error policy and every other exception
-- propagates whatever that policy says. The call itself runs after this check,
-- so an exception it raises is never mistaken for a validation failure.
parseArguments :: BaseTool -> Value -> IO ()
parseArguments tool arguments = do
  enforceSingleInput tool arguments
  case validateArgs (baseToolArgsSchema tool) arguments of
    Left message -> throwIO (ToolFailureValidation message)
    Right () -> pure ()

-- | Finalize the result of a successful call.
--
-- A tool-output value the call produced -- a 'ToolResultMessage', or a
-- non-empty 'ToolResultMessages' list -- is returned unchanged, with no new
-- message built. Every other result is a plain 'ToolResultValue' and is
-- finalized by 'finalizeValue'; an empty message list is content, as the
-- Python empty list is.
finalizeResult :: BaseTool -> ToolRun -> ToolResult -> IO ToolResult
finalizeResult _ _ result@(ToolResultMessage _) = pure result
finalizeResult _ _ result@(ToolResultMessages messages)
  | not (null messages) = pure result
finalizeResult tool run (ToolResultMessages _) =
  finalizeValue tool run (toJSON ([] :: [Value]))
finalizeResult tool run (ToolResultValue value) = finalizeValue tool run value

-- | Turn the value of a successful call into a run result.
--
-- The value is split according to the response format. A run with a tool-call
-- identifier returns a success 'ToolMessage' with the identifier, the tool name
-- and the normalized content; a run without one returns the content as a
-- value.
finalizeValue :: BaseTool -> ToolRun -> Value -> IO ToolResult
finalizeValue tool run value =
  case formatOutput (baseToolResponseFormat tool) value of
    Left message -> throwIO (ToolFailureValue message)
    Right (content, artifact) ->
      pure $
        case toolRunCallId run of
          Nothing -> ToolResultValue content
          Just callId ->
            successToolMessage tool callId content artifact

-- | Build the success tool message of a run invoked with a tool call.
--
-- The identifier and name come from the run, the content is the value the call
-- produced and the artifact is the optional second member of a
-- content-and-artifact pair. The status is 'MessageSuccess'.
successToolMessage :: BaseTool -> Text -> Value -> Maybe Value -> ToolResult
successToolMessage tool callId content artifact =
  toolMessageResult tool callId content artifact MessageSuccess

-- | Build the error tool message of a handled failure.
--
-- The identifier and name come from the run and the content is the handled
-- failure. A handled failure carries no artifact and its status is
-- 'MessageError'.
errorToolMessage :: BaseTool -> Text -> Value -> ToolResult
errorToolMessage tool callId content =
  toolMessageResult tool callId content Nothing MessageError

-- | Build the tool message of a run invoked with a tool call.
--
-- The identifier and name come from the run, the content is normalized into
-- message content and the caller supplies the optional artifact and the
-- status: a successful run passes 'MessageSuccess' and a handled failure
-- passes 'MessageError'.
toolMessageResult :: BaseTool -> Text -> Value -> Maybe Value -> MessageStatus -> ToolResult
toolMessageResult tool callId content artifact status =
  ToolResultMessage
    ToolMessage
      { toolMessageCallId = callId
      , toolMessageName = baseToolName tool
      , toolMessageContent = normalizeContent content
      , toolMessageArtifact = artifact
      , toolMessageStatus = status
      }

-- | Apply the tool error policy to an exception raised by a run.
--
-- Only a failure of the tool-exception kind is handled. A 'ToolErrorRaise'
-- setting re-raises the exception, 'ToolErrorMessage' uses its message or the
-- fixed execution-error text, 'ToolErrorText' uses the given text and
-- 'ToolErrorHandler' uses the handler's result. The handled content becomes a
-- value, or an error 'ToolMessage' when the run carries a tool-call
-- identifier.
--
-- Every exception that is not a tool exception is re-raised exactly as it was
-- caught, whatever 'baseToolHandleToolError' says: a value error does not
-- become content and a handler is never consulted for it.
applyToolError :: BaseTool -> ToolRun -> SomeException -> IO ToolResult
applyToolError tool run exception =
  case asToolException exception of
    Just toolException -> do
      content <- toolErrorContent (baseToolHandleToolError tool) toolException
      pure (handledErrorResult tool run content)
    Nothing -> throwIO exception

-- | The tool exception an exception carries, when it carries one.
--
-- A bare 'ToolException' is a tool exception, and so is the
-- 'ToolFailureException' wrapper. The other 'ToolFailure' constructors, and
-- every exception outside that type, are not.
asToolException :: SomeException -> Maybe ToolException
asToolException exception =
  case fromException exception of
    Just failure ->
      case failure of
        ToolFailureException toolException -> Just toolException
        _ -> Nothing
    Nothing -> fromException exception

-- | Apply the run error policies to an exception raised by 'runTool'.
--
-- A validation failure raised while the arguments are checked is subject to
-- 'baseToolHandleValidationError'; every other exception is handed to
-- 'applyToolError', which handles only a tool exception and re-raises every
-- other exception.
applyRunError :: BaseTool -> ToolRun -> SomeException -> IO ToolResult
applyRunError tool run exception =
  case asValidationFailure exception of
    Just message -> applyValidationError tool run message
    Nothing -> applyToolError tool run exception

-- | The validation message an exception carries, when it is a validation
-- failure.
--
-- The validation arm of 'ToolFailure' is the only validation failure; the
-- exception and value arms, and every exception outside the type, are not.
asValidationFailure :: SomeException -> Maybe Text
asValidationFailure exception =
  case fromException exception of
    Just failure ->
      case failure of
        ToolFailureValidation message -> Just message
        _ -> Nothing
    Nothing -> Nothing

-- | Apply the validation error policy to a message raised while checking the
-- arguments.
--
-- 'ValidationErrorRaise' re-raises the validation failure,
-- 'ValidationErrorDefault' uses the fixed validation-error text,
-- 'ValidationErrorText' uses the given text and 'ValidationErrorHandler' uses
-- the handler's result. A handled validation error marks the run as an error:
-- it becomes an error 'ToolMessage' when the run carries a tool-call
-- identifier.
applyValidationError :: BaseTool -> ToolRun -> Text -> IO ToolResult
applyValidationError tool run message = do
  content <- validationErrorContent (baseToolHandleValidationError tool) message
  pure (handledErrorResult tool run content)

-- | The content of a handled validation error.
--
-- An unhandled setting keeps the failure, while the three handled settings
-- produce their content. A handled error with a full tool call is wrapped by
-- 'handledErrorResult'.
validationErrorContent :: ValidationErrorHandler -> Text -> IO Value
validationErrorContent handler message =
  case handler of
    ValidationErrorRaise -> throwIO (ToolFailureValidation message)
    ValidationErrorDefault -> pure (String defaultValidationError)
    ValidationErrorText text -> pure (String text)
    ValidationErrorHandler runHandler -> runHandler message

-- | The fixed content of a handled validation error.
defaultValidationError :: Text
defaultValidationError = "Tool input validation error"

-- | The content of a handled tool exception.
--
-- An unhandled setting keeps the failure, while the three handled settings
-- produce their content. A handled error with a full tool call is wrapped by
-- 'handledErrorResult'.
toolErrorContent :: ToolErrorHandler -> ToolException -> IO Value
toolErrorContent handler exception =
  case handler of
    ToolErrorRaise -> throwIO (ToolFailureException exception)
    ToolErrorMessage ->
      pure
        ( String
            (fromMaybe defaultToolExecutionError (toolExceptionMessage exception))
        )
    ToolErrorText text -> pure (String text)
    ToolErrorHandler runHandler -> runHandler exception

-- | The fixed content of a handled tool exception without a message.
defaultToolExecutionError :: Text
defaultToolExecutionError = "Tool execution error"

-- | The result of a handled tool error.
--
-- A run with a tool-call identifier returns an error 'ToolMessage' carrying the
-- identifier, the tool name and the normalized handled content. A run without
-- one returns the handled content as a value.
handledErrorResult :: BaseTool -> ToolRun -> Value -> ToolResult
handledErrorResult tool run content =
  case toolRunCallId run of
    Nothing -> ToolResultValue content
    Just callId ->
      errorToolMessage tool callId content

-- | Split the value a call produced according to the response format.
--
-- In the 'Content' format the value is the message content and there is no
-- artifact. In the 'ContentAndArtifact' format the value must be a two-element
-- JSON array, the pair of the content and the artifact. Any other value is a
-- value failure naming the expected two-tuple and the type that was returned.
formatOutput :: ResponseFormat -> Value -> Either Text (Value, Maybe Value)
formatOutput format value =
  case format of
    Content -> Right (value, Nothing)
    ContentAndArtifact ->
      case value of
        Array elements ->
          case toList elements of
            [content, artifact] -> Right (content, Just artifact)
            _ -> Left (pairFailure value)
        _ -> Left (pairFailure value)

-- | The value error of a result that is not a content-and-artifact pair.
--
-- The message names the expected two-tuple and the JSON type that was
-- returned, so a caller knows both what the tool should have produced and what
-- it produced instead.
pairFailure :: Value -> Text
pairFailure value =
  "Since response_format='content_and_artifact' a two-tuple of the message "
    <> "content and raw tool output is expected. Instead, generated response "
    <> "is of type: "
    <> valueTypeName value
    <> "."

-- | The JSON type name of a value, used in the pair failure.
valueTypeName :: Value -> Text
valueTypeName value =
  case value of
    Object _ -> "object"
    Array _ -> "array"
    String _ -> "string"
    Number _ -> "number"
    Bool _ -> "boolean"
    Null -> "null"

-- | Turn a tool result into message content.
--
-- A text passes through unchanged. A list or tuple whose every element is text
-- or a structured block of a known type passes through as it is, with a tuple
-- already materialized as a list. Any other value becomes its JSON text.
--
-- This function receives the content of a plain result only: a tool-output
-- value the call produced -- a 'ToolResultMessage' or a non-empty
-- 'ToolResultMessages' list -- is returned unchanged by 'finalizeResult'
-- before any content is normalized.
normalizeContent :: Value -> Value
normalizeContent value =
  case value of
    String _ -> value
    Array elements
      | all isMessageContentBlock (toList elements) -> value
    _ -> String (jsonText value)

-- | Whether a value is a message content block a tool message accepts.
--
-- Text is always a content block. A structured block is an object whose @type@
-- names one of the known tool-message block types; any other value is not a
-- content block.
isMessageContentBlock :: Value -> Bool
isMessageContentBlock = \case
  String _ -> True
  Object object ->
    case KeyMap.lookup "type" object of
      Just (String typeName) -> typeName `elem` toolMessageBlockTypes
      _ -> False
  _ -> False

-- | The block types a tool message accepts, following the Python port.
toolMessageBlockTypes :: [Text]
toolMessageBlockTypes =
  [ "text"
  , "image_url"
  , "image"
  , "json"
  , "search_result"
  , "custom_tool_call_output"
  , "document"
  , "file"
  ]

-- | The JSON text of a value, one line with a space after each separator.
--
-- This matches the formatting of Python's @json.dumps@, which the Python
-- fallback uses: the members of an object and the elements of an array are
-- separated by @\", \"@ and a key is followed by @\": \"@.
jsonText :: Value -> Text
jsonText = \case
  Object object ->
    "{"
      <> Text.intercalate
        ", "
        [ jsonString (Key.toText key) <> ": " <> jsonText value
        | (key, value) <- KeyMap.toList object
        ]
      <> "}"
  Array values ->
    "[" <> Text.intercalate ", " (map jsonText (toList values)) <> "]"
  value -> decodeUtf8 (LazyBytes.toStrict (encode value))

-- | A JSON string literal for the given text.
jsonString :: Text -> Text
jsonString text = decodeUtf8 (LazyBytes.toStrict (encode text))

-- | Enforce the single-argument rule of a simple tool.
--
-- A simple tool accepts exactly one argument; any other argument count raises
-- a 'ToolException' that names the tool and its arguments.
enforceSingleInput :: BaseTool -> Value -> IO ()
enforceSingleInput tool arguments
  | not (isSingleInputTool tool) = pure ()
  | argumentCount arguments == 1 = pure ()
  | otherwise =
      throwIO
        ( ToolFailureException
            ( ToolException
                ( Just
                    ( "Too many arguments to single-input tool "
                        <> baseToolName tool
                        <> ". Consider using StructuredTool instead. Args: "
                        <> argumentsJson arguments
                    )
                )
            )
        )

-- | Whether a tool is the simple single-input kind.
--
-- A simple tool is built without a caller schema and exposes the single
-- default argument @tool_input@. A declared tool is simple when its only
-- model-visible argument is that default; a ready-made JSON schema is simple
-- when its only property is the default.
isSingleInputTool :: BaseTool -> Bool
isSingleInputTool tool =
  case baseToolArgsSchema tool of
    ArgsJson value -> propertyNames value == ["tool_input"]
    ArgsDeclared _ _ args ->
      map argSpecName (modelVisibleArgs (schemaArgs args))
        == ["tool_input"]

-- | The number of arguments in an argument object, or one for a non-object.
argumentCount :: Value -> Int
argumentCount (Object fields) = KeyMap.size fields
argumentCount _ = 1

-- | The JSON text of a tool's arguments, used in the single-input failure.
argumentsJson :: Value -> Text
argumentsJson = decodeUtf8 . LazyBytes.toStrict . encode

-- | The property names of a ready-made JSON object schema.
propertyNames :: Value -> [Text]
propertyNames (Object schema) =
  case KeyMap.lookup "properties" schema of
    Just (Object properties) -> map Key.toText (KeyMap.keys properties)
    _ -> []
propertyNames _ = []

-- | The arguments that are part of the schema a model sees.
--
-- An injected argument is declared on the tool but supplied by the caller, so
-- it is removed from the tool-call schema and from argument validation. The
-- callback arguments are removed earlier by 'schemaArgs' whatever their
-- declaration says.
modelVisibleArgs :: [ArgSpec] -> [ArgSpec]
modelVisibleArgs = filter isModelVisible

-- | Whether an argument is part of the schema a model sees.
--
-- An injected argument is declared on the tool but supplied by the caller, so
-- the model never sees it. The callback arguments are removed by 'argsSchema'
-- whatever their declaration says.
isModelVisible :: ArgSpec -> Bool
isModelVisible arg =
  case argSpecInjected arg of
    Nothing -> True
    Just _ -> False

-- | Whether an argument is one of the callback arguments that never reach a
-- schema.
isCallbackArg :: Text -> Bool
isCallbackArg name = name == "run_manager" || name == "callbacks"

-- | The declared arguments that may reach a schema.
--
-- This is the single filter for the callback arguments: every declared schema
-- drops @run_manager@ and @callbacks@ here, whether or not they are required.
schemaArgs :: [ArgSpec] -> [ArgSpec]
schemaArgs = filter (not . isCallbackArg . argSpecName)

-- | The @properties@ object of a declared argument list.
--
-- The callback arguments @run_manager@ and @callbacks@ never appear. An
-- injected argument is listed like any other; callers hide it with
-- 'toolCallSchema'.
declaredProperties :: [ArgSpec] -> Value
declaredProperties args =
  Object
    ( KeyMap.fromList
        [ (fromText (argSpecName arg), argSpecSchema arg)
        | arg <- schemaArgs args
        ]
    )

-- | The JSON schema of one declared argument.
argSpecSchema :: ArgSpec -> Value
argSpecSchema arg =
  Object
    ( KeyMap.fromList
        ( [ ("title", String (argTitle (argSpecName arg)))
          , ("type", String (argSpecType arg))
          ]
            <> maybe
              []
              (\description -> [("description", String description)])
              (argSpecDescription arg)
        )
    )

-- | The title Pydantic derives from an argument name.
argTitle :: Text -> Text
argTitle =
  Text.intercalate " "
    . map capitalize
    . Text.splitOn "_"
  where
    capitalize text =
      case Text.uncons text of
        Nothing -> Text.empty
        Just (first, rest) -> Text.cons (toUpper first) rest

-- | The JSON object schema of a declared argument list.
--
-- The schema carries a @title@ and a @description@ when they are given, a
-- @type@ of @object@, a @properties@ object with one entry per declared
-- argument and a @required@ list with the names of the required arguments. The
-- callback arguments @run_manager@ and @callbacks@ are left out of both the
-- properties and the required list.
argsSchema :: Maybe Text -> Maybe Text -> [ArgSpec] -> Value
argsSchema title description args =
  Object
    ( KeyMap.fromList
        ( [ ("type", String "object")
          , ("properties", declaredProperties args)
          ]
            <> requiredEntry
            <> maybe [] (\value -> [("title", String value)]) title
            <> maybe [] (\value -> [("description", String value)]) description
        )
    )
  where
    requiredEntry =
      case [argSpecName arg | arg <- schemaArgs args, argSpecRequired arg] of
        [] -> []
        names -> [("required", toJSON names)]

-- | The @properties@ member of a JSON schema object.
schemaProperties :: Value -> Value
schemaProperties (Object object) =
  fromMaybe (Object KeyMap.empty) (KeyMap.lookup "properties" object)
schemaProperties _ = Object KeyMap.empty
