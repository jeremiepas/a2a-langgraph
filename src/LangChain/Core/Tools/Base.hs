-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The tool contract: a name, a description, an argument schema and a call.
--
-- A tool follows the Python @BaseTool@. It carries the model-visible
-- description, an argument schema that is either a ready-made JSON object or a
-- declaration, a return-direct flag, one of the two response formats, optional
-- provider extras and the call that runs it.
--
-- The full argument schema and the tool-call schema differ: the model sees the
-- tool-call schema, which leaves out every injected argument, while the tool
-- itself still knows the injected argument's name and type. The callback
-- arguments @run_manager@ and @callbacks@ never reach either schema.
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
  , invokeTool
  ) where

import Control.Exception (Exception, displayException)
import Data.Aeson (ToJSON (toJSON), Value (..))
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (toUpper)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text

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
-- invoked with one, and the values of the injected arguments the caller owns.
-- A tool declared with 'InjectedToolCallId' reads the identifier from here;
-- every other injected argument is read from 'toolRunInjectedArgs'.
data ToolRun = ToolRun
  { toolRunCallId :: !(Maybe Text)
  -- ^ The identifier of the tool call, when the tool was invoked with one.
  , toolRunInjectedArgs :: !(Map Text Value)
  -- ^ The values of the injected arguments the caller supplies.
  }
  deriving stock (Eq, Show)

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
-- invoked with a tool call returns a 'ToolMessage'.
data ToolResult
  = -- | The value the tool produced.
    ToolResultValue !Value
  | -- | The tool message built from a tool call.
    ToolResultMessage !ToolMessage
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
  , baseToolRun :: !(ToolRun -> Value -> IO Value)
  -- ^ Run the tool over its arguments.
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
        (filter isModelVisible args)

-- | Run a tool over a text, an argument object or a tool call.
--
-- A text is passed to the call as a JSON string and an argument object is
-- passed as it is; both return the value the call produced. A full tool call
-- supplies its arguments to the call and its identifier to the 'ToolRun'
-- context, and produces a 'ToolMessage' carrying the call identifier, the tool
-- name, the result and a success status.
invokeTool :: BaseTool -> ToolInput -> ToolRun -> IO ToolResult
invokeTool tool input run =
  case input of
    ToolInputText text ->
      ToolResultValue <$> baseToolRun tool run (String text)
    ToolInputArgs arguments ->
      ToolResultValue <$> baseToolRun tool run arguments
    ToolInputCall call -> do
      value <-
        baseToolRun
          tool
          run {toolRunCallId = toolCallId call}
          (toolCallArgs call)
      pure (callResult call value)
  where
    callResult call value =
      case toolCallId call of
        Nothing -> ToolResultValue value
        Just callId ->
          ToolResultMessage
            ToolMessage
              { toolMessageCallId = callId
              , toolMessageName = baseToolName tool
              , toolMessageContent = value
              , toolMessageArtifact = Nothing
              , toolMessageStatus = MessageSuccess
              }

-- | Whether an argument is part of the schema a model sees.
--
-- An injected argument is declared on the tool but supplied by the caller, so
-- the model never sees it. The callback arguments are removed by 'argsSchema'
-- whatever their declaration says.
isModelVisible :: ArgSpec -> Bool
isModelVisible arg = argSpecInjected arg == Nothing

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
