-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | Build a tool from a callable, a name and a description.
--
-- This module ports @libs/core/langchain_core/tools/convert.py@, the Python
-- @tool@ decorator, and the @from_function@ constructors of
-- @libs/core/langchain_core/tools/simple.py@ and
-- @libs/core/langchain_core/tools/structured.py@. A Haskell callable carries
-- neither a name nor a docstring, so the caller gives both explicitly. The
-- description precedence is the explicit description, then the description
-- carried by the argument schema; a build with neither fails with a
-- 'ToolBuildError'.
--
-- The builder produces a declared structured tool when the caller gives
-- declared arguments or an explicit schema, a simple single-input tool when
-- schema inference is disabled and no explicit schema is given, and keeps an
-- explicit schema as it is.
module LangChain.Core.Tools.Convert
  ( ToolOptions (..)
  , ToolBuildError (..)
  , defaultToolOptions
  , tool
  , toolWith
  ) where

import Control.Exception (Exception, displayException, throw)
import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Tools.Base
  ( ArgSpec
  , ArgsSchema (..)
  , BaseTool (..)
  , ResponseFormat (..)
  , ToolErrorHandler (..)
  , ToolResult (..)
  , ValidationErrorHandler (..)
  )
import LangChain.Core.Tools.Simple (simpleBase, simpleTool)
import LangChain.Core.Tools.Structured (structuredBase, structuredTool)

-- | The options of 'toolWith'.
--
-- The name is always explicit: a Haskell callable has no run-time name. The
-- description is optional, because it can also come from the argument schema.
-- An explicit schema wins over the declared arguments; when schema inference is
-- disabled and no explicit schema is given, the builder produces a simple tool.
-- The remaining fields carry the tool's return-direct flag, response format
-- and provider extras.
data ToolOptions = ToolOptions
  { optionName :: !Text
  -- ^ The name of the tool.
  , optionDescription :: !(Maybe Text)
  -- ^ The explicit description of the tool, when one is given.
  , optionArgs :: ![ArgSpec]
  -- ^ The declared arguments used when the schema is inferred.
  , optionSchema :: !(Maybe ArgsSchema)
  -- ^ The explicit argument schema, which wins over inference.
  , optionInferSchema :: !Bool
  -- ^ Whether a structured schema is inferred from 'optionArgs'.
  , optionReturnDirect :: !Bool
  -- ^ Whether the tool's result ends the agent loop.
  , optionResponseFormat :: !ResponseFormat
  -- ^ The response format of the tool.
  , optionExtras :: !(Maybe Value)
  -- ^ Optional provider extras kept with the tool.
  }
  deriving stock (Eq, Show)

-- | The failure of a build without a description.
--
-- A build needs either an explicit description or one carried by the argument
-- schema. This failure is raised as a value error, as the Python constructor
-- raises a @ValueError@.
newtype ToolBuildError = ToolBuildError
  { toolBuildErrorMessage :: Text
  -- ^ The text of the failure.
  }
  deriving stock (Eq, Show)

-- | A build failure can abort a construction.
instance Exception ToolBuildError where
  displayException = Text.unpack . toolBuildErrorMessage

-- | The options of a tool with the Python defaults.
--
-- The name is required, the description and the explicit schema are absent, no
-- arguments are declared, schema inference is enabled, the response format is
-- 'Content' and the tool is not return-direct and has no provider extras.
defaultToolOptions :: Text -> ToolOptions
defaultToolOptions name =
  ToolOptions
    { optionName = name
    , optionDescription = Nothing
    , optionArgs = []
    , optionSchema = Nothing
    , optionInferSchema = True
    , optionReturnDirect = False
    , optionResponseFormat = Content
    , optionExtras = Nothing
    }

-- | Return a tool unchanged.
--
-- The Python decorator returns the tool it built. A Haskell caller already
-- holds the 'BaseTool', so this function is the identity and exists so the
-- decorator's result has a name.
tool :: BaseTool -> BaseTool
tool = id

-- | Build a tool from the options and a callable.
--
-- The description is the explicit one, then the description of the argument
-- schema; a build with neither raises a 'ToolBuildError'. An explicit schema
-- is kept as it is and wins over schema inference. Without one, inference
-- enabled builds a structured tool from the declared arguments and inference
-- disabled builds a simple tool whose call accepts a single argument. The
-- callable of a simple tool receives the single argument as a JSON string; the
-- callable of a structured tool receives the validated argument object.
toolWith :: ToolOptions -> (Value -> IO Value) -> BaseTool
toolWith options run =
  applyOptions options base
  where
    name = optionName options
    description = resolveDescription (optionDescription options) schema
    schema = schemaForOptions options
    base =
      case optionSchema options of
        Just explicitSchema ->
          structuredToolWithSchema name description explicitSchema run
        Nothing
          | optionInferSchema options ->
              structuredBase
                (structuredTool name (Just description) (optionArgs options) run)
          | otherwise ->
              simpleBase
                (simpleTool name description (\text -> run (String text)))

-- | Resolve the tool description, failing when it is absent.
--
-- The explicit description wins. Without one, the schema description is used.
-- A build with neither fails with a 'ToolBuildError' naming the required
-- description.
resolveDescription :: Maybe Text -> ArgsSchema -> Text
resolveDescription explicit schema =
  case explicit of
    Just description -> description
    Nothing ->
      case schemaDescription schema of
        Just description -> description
        Nothing -> throw (ToolBuildError descriptionRequiredError)

-- | The fixed failure text of a build without a description.
descriptionRequiredError :: Text
descriptionRequiredError = "A description is required."

-- | The argument schema an option set resolves its description from.
--
-- An explicit schema contributes its own description. Without one, the
-- declared arguments form a schema with no description of its own, so only the
-- explicit description is available.
schemaForOptions :: ToolOptions -> ArgsSchema
schemaForOptions options =
  case optionSchema options of
    Just schema -> schema
    Nothing ->
      ArgsDeclared
        { argsDeclaredTitle = Nothing
        , argsDeclaredDescription = Nothing
        , argsDeclaredArgs = optionArgs options
        }

-- | The description carried by an argument schema, when it has one.
schemaDescription :: ArgsSchema -> Maybe Text
schemaDescription = \case
  ArgsJson value ->
    case value of
      Object object ->
        case KeyMap.lookup "description" object of
          Just (String description) -> Just description
          _ -> Nothing
      _ -> Nothing
  ArgsDeclared _ description _ -> description

-- | Build a structured tool from an explicit argument schema.
--
-- The schema is used as it is, following the Python explicit-schema path. It
-- keeps its own references, required list and description; the resolved tool
-- description becomes the tool's description, and the same Python defaults
-- and re-raising error policies as 'LangChain.Core.Tools.Structured' apply.
structuredToolWithSchema
  :: Text
  -> Text
  -> ArgsSchema
  -> (Value -> IO Value)
  -> BaseTool
structuredToolWithSchema name description argsSchema run =
  BaseTool
    { baseToolName = name
    , baseToolDescription = description
    , baseToolArgsSchema = argsSchema
    , baseToolReturnDirect = False
    , baseToolResponseFormat = Content
    , baseToolExtras = Nothing
    , baseToolHandleToolError = ToolErrorRaise
    , baseToolHandleValidationError = ValidationErrorRaise
    , baseToolRun = \_ arguments -> ToolResultValue <$> run arguments
    }

-- | Apply the options that are independent of the tool kind.
--
-- The return-direct flag, the response format and the provider extras replace
-- the defaults of the simple or structured constructor.
applyOptions :: ToolOptions -> BaseTool -> BaseTool
applyOptions options base =
  base
    { baseToolReturnDirect = optionReturnDirect options
    , baseToolResponseFormat = optionResponseFormat options
    , baseToolExtras = optionExtras options
    }
