-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The structured tool.
--
-- This module ports @libs/core/langchain_core/tools/structured.py@. A
-- structured tool follows the Python @StructuredTool@. It carries an explicit
-- list of argument declarations rather than the single argument of a simple
-- tool, so its call accepts any number of named arguments. The 'BaseTool' it
-- wraps keeps the rest of the tool contract: the run validates the arguments
-- against the declared schema and applies the response formats and the error
-- policies of "LangChain.Core.Tools.Base".
module LangChain.Core.Tools.Structured
  ( StructuredTool (..)
  , structuredTool
  , structuredToolFromFunction
  ) where

import Data.Aeson (Value)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangChain.Core.Tools.Base
  ( ArgSpec
  , ArgsSchema (..)
  , BaseTool (..)
  , ResponseFormat (..)
  , ToolErrorHandler (..)
  , ToolResult (..)
  , ValidationErrorHandler (..)
  )

-- | A tool built around a callable of named arguments.
--
-- 'structuredBase' is the 'BaseTool' the rest of the library invokes, converts
-- and renders; 'structuredFunc' is the callable the tool wraps. The callable
-- receives the validated argument object and returns the value the tool
-- produced.
data StructuredTool = StructuredTool
  { structuredBase :: !BaseTool
  -- ^ The tool contract around the callable.
  , structuredFunc :: Value -> IO Value
  -- ^ The named-argument callable of the tool.
  }

-- | Build a structured tool from an explicit description, argument list and
-- callable.
--
-- The tool declares the given arguments as 'ArgsDeclared': the schema takes
-- the tool name as its title and the description as its own, and each declared
-- argument keeps its JSON type, required flag and optional description. The
-- callable is returned in 'structuredFunc' and is also called by 'baseToolRun'.
-- The tool keeps the Python defaults: the content response format, no
-- return-direct flag, no provider extras and the re-raising error policies.
structuredTool
  :: Text
  -> Maybe Text
  -> [ArgSpec]
  -> (Value -> IO Value)
  -> StructuredTool
structuredTool name description args func =
  StructuredTool
    { structuredBase =
        BaseTool
          { baseToolName = name
          , baseToolDescription = fromMaybe "" description
          , baseToolArgsSchema =
              ArgsDeclared
                { argsDeclaredTitle = Just name
                , argsDeclaredDescription = description
                , argsDeclaredArgs = args
                }
          , baseToolReturnDirect = False
          , baseToolResponseFormat = Content
          , baseToolExtras = Nothing
          , baseToolHandleToolError = ToolErrorRaise
          , baseToolHandleValidationError = ValidationErrorRaise
          , baseToolRun = \_ arguments -> ToolResultValue <$> func arguments
          }
    , structuredFunc = func
    }

-- | Build a structured tool from a function with an optional description.
--
-- This is the Python @StructuredTool.from_function@ path with an explicit
-- argument list: the callable is wrapped like 'structuredTool'. The explicit
-- description is used when it is given; without one the description is empty,
-- and a caller that needs a description builds the tool through
-- "LangChain.Core.Tools.Convert".
structuredToolFromFunction
  :: Text
  -> Maybe Text
  -> [ArgSpec]
  -> (Value -> IO Value)
  -> StructuredTool
structuredToolFromFunction name description args func =
  structuredTool name description args func
