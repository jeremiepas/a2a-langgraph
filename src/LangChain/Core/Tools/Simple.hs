-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The simple single-input tool.
--
-- This module ports @libs/core/langchain_core/tools/simple.py@. A simple tool
-- follows the Python @Tool@. It carries no caller-supplied argument schema,
-- exposes one string argument named @tool_input@ and wraps a callable of that
-- single text. The 'BaseTool' it wraps runs the callable and keeps the rest of
-- the tool contract: the run still validates the argument against the default
-- schema, enforces the single-input rule and applies the error policies of
-- "LangChain.Core.Tools.Base".
module LangChain.Core.Tools.Simple
  ( SimpleTool (..)
  , simpleTool
  , simpleToolFromFunction
  ) where

import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LazyBytes
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import LangChain.Core.Tools.Base
  ( ArgsSchema (..)
  , BaseTool (..)
  , ResponseFormat (..)
  , ToolErrorHandler (..)
  , ToolResult (..)
  , ValidationErrorHandler (..)
  )

-- | A tool built around a single-argument callable.
--
-- 'simpleBase' is the 'BaseTool' the rest of the library invokes, converts and
-- renders; 'simpleFunc' is the callable the tool wraps. The callable receives
-- the single text argument and returns the value the tool produced.
data SimpleTool = SimpleTool
  { simpleBase :: !BaseTool
  -- ^ The tool contract around the callable.
  , simpleFunc :: Text -> IO Value
  -- ^ The single-argument callable of the tool.
  }

-- | Build a simple tool from an explicit description and a callable.
--
-- The tool exposes the default single string argument @tool_input@, runs the
-- callable over that text and keeps the Python defaults: the content response
-- format, no return-direct flag, no provider extras and the re-raising error
-- policies. The callable is returned in 'simpleFunc' and is also called by
-- 'baseToolRun'.
simpleTool :: Text -> Text -> (Text -> IO Value) -> SimpleTool
simpleTool name description func =
  SimpleTool
    { simpleBase =
        BaseTool
          { baseToolName = name
          , baseToolDescription = description
          , baseToolArgsSchema = defaultToolInputSchema
          , baseToolReturnDirect = False
          , baseToolResponseFormat = Content
          , baseToolExtras = Nothing
          , baseToolHandleToolError = ToolErrorRaise
          , baseToolHandleValidationError = ValidationErrorRaise
          , baseToolRun = \_ arguments ->
              ToolResultValue <$> func (singleInputText arguments)
          }
    , simpleFunc = func
    }

-- | Build a simple tool from a function with an optional description.
--
-- This is the Python @Tool.from_function@ path: the callable is wrapped like
-- 'simpleTool'. The explicit description is used when it is given; without one
-- the description is empty, and a caller that needs a description builds the
-- tool through "LangChain.Core.Tools.Convert".
simpleToolFromFunction :: Text -> Maybe Text -> (Text -> IO Value) -> SimpleTool
simpleToolFromFunction name description func =
  simpleTool name (fromMaybe "" description) func

-- | The default argument schema of a simple tool.
--
-- A simple tool exposes exactly one required string argument named
-- @tool_input@, following the @args@ property of the Python @Tool@. The
-- schema is a ready-made JSON object so that its @properties@ object is the
-- bare @{"tool_input": {"type": "string"}}@ the Python tool reports, without
-- the title a declared argument would add.
defaultToolInputSchema :: ArgsSchema
defaultToolInputSchema =
  ArgsJson
    ( object
        [ "type" .= ("object" :: Text)
        , "properties"
            .= object
              [ "tool_input"
                  .= object ["type" .= ("string" :: Text)]
              ]
        , "required" .= (["tool_input"] :: [Text])
        ]
    )

-- | The single text argument of a run.
--
-- A simple tool receives its argument either as a bare JSON string, when it is
-- invoked from a text, or as the @tool_input@ member of the argument object,
-- when it is invoked from arguments or a tool call. Any other value falls back
-- to its JSON text so the callable always receives a text.
singleInputText :: Value -> Text
singleInputText = \case
  String text -> text
  Object fields ->
    case KeyMap.lookup "tool_input" fields of
      Just (String text) -> text
      _ -> jsonText (Object fields)
  value -> jsonText value

-- | The compact JSON text of a value.
jsonText :: Value -> Text
jsonText = decodeUtf8 . LazyBytes.toStrict . encode
