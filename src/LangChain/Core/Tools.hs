-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The umbrella of the tool layer.
--
-- This module ports @libs/core/langchain_core/tools/__init__.py@. A caller
-- imports this module instead of the individual tool modules, as the Python
-- umbrella does. It re-exports the tool contract of "LangChain.Core.Tools.Base"
-- and the renderers of "LangChain.Core.Tools.Render": the 'BaseTool' record,
-- its argument schema declarations, its response formats, its failures, its
-- error policies and the two text renderers.
--
-- The concrete constructors and the OpenAI conversion live in the sibling
-- modules "LangChain.Core.Tools.Simple", "LangChain.Core.Tools.Structured",
-- "LangChain.Core.Tools.Convert" and "LangChain.Core.Utils.FunctionCalling";
-- this umbrella re-exports the base contract and the renderers.
module LangChain.Core.Tools
  ( -- * The tool record
    BaseTool (..)
  , toolArgs
  , toolCallSchema
    -- * Argument schema
  , ArgSpec (..)
  , ArgsSchema (..)
  , InjectedArg (..)
    -- * Response formats
  , ResponseFormat (..)
    -- * Failures
  , ToolException (..)
  , ToolFailure (..)
    -- * Error policies
  , ToolErrorHandler (..)
  , ValidationErrorHandler (..)
    -- * Run context
  , ToolRun (..)
    -- * Rendering
  , ToolsRenderer
  , renderTextDescription
  , renderTextDescriptionAndArgs
  ) where

import LangChain.Core.Tools.Base
import LangChain.Core.Tools.Render
