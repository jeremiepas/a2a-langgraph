-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The umbrella of the tool layer.
--
-- A caller imports this module instead of the individual tool modules, as
-- Python's @tools/__init__.py@ does. It re-exports the tool contract of
-- "LangChain.Core.Tools.Base": the 'BaseTool' record, its argument schema
-- declarations, its response formats, its failures and its error policies.
--
-- The constructors, the conversion functions and the renderers of the later
-- modules join this export list as those modules arrive.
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
