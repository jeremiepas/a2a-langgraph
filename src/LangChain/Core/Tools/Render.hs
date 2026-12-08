-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | Render tools as text for a prompt.
--
-- This module ports @libs/core/langchain_core/tools/render.py@. A caller shows
-- a model what tools it may use by listing them in the prompt. The simple form
-- is one @\<name\> - \<description\>@ line per tool; the form with arguments
-- appends the tool's @properties@ object as an inline JSON value.
module LangChain.Core.Tools.Render
  ( ToolsRenderer
  , renderTextDescription
  , renderTextDescriptionAndArgs
  ) where

import Data.Aeson (Value (..), encode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LazyBytes
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import LangChain.Core.Tools.Base (BaseTool (..), toolArgs)

-- | The type of a function that renders a list of tools as text.
--
-- This is the Python @ToolsRenderer@: a caller may swap the simple renderer
-- for the one that also shows the arguments.
type ToolsRenderer = [BaseTool] -> Text

-- | Render the name and description of each tool, one per line.
--
-- The output is @\<name\> - \<description\>@ for every tool, joined by a
-- newline. The Python source also prints the callable's signature when the
-- tool has a plain function; the Haskell tool carries no such signature.
renderTextDescription :: [BaseTool] -> Text
renderTextDescription =
  Text.intercalate "\n" . map renderNameAndDescription

-- | Render the name, description and argument schema of each tool, one per
-- line.
--
-- Each line is @\<name\> - \<description\>, args: \<properties\>@, where the
-- properties are the @properties@ object of the tool's full argument schema,
-- rendered as inline JSON.
renderTextDescriptionAndArgs :: [BaseTool] -> Text
renderTextDescriptionAndArgs =
  Text.intercalate "\n"
    . map
      ( \tool ->
          renderNameAndDescription tool
            <> ", args: "
            <> renderJson (toolArgs tool)
      )

-- | The @\<name\> - \<description\>@ part of a tool's line.
renderNameAndDescription :: BaseTool -> Text
renderNameAndDescription tool =
  baseToolName tool <> " - " <> baseToolDescription tool

-- | Render a JSON value inline, with a space after each colon and comma.
--
-- Aeson's compact encoding leaves no space around the separators, while the
-- Python @str@ of the schema separates them; this renderer keeps the schema on
-- one line and readable.
renderJson :: Value -> Text
renderJson = \case
  Object object ->
    "{"
      <> Text.intercalate
        ", "
        [ renderJson (String (Key.toText key)) <> ": " <> renderJson value
        | (key, value) <- KeyMap.toList object
        ]
      <> "}"
  Array values ->
    "[" <> Text.intercalate ", " (map renderJson (toList values)) <> "]"
  value -> decodeUtf8 (LazyBytes.toStrict (encode value))
