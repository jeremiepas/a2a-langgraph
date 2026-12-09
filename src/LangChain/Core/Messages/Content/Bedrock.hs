-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core https://github.com/langchain-ai/langchain, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The AWS Bedrock content-block translator.
--
-- A whole message applies the Anthropic translation and then adds the tool
-- calls of the message whose identifier is not already the identifier of a
-- tool-call block; a model whose name is not a Claude model declines the
-- message, so the caller falls back to its own best-effort parse. A chunk
-- answers the empty list when its content, its additional arguments and its
-- tool calls are all empty, and otherwise answers the Anthropic chunk
-- translation, which already appends the isolated tool-call fragments of a
-- chunk whose content is empty and which is not the last of its stream. Every
-- translation is a pure function of the view, so the source content is never
-- changed.
module LangChain.Core.Messages.Content.Bedrock
  ( bedrockTranslator
  ) where

import Data.Aeson (Value (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , ServerToolCallChunkContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ToolCallChunkContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.Anthropic (anthropicTranslator)
import LangChain.Core.Messages.Content.Translate
  ( MessageView (..)
  , Translator (..)
  , toolCallArgs
  , toolCallId
  , toolCallIndexOf
  , toolCallName
  )

-- | The translator of the AWS Bedrock provider.
--
-- A whole message reuses the Anthropic translation and appends the tool calls
-- that live outside the content; a chunk answers the empty list for the fully
-- empty chunk and otherwise reuses the Anthropic chunk translation.
bedrockTranslator :: Translator
bedrockTranslator = Translator
  { translateMessage = bedrockMessage
  , translateChunk = bedrockChunk
  }

-- | Translate a whole Bedrock message into its standard blocks.
--
-- A message whose response metadata names a model that is not a Claude model
-- answers 'Nothing', so the caller falls back to its own best-effort parse. A
-- Claude message answers the Anthropic blocks and appends one tool-call block
-- per message tool call whose identifier no built block already carries.
bedrockMessage :: MessageView -> Maybe [ContentBlock]
bedrockMessage view
  | not (isClaudeModel view) = Nothing
  | otherwise =
      Just
        ( anthBlocks
            <> outerToolCallBlocks view (builtToolCallIds anthBlocks)
        )
  where
    anthBlocks = fromMaybe [] (translateMessage anthropicTranslator view)

-- | Whether the model name of the response metadata names a Claude model.
--
-- The model name is the first of the @model_name@, @model_id@ and @model@
-- members the metadata carries, read case-insensitively like the Python
-- translation; a metadata without any of them is not a Claude model.
isClaudeModel :: MessageView -> Bool
isClaudeModel view = maybe False (Text.isInfixOf "claude" . Text.toLower) modelName
  where
    metadata = viewResponseMetadata view
    modelName =
      case [value | key <- keys, Just value <- [Map.lookup key metadata]] of
        (String name : _) -> Just name
        _ -> Nothing
    keys = ["model_name", "model_id", "model" :: Text]

-- | The Anthropic translation of a whole message.
anthropicBlocks :: MessageView -> [ContentBlock]
anthropicBlocks view = fromMaybe [] (translateMessage anthropicTranslator view)

-- | The identifiers of the tool-call-like blocks of a block list.
builtToolCallIds :: [ContentBlock] -> [Text]
builtToolCallIds = mapMaybe blockToolCallId

-- | The identifier of a tool-call-like block, or 'Nothing' for the rest.
blockToolCallId :: ContentBlock -> Maybe Text
blockToolCallId (ToolCallBlock block) = toolCallBlockId block
blockToolCallId (ServerToolCallBlock block) = Just (serverToolCallBlockId block)
blockToolCallId (ToolCallChunkBlock block) = toolCallChunkBlockId block
blockToolCallId (ServerToolCallChunkBlock block) = serverToolCallChunkBlockId block
blockToolCallId _ = Nothing

-- | The tool-call blocks of the message tool calls that are not already the
-- identifier of a built tool-call block.
outerToolCallBlocks :: MessageView -> [Text] -> [ContentBlock]
outerToolCallBlocks view builtIds =
  [ toolCallBlock call
  | call <- viewToolCalls view
  , Just callId <- [toolCallId call]
  , callId `notElem` builtIds
  ]

-- | Build one tool-call block from its Python dictionary.
toolCallBlock :: Value -> ContentBlock
toolCallBlock call =
  ToolCallBlock
    ToolCallContentBlock
      { toolCallBlockId = toolCallId call
      , toolCallBlockName = fromMaybe "" (toolCallName call)
      , toolCallBlockArgs = toolCallArgs call
      , toolCallBlockIndex = toolCallIndexOf call
      , toolCallBlockExtras = Map.empty
      , toolCallBlockUnknownFields = Map.empty
      }

-- | Translate the content of a Bedrock chunk.
--
-- A chunk whose content is the empty text, whose additional arguments are
-- empty and which carries no tool calls answers the empty list, because
-- Bedrock emits several chunks that only hold response metadata. Any other
-- chunk answers the Anthropic chunk translation, which appends the tool-call
-- fragments of a chunk whose content is empty and which is not the last of
-- its stream.
bedrockChunk :: MessageView -> Maybe [ContentBlock]
bedrockChunk view
  | isEmptyChunk view = Just []
  | otherwise = translateChunk anthropicTranslator view

-- | Whether a chunk carries no content, no additional arguments and no tool
-- calls.
--
-- Only an empty text content counts as empty, which is how the Python
-- translation compares the content with the empty string.
isEmptyChunk :: MessageView -> Bool
isEmptyChunk view = isEmptyContent (viewContent view)
  where
    isEmptyContent (String text) =
      Text.null text
        && Map.null (viewAdditionalKwargs view)
        && null (viewToolCalls view)
    isEmptyContent _ = False
