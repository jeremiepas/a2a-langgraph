-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The typed events and deltas of a chat model call.
--
-- This module ports the event and delta vocabulary of
-- @libs/core/langchain_core/language_models/chat_model_stream.py@ of
-- @langchain-core@ 1.8.6. A call exposes one fixed lifecycle: one message
-- start, a start, its deltas and its finish for every content block, then one
-- message finish. The event and delta sums keep that order and the kind of a
-- delta in the type, so a consumer does not have to inspect a JSON object.
--
-- The content block and usage records below are the small subset the event
-- vocabulary needs. The messages and content-blocks changes supply the full
-- records; this module only names their shape so the events can be built and
-- read before those modules land.
module LangChain.Core.LanguageModels.Stream.Types
  ( StreamEvent (..)
  , BlockIndex (..)
  , ContentBlock (..)
  , TextContentBlock (..)
  , NonStandardContentBlock (..)
  , Annotation (..)
  , Citation (..)
  , NonStandardAnnotation (..)
  , UsageMetadata (..)
  , Delta (..)
  , streamEventIndex
  , streamEventDelta
  ) where

import Data.Aeson (Value)
import Data.Map.Strict (Map)
import Data.Text (Text)
import LangChain.Core.LanguageModels.Stream.Finish (FinishFields)

-- | The progress of one chat model call.
--
-- The five arms are the whole vocabulary of the stream. A message starts
-- once, a content block starts before its deltas and its finish, and the
-- message finishes once. The message finish is the last event: a stream that
-- yields another event after it is malformed.
data StreamEvent
  = MessageStart
      { messageStartId :: !(Maybe Text)
      -- ^ The identifier of the message, when the producer set one.
      , messageStartRole :: !(Maybe Text)
      -- ^ The role of the message, when the producer set one.
      , messageStartMetadata :: !(Map Text Value)
      -- ^ The metadata carried by the message start.
      }
  -- ^ The one message start of the call.
  | ContentBlockStart !BlockIndex !ContentBlock
  -- ^ A content block starts at its wire index.
  | ContentBlockDelta !BlockIndex !Delta
  -- ^ A content block yields one delta at its wire index.
  | ContentBlockFinish !BlockIndex !ContentBlock
  -- ^ A content block finishes at its wire index with its full payload.
  | MessageFinish
      { messageFinishMetadata :: !(Map Text Value)
      -- ^ The response metadata of the call.
      , messageFinishUsage :: !(Maybe UsageMetadata)
      -- ^ The token usage of the call, when the provider reported one.
      , messageFinishFields :: !FinishFields
      -- ^ The finish fields the provider set on the response metadata.
      , messageFinishAdditionalKwargs :: !(Map Text Value)
      -- ^ The additional keyword arguments of the finished message.
      }
  -- ^ The one message finish of the call.
  deriving stock (Eq, Show)

-- | The position of a content block in a stream.
--
-- Python types an index as an integer or a string, and providers such as the
-- Responses API use strings such as @rs_a@. The bridge renumbers every block
-- to a sequential integer in first-seen order; the type keeps both shapes so a
-- provider index can be read without losing the distinction.
data BlockIndex
  = BlockIndexInt !Int
  -- ^ An integer position.
  | BlockIndexText !Text
  -- ^ A text position.
  deriving stock (Eq, Ord, Show)

-- | One content block of a message.
--
-- The content-blocks change extends this sum with the multimodal and tool-call
-- arms. The text and non-standard arms are the ones the event vocabulary needs
-- to build and replay a block.
data ContentBlock
  = TextBlock !TextContentBlock
  -- ^ A text block.
  | NonStandardBlock !NonStandardContentBlock
  -- ^ A block whose type the library does not interpret.
  deriving stock (Eq, Show)

-- | The text of a text block and its optional metadata.
data TextContentBlock = TextContentBlock
  { textBlockText :: !Text
  -- ^ The text of the block.
  , textBlockAnnotations :: ![Annotation]
  -- ^ The citations and non-standard annotations of the block.
  , textBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , textBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , textBlockExtras :: !(Map Text Value)
  -- ^ Provider-specific data carried alongside the text.
  }
  deriving stock (Eq, Show)

-- | A content block whose type the library does not recognise.
data NonStandardContentBlock = NonStandardContentBlock
  { nonStandardBlockValue :: !Value
  -- ^ The whole JSON value of the block.
  , nonStandardBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , nonStandardBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  }
  deriving stock (Eq, Show)

-- | An annotation attached to a text block.
data Annotation
  = CitationAnnotation !Citation
  -- ^ A citation of source material.
  | NonStandardAnnotation !NonStandardAnnotation
  -- ^ An annotation whose type the library does not interpret.
  deriving stock (Eq, Show)

-- | A citation of source material in a text block.
data Citation = Citation
  { citationId :: !(Maybe Text)
  -- ^ The optional identifier of the citation.
  , citationUrl :: !(Maybe Text)
  -- ^ The optional URL of the source.
  , citationTitle :: !(Maybe Text)
  -- ^ The optional title of the source.
  , citationStartIndex :: !(Maybe Int)
  -- ^ The optional start offset of the cited text.
  , citationEndIndex :: !(Maybe Int)
  -- ^ The optional end offset of the cited text.
  , citationCitedText :: !(Maybe Text)
  -- ^ The optional text the citation names.
  , citationExtras :: !(Map Text Value)
  -- ^ Provider-specific data carried alongside the citation.
  }
  deriving stock (Eq, Show)

-- | An annotation whose type the library does not recognise.
data NonStandardAnnotation = NonStandardAnnotationData
  { nonStandardAnnotationId :: !(Maybe Text)
  -- ^ The optional identifier of the annotation.
  , nonStandardAnnotationValue :: !Value
  -- ^ The whole JSON value of the annotation.
  }
  deriving stock (Eq, Show)

-- | The token usage a provider reports on a message finish.
data UsageMetadata = UsageMetadata
  { usageInputTokens :: !Int
  -- ^ The number of input tokens.
  , usageOutputTokens :: !Int
  -- ^ The number of output tokens.
  , usageTotalTokens :: !Int
  -- ^ The total number of tokens.
  , usageInputTokenDetails :: !(Map Text Int)
  -- ^ Provider-specific input token counts.
  , usageOutputTokenDetails :: !(Map Text Int)
  -- ^ Provider-specific output token counts.
  }
  deriving stock (Eq, Show)

-- | The kind of a content block delta.
--
-- Every delta names its block through the index on the enclosing
-- 'ContentBlockDelta' and its own kind through this sum. A text delta carries
-- text, a reasoning delta carries reasoning, and a tool call argument delta
-- carries only the new slice of arguments. A data delta carries the data of a
-- block and contributes neither text nor reasoning.
data Delta
  = TextDelta !Text
  -- ^ A slice of the text of a text block.
  | ReasoningDelta !Text
  -- ^ A slice of the reasoning of a reasoning block.
  | ToolCallArgsDelta !Text
  -- ^ The new slice of the arguments of a tool call block.
  | DataDelta !Value
  -- ^ A data item of a block.
  | BlockSnapshotDelta !(Map Text Value)
  -- ^ A partial snapshot of a block, whose fields are merged into it.
  | LegacyBlockDelta !ContentBlock
  -- ^ The pre-protocol content block delta some providers still send.
  deriving stock (Eq, Show)

-- | The wire index of an event.
--
-- Start, delta and finish events carry the index of their content block. The
-- message start and the message finish carry none.
streamEventIndex :: StreamEvent -> Maybe BlockIndex
streamEventIndex event = case event of
  MessageStart {} -> Nothing
  ContentBlockStart index _ -> Just index
  ContentBlockDelta index _ -> Just index
  ContentBlockFinish index _ -> Just index
  MessageFinish {} -> Nothing

-- | The delta of an event.
--
-- Only a content block delta carries a delta; every other event carries none.
streamEventDelta :: StreamEvent -> Maybe Delta
streamEventDelta event = case event of
  ContentBlockDelta _ delta -> Just delta
  _ -> Nothing
