-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The typed events and deltas of a chat model call.
--
-- Ported from @libs/core/langchain_core/language_models/chat_model_stream.py@
-- of @langchain-core@ 1.8.6. This module provides the event and delta
-- vocabulary. A call exposes one fixed lifecycle: one message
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

import Control.Applicative ((<|>))
import Data.Aeson
  ( FromJSON (..)
  , Key
  , Object
  , ToJSON (..)
  , Value (..)
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.!=)
  , (.=)
  )
import Data.Aeson.Types (Pair, Parser, typeMismatch)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.LanguageModels.Stream.Finish (FinishFields (..))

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

-- | Encode a stream event as the protocol object of the event log.
--
-- A message start carries its @id@, @role@ and @metadata@ when they are
-- present; a block start and finish carry the wire @index@ and the block
-- under @content@; a block delta carries the wire @index@ and its @delta@
-- object; a message finish carries the finish fields, the usage and the
-- metadata the provider set. The event name is the @event@ key in every
-- arm. The writer is the one place that turns the typed sums into the
-- Python wire shape.
instance ToJSON StreamEvent where
  toJSON event = case event of
    MessageStart identifier role metadata ->
      object $
        ["event" .= ("message-start" :: Text)]
          <> optionalField "id" identifier
          <> optionalField "role" role
          <> nonEmptyMapField "metadata" metadata
    ContentBlockStart index block ->
      object
        [ "event" .= ("content-block-start" :: Text)
        , "index" .= index
        , "content" .= block
        ]
    ContentBlockDelta index delta ->
      object
        [ "event" .= ("content-block-delta" :: Text)
        , "index" .= index
        , "delta" .= delta
        ]
    ContentBlockFinish index block ->
      object
        [ "event" .= ("content-block-finish" :: Text)
        , "index" .= index
        , "content" .= block
        ]
    MessageFinish metadata usage fields additionalKwargs ->
      object $
        ["event" .= ("message-finish" :: Text)]
          <> optionalField "usage" usage
          <> nonEmptyMapField "metadata" metadata
          <> optionalField "finish_reason" (finishReason fields)
          <> optionalField "normalized_finish_reason" (finishNormalizedReason fields)
          <> optionalField "finish_state" (finishState fields)
          <> nonEmptyMapField "additional_kwargs" additionalKwargs

-- | Read a stream event from the protocol object of the event log.
--
-- The reader accepts the @content@ key of a block start or finish and the
-- pre-protocol @content_block@ alias. Absent optional fields become
-- 'Nothing' and absent metadata maps become empty.
instance FromJSON StreamEvent where
  parseJSON = withObject "StreamEvent" $ \objectValue -> do
    eventName <- objectValue .: "event" :: Parser Text
    case eventName of
      "message-start" ->
        MessageStart
          <$> objectValue .:? "id"
          <*> objectValue .:? "role"
          <*> (objectValue .:? "metadata" .!= Map.empty)
      "content-block-start" ->
        ContentBlockStart
          <$> objectValue .: "index"
          <*> parseContentBlock objectValue
      "content-block-delta" ->
        ContentBlockDelta
          <$> objectValue .: "index"
          <*> objectValue .: "delta"
      "content-block-finish" ->
        ContentBlockFinish
          <$> objectValue .: "index"
          <*> parseContentBlock objectValue
      "message-finish" ->
        MessageFinish
          <$> (objectValue .:? "metadata" .!= Map.empty)
          <*> objectValue .:? "usage"
          <*> ( FinishFields
                  <$> objectValue .:? "finish_reason"
                  <*> objectValue .:? "normalized_finish_reason"
                  <*> objectValue .:? "finish_state"
              )
          <*> (objectValue .:? "additional_kwargs" .!= Map.empty)
      other -> fail ("unknown stream event: " <> Text.unpack other)

-- | Read the content block of a block start or finish event.
parseContentBlock :: Object -> Parser ContentBlock
parseContentBlock objectValue =
  (objectValue .: "content") <|> (objectValue .: "content_block")

-- | Encode a block position as the protocol integer or string index.
instance ToJSON BlockIndex where
  toJSON (BlockIndexInt index) = toJSON index
  toJSON (BlockIndexText index) = toJSON index

-- | Read a block position from an integer or a string index.
instance FromJSON BlockIndex where
  parseJSON value = case value of
    Number _ -> BlockIndexInt <$> parseJSON value
    String _ -> BlockIndexText <$> parseJSON value
    _ -> typeMismatch "BlockIndex" value

-- | Encode a content block with its type discriminator.
instance ToJSON ContentBlock where
  toJSON (TextBlock block) = toJSON block
  toJSON (NonStandardBlock block) = toJSON block

-- | Read a content block from its type discriminator.
instance FromJSON ContentBlock where
  parseJSON = withObject "ContentBlock" $ \objectValue -> do
    blockType <- objectValue .: "type" :: Parser Text
    case blockType of
      "text" -> TextBlock <$> parseJSON (Object objectValue)
      "non_standard" -> NonStandardBlock <$> parseJSON (Object objectValue)
      other -> fail ("unknown content block type: " <> Text.unpack other)

-- | Encode a text block with its optional correlation fields.
instance ToJSON TextContentBlock where
  toJSON block =
    object $
      [ "type" .= ("text" :: Text)
      , "text" .= textBlockText block
      ]
        <> optionalField "id" (textBlockId block)
        <> optionalField "index" (textBlockIndex block)
        <> nonEmptyListField "annotations" (textBlockAnnotations block)
        <> nonEmptyMapField "extras" (textBlockExtras block)

-- | Read a text block.
instance FromJSON TextContentBlock where
  parseJSON = withObject "TextContentBlock" $ \objectValue ->
    TextContentBlock
      <$> objectValue .: "text"
      <*> (objectValue .:? "annotations" .!= [])
      <*> objectValue .:? "id"
      <*> objectValue .:? "index"
      <*> (objectValue .:? "extras" .!= Map.empty)

-- | Encode a non-standard block with its whole provider value.
instance ToJSON NonStandardContentBlock where
  toJSON block =
    object $
      [ "type" .= ("non_standard" :: Text)
      , "value" .= nonStandardBlockValue block
      ]
        <> optionalField "id" (nonStandardBlockId block)
        <> optionalField "index" (nonStandardBlockIndex block)

-- | Read a non-standard block.
instance FromJSON NonStandardContentBlock where
  parseJSON = withObject "NonStandardContentBlock" $ \objectValue ->
    NonStandardContentBlock
      <$> objectValue .: "value"
      <*> objectValue .:? "id"
      <*> objectValue .:? "index"

-- | Encode an annotation with its type discriminator.
instance ToJSON Annotation where
  toJSON (CitationAnnotation citation) = toJSON citation
  toJSON (NonStandardAnnotation annotation) = toJSON annotation

-- | Read an annotation from its type discriminator.
instance FromJSON Annotation where
  parseJSON = withObject "Annotation" $ \objectValue -> do
    annotationType <- objectValue .: "type" :: Parser Text
    case annotationType of
      "citation" -> CitationAnnotation <$> parseJSON (Object objectValue)
      "non_standard_annotation" ->
        NonStandardAnnotation <$> parseJSON (Object objectValue)
      other -> fail ("unknown annotation type: " <> Text.unpack other)

-- | Encode a citation.
instance ToJSON Citation where
  toJSON citation =
    object $
      ["type" .= ("citation" :: Text)]
        <> optionalField "id" (citationId citation)
        <> optionalField "url" (citationUrl citation)
        <> optionalField "title" (citationTitle citation)
        <> optionalField "start_index" (citationStartIndex citation)
        <> optionalField "end_index" (citationEndIndex citation)
        <> optionalField "cited_text" (citationCitedText citation)
        <> nonEmptyMapField "extras" (citationExtras citation)

-- | Read a citation.
instance FromJSON Citation where
  parseJSON = withObject "Citation" $ \objectValue ->
    Citation
      <$> objectValue .:? "id"
      <*> objectValue .:? "url"
      <*> objectValue .:? "title"
      <*> objectValue .:? "start_index"
      <*> objectValue .:? "end_index"
      <*> objectValue .:? "cited_text"
      <*> (objectValue .:? "extras" .!= Map.empty)

-- | Encode a non-standard annotation.
instance ToJSON NonStandardAnnotation where
  toJSON annotation =
    object $
      ["type" .= ("non_standard_annotation" :: Text)]
        <> optionalField "id" (nonStandardAnnotationId annotation)
        <> ["value" .= nonStandardAnnotationValue annotation]

-- | Read a non-standard annotation.
instance FromJSON NonStandardAnnotation where
  parseJSON = withObject "NonStandardAnnotation" $ \objectValue ->
    NonStandardAnnotationData
      <$> objectValue .:? "id"
      <*> objectValue .: "value"

-- | Encode token usage with its optional token details.
instance ToJSON UsageMetadata where
  toJSON usage =
    object $
      [ "input_tokens" .= usageInputTokens usage
      , "output_tokens" .= usageOutputTokens usage
      , "total_tokens" .= usageTotalTokens usage
      ]
        <> nonEmptyMapField "input_token_details" (usageInputTokenDetails usage)
        <> nonEmptyMapField "output_token_details" (usageOutputTokenDetails usage)

-- | Read token usage.
instance FromJSON UsageMetadata where
  parseJSON = withObject "UsageMetadata" $ \objectValue ->
    UsageMetadata
      <$> objectValue .: "input_tokens"
      <*> objectValue .: "output_tokens"
      <*> objectValue .: "total_tokens"
      <*> (objectValue .:? "input_token_details" .!= Map.empty)
      <*> (objectValue .:? "output_token_details" .!= Map.empty)

-- | Encode a content block delta with its kind discriminator.
instance ToJSON Delta where
  toJSON delta = case delta of
    TextDelta text ->
      object
        [ "type" .= ("text-delta" :: Text)
        , "text" .= text
        ]
    ReasoningDelta reasoning ->
      object
        [ "type" .= ("reasoning-delta" :: Text)
        , "reasoning" .= reasoning
        ]
    ToolCallArgsDelta arguments ->
      object
        [ "type" .= ("tool-call-delta" :: Text)
        , "args" .= arguments
        ]
    DataDelta value ->
      object
        [ "type" .= ("data-delta" :: Text)
        , "data" .= value
        ]
    BlockSnapshotDelta fields ->
      object
        [ "type" .= ("block-delta" :: Text)
        , "fields" .= fields
        ]
    LegacyBlockDelta block ->
      object
        [ "type" .= ("legacy-block-delta" :: Text)
        , "fields" .= block
        ]

-- | Read a content block delta from its kind discriminator.
instance FromJSON Delta where
  parseJSON = withObject "Delta" $ \objectValue -> do
    deltaType <- objectValue .: "type" :: Parser Text
    case deltaType of
      "text-delta" -> TextDelta <$> objectValue .: "text"
      "reasoning-delta" -> ReasoningDelta <$> objectValue .: "reasoning"
      "tool-call-delta" -> ToolCallArgsDelta <$> objectValue .: "args"
      "data-delta" -> DataDelta <$> objectValue .: "data"
      "block-delta" -> BlockSnapshotDelta <$> objectValue .: "fields"
      "legacy-block-delta" -> LegacyBlockDelta <$> objectValue .: "fields"
      other -> fail ("unknown delta type: " <> Text.unpack other)

-- | Encode a field only when its value is present.
optionalField :: ToJSON value => Key -> Maybe value -> [Pair]
optionalField _ Nothing = []
optionalField key (Just value) = [key .= value]

-- | Encode a map only when it is non-empty.
nonEmptyMapField :: ToJSON value => Key -> Map Text value -> [Pair]
nonEmptyMapField key value
  | Map.null value = []
  | otherwise = [key .= value]

-- | Encode a list only when it is non-empty.
nonEmptyListField :: ToJSON value => Key -> [value] -> [Pair]
nonEmptyListField key value
  | null value = []
  | otherwise = [key .= value]
