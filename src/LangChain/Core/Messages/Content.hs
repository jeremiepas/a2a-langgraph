-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The content blocks of a message and their JSON form.
--
-- The message layer stores content as a text or an ordered list of blocks. This
-- module supplies the block sum, the text and non-standard records, and the
-- list-level readers and writers that 'LangChain.Core.Messages.Base' wraps. The
-- content-blocks change adds the multimodal and tool-call arms the providers use;
-- the text and non-standard arms are the ones the message layer needs first. The
-- provider translators extend the sum with the arms they understand and map each
-- block to the JSON its API expects, and the translator registry holds one
-- translator per provider, keyed by its name.
module LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , TextContentBlock (..)
  , NonStandardContentBlock (..)
  , Annotation (..)
  , Citation (..)
  , NonStandardAnnotation (..)
  , BlockIndex (..)
  , contentBlockFromValue
  , contentBlockToValue
  , blocksFromValue
  , blocksToValue
  ) where

import Data.Aeson (Value (..), fromJSON, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Pair, Result (..))
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Vector as Vector

-- | One block of a message content.
--
-- A block is a text block or a provider block that the message layer does not
-- interpret. The content-blocks change adds the multimodal and tool-call arms;
-- an unknown object stays a non-standard block so it survives a round trip.
data ContentBlock
  = TextBlock !TextContentBlock
  -- ^ A text block.
  | NonStandardBlock !NonStandardContentBlock
  -- ^ A block the message layer keeps as data.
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

-- | A block whose type the message layer does not recognise.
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
  -- ^ An annotation the message layer keeps as data.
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

-- | An annotation whose type the message layer does not recognise.
data NonStandardAnnotation = NonStandardAnnotationData
  { nonStandardAnnotationId :: !(Maybe Text)
  -- ^ The optional identifier of the annotation.
  , nonStandardAnnotationValue :: !Value
  -- ^ The whole JSON value of the annotation.
  }
  deriving stock (Eq, Show)

-- | The position of a block in a streamed list.
--
-- Python types an index as an integer or a string, and the translators mint
-- strings such as @lc_rs_305f30@ to keep streamed blocks apart.
data BlockIndex
  = BlockIndexInt !Int
  -- ^ An integer position.
  | BlockIndexText !Text
  -- ^ A text position.
  deriving stock (Eq, Ord, Show)

-- | Read a JSON value as a content block.
--
-- A bare string becomes a text block. An object whose @type@ is @text@ and whose
-- @text@ is a string becomes a text block; every other value stays a non-standard
-- block, so an unknown provider block survives a round trip. A text block reads its
-- annotations from an @annotations@ array and its optional identifier, index and
-- provider extras; a non-standard block keeps the whole value and its optional
-- identifier and index.
contentBlockFromValue :: Value -> ContentBlock
contentBlockFromValue value@(Object objectValue)
  | lookupText "type" objectValue == Just "text"
  , Just (String text) <- KeyMap.lookup "text" objectValue =
      TextBlock
        TextContentBlock
          { textBlockText = text
          , textBlockAnnotations =
              annotationsFromValue (KeyMap.lookup "annotations" objectValue)
          , textBlockId = lookupText "id" objectValue
          , textBlockIndex = lookupIndex objectValue
          , textBlockExtras = lookupExtras objectValue
          }
  | otherwise =
      NonStandardBlock
        NonStandardContentBlock
          { nonStandardBlockValue = value
          , nonStandardBlockId = lookupText "id" objectValue
          , nonStandardBlockIndex = lookupIndex objectValue
          }
contentBlockFromValue (String text) =
  TextBlock (TextContentBlock text [] Nothing Nothing Map.empty)
contentBlockFromValue value =
  NonStandardBlock (NonStandardContentBlock value Nothing Nothing)

-- | Write a content block in its Python JSON form.
--
-- A text block is written as an object with @type@ @text@ and its @text@; its
-- optional annotations, identifier, index and provider extras are added. A
-- non-standard block is written as its value with the optional identifier and index
-- added, so an unknown block survives a round trip.
contentBlockToValue :: ContentBlock -> Value
contentBlockToValue (TextBlock block) =
  object
    ( [ "type" .= ("text" :: Text)
      , "text" .= textBlockText block
      ]
        <> optionalAnnotations (textBlockAnnotations block)
        <> optionalText "id" (textBlockId block)
        <> optionalIndex (textBlockIndex block)
        <> optionalExtras (textBlockExtras block)
    )
contentBlockToValue (NonStandardBlock block) =
  withMetadata
    (nonStandardBlockValue block)
    (nonStandardBlockId block)
    (nonStandardBlockIndex block)

-- | Read a JSON array as an ordered list of content blocks.
--
-- A non-array value is read as the empty list, following the Python reader. Each
-- element is read with 'contentBlockFromValue'.
blocksFromValue :: Value -> [ContentBlock]
blocksFromValue (Array values) = map contentBlockFromValue (toList values)
blocksFromValue _ = []

-- | Write an ordered list of content blocks as a JSON array.
blocksToValue :: [ContentBlock] -> Value
blocksToValue = Array . Vector.fromList . map contentBlockToValue

-- | Read the annotations of a text block.
annotationsFromValue :: Maybe Value -> [Annotation]
annotationsFromValue (Just (Array values)) = map annotationFromValue (toList values)
annotationsFromValue _ = []

-- | Read one annotation.
annotationFromValue :: Value -> Annotation
annotationFromValue value@(Object objectValue)
  | lookupText "type" objectValue == Just "citation" =
      CitationAnnotation
        Citation
          { citationId = lookupText "id" objectValue
          , citationUrl = lookupText "url" objectValue
          , citationTitle = lookupText "title" objectValue
          , citationStartIndex = lookupInt "start_index" objectValue
          , citationEndIndex = lookupInt "end_index" objectValue
          , citationCitedText = lookupText "cited_text" objectValue
          , citationExtras = Map.empty
          }
  | otherwise =
      NonStandardAnnotation
        NonStandardAnnotationData
          { nonStandardAnnotationId = lookupText "id" objectValue
          , nonStandardAnnotationValue = value
          }
annotationFromValue value =
  NonStandardAnnotation
    NonStandardAnnotationData
      { nonStandardAnnotationId = Nothing
      , nonStandardAnnotationValue = value
      }

-- | Write one annotation.
annotationToValue :: Annotation -> Value
annotationToValue (CitationAnnotation citation) =
  object
    ( [ "type" .= ("citation" :: Text)
      ]
        <> optionalText "id" (citationId citation)
        <> optionalText "url" (citationUrl citation)
        <> optionalText "title" (citationTitle citation)
        <> optionalInt "start_index" (citationStartIndex citation)
        <> optionalInt "end_index" (citationEndIndex citation)
        <> optionalText "cited_text" (citationCitedText citation)
        <> optionalExtras (citationExtras citation)
    )
annotationToValue (NonStandardAnnotation annotation) =
  nonStandardAnnotationValue annotation

-- | Write the optional annotations of a text block.
optionalAnnotations :: [Annotation] -> [Pair]
optionalAnnotations [] = []
optionalAnnotations annotations =
  ["annotations" .= map annotationToValue annotations]

-- | Write an optional text field.
optionalText :: Key -> Maybe Text -> [Pair]
optionalText _ Nothing = []
optionalText key (Just text) = [key .= text]

-- | Write an optional integer field.
optionalInt :: Key -> Maybe Int -> [Pair]
optionalInt _ Nothing = []
optionalInt key (Just value) = [key .= value]

-- | Write the optional index of a block.
optionalIndex :: Maybe BlockIndex -> [Pair]
optionalIndex Nothing = []
optionalIndex (Just index) = ["index" .= blockIndexToValue index]

-- | Write the optional provider extras of a block.
optionalExtras :: Map Text Value -> [Pair]
optionalExtras extras
  | Map.null extras = []
  | otherwise = ["extras" .= extrasValue extras]

-- | Write a map of provider extras as a JSON object.
extrasValue :: Map Text Value -> Value
extrasValue extras =
  Object (KeyMap.fromList [(Key.fromText key, value) | (key, value) <- Map.toList extras])

-- | Add the identifier and index of a non-standard block to an object value.
withMetadata :: Value -> Maybe Text -> Maybe BlockIndex -> Value
withMetadata (Object objectValue) identifier index =
  Object (withIndex (withIdentifier objectValue))
  where
    withIdentifier :: KeyMap.KeyMap Value -> KeyMap.KeyMap Value
    withIdentifier =
      maybe id (\text -> KeyMap.insert "id" (String text)) identifier

    withIndex :: KeyMap.KeyMap Value -> KeyMap.KeyMap Value
    withIndex =
      maybe id (\position -> KeyMap.insert "index" (blockIndexToValue position)) index
withMetadata value _ _ = value

-- | Read a text field of a JSON object.
lookupText :: Key -> KeyMap.KeyMap Value -> Maybe Text
lookupText key objectValue =
  case KeyMap.lookup key objectValue of
    Just (String text) -> Just text
    _ -> Nothing

-- | Read an integer field of a JSON object.
lookupInt :: Key -> KeyMap.KeyMap Value -> Maybe Int
lookupInt key objectValue =
  case KeyMap.lookup key objectValue of
    Just value ->
      case fromJSON value of
        Success intValue -> Just intValue
        Error _ -> Nothing
    Nothing -> Nothing

-- | Read the index field of a JSON object.
lookupIndex :: KeyMap.KeyMap Value -> Maybe BlockIndex
lookupIndex objectValue =
  case KeyMap.lookup "index" objectValue of
    Just value -> blockIndexFromValue value
    Nothing -> Nothing

-- | Read a block index from a JSON value.
blockIndexFromValue :: Value -> Maybe BlockIndex
blockIndexFromValue (String text) = Just (BlockIndexText text)
blockIndexFromValue value@(Number _) =
  case fromJSON value of
    Success intValue -> Just (BlockIndexInt intValue)
    Error _ -> Nothing
blockIndexFromValue _ = Nothing

-- | Write a block index as a JSON value.
blockIndexToValue :: BlockIndex -> Value
blockIndexToValue (BlockIndexInt value) = toJSON value
blockIndexToValue (BlockIndexText text) = String text

-- | Read the provider extras of a JSON object.
lookupExtras :: KeyMap.KeyMap Value -> Map Text Value
lookupExtras objectValue =
  case KeyMap.lookup "extras" objectValue of
    Just (Object extras) ->
      Map.fromList
        [ (Key.toText key, value)
        | (key, value) <- KeyMap.toList extras
        ]
    _ -> Map.empty
