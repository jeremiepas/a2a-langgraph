-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | Content normalisation before a model call.
--
-- Rewrites the OpenAI and LangChain v0 content shapes a message may hold into
-- standard blocks, leaving an already standard message unchanged. The
-- 'ContentNormalizable' class names what a message type must expose to be
-- normalised, and the local 'NormalizeTestMessage' type exercises it. The
-- 'messageWithContentBlocks' function replaces a message's content with typed
-- blocks and records the output version in its response metadata.
module LangChain.Core.Messages.Content.Normalize
    ( ContentNormalizable (..)
    , NormalizeTestMessage (..)
    , messageWithContentBlocks
    , isOpenAIDataBlock
    , parseDataUri
    , filterInvocationParamsForTracing
    , normalizeMessage
    , normalizeMessages
    , convertOpenAIFormatToDataBlock
   ) where

import Data.Aeson (Value (..), object)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Vector as Vector
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages.Content
    ( AudioContentBlock (..)
    , ContentBlock (..)
    , ContentError (..)
    , FileContentBlock (..)
    , blocksToValue
    , contentBlockToValue
    )
import LangChain.Core.Messages.Content.LangChainV0
  ( convertLegacyV0ContentBlockToV1
  )

-- | A message whose content and response metadata can be read and rebuilt.
--
-- The four accessors are the contract for normalisation: read the raw content
-- and metadata, and write them back while keeping the other half of the message.
class ContentNormalizable m where
  -- | The raw JSON content of the message, read for normalisation.
  normalizableContent :: m -> Value
  -- | Replace the raw JSON content of the message.
  withNormalizableContent :: Value -> m -> m
  -- | The response metadata the message carries, kept for a round trip.
  normalizableResponseMetadata :: m -> Map Text Value
  -- | Replace the response metadata of the message.
  withNormalizableResponseMetadata :: Map Text Value -> m -> m

-- | A local message type built to exercise the 'ContentNormalizable' class.
--
-- Its content is a bare 'Value' and its metadata is a map of text keys to JSON
-- values, so both survive a round trip through the class.
data NormalizeTestMessage = NormalizeTestMessage
   { normalizeTestMessageContent :: !Value
   -- ^ The raw JSON content of the message.
   , normalizeTestMessageMetadata :: !(Map Text Value)
   -- ^ The metadata the message carries.
   } deriving stock (Eq, Show)

-- | The instance of 'ContentNormalizable' for the local test message.
instance ContentNormalizable NormalizeTestMessage where
  normalizableContent = normalizeTestMessageContent
  withNormalizableContent content message =
    message {normalizeTestMessageContent = content}
  normalizableResponseMetadata = normalizeTestMessageMetadata
  withNormalizableResponseMetadata metadata message =
    message {normalizeTestMessageMetadata = metadata}

-- | Replace a message's content with typed blocks and record the output version.
--
-- The blocks are written as the Python content array and @output_version@ is
-- inserted into the response metadata while the other entries are kept,
-- following the Python @_update_message_content_to_blocks@ helper.
messageWithContentBlocks :: ContentNormalizable m => Text -> [ContentBlock] -> m -> m
messageWithContentBlocks version blocks message =
  withNormalizableResponseMetadata
    (Map.insert "output_version" (String version) (normalizableResponseMetadata message))
    (withNormalizableContent (blocksToValue blocks) message)

-- | Convert one OpenAI data block into a standard block.
--
-- An @input_audio@ block becomes an 'AudioBlock' whose MIME type is
-- @audio/<format>@@, and a @file@ block carrying base64 data and a filename
-- becomes a 'FileBlock' whose MIME type is taken from the filename and whose
-- filename is carried in the extras. A block the Python reader would refuse
-- returns 'Left'.
convertOpenAIFormatToDataBlock :: Value -> Either ContentError ContentBlock
convertOpenAIFormatToDataBlock block =
  case fieldText "type" block of
    Just "input_audio" | Just inner <- fieldOf "input_audio" block ->
      case (fieldText "data" inner, fieldText "format" inner) of
        (Just dataText, Just format) ->
          pure . AudioBlock $
            AudioContentBlock
              { audioBlockBase64 = Just dataText
              , audioBlockMimeType = Just ("audio/" <> format)
              , audioBlockId = fieldText "id" block
              , audioBlockExtras = Map.empty
              , audioBlockUnknownFields = Map.empty
              , audioBlockFileId = Nothing
              , audioBlockUrl = Nothing
              , audioBlockIndex = Nothing
              }
        _ ->
          Left (ContentUnsupportedBlock "input_audio requires data and format text.")
    Just "file" ->
      case fieldText "file_data" block of
        Just dataText ->
          case fieldText "filename" block of
            Just filename ->
              pure . FileBlock $
                FileContentBlock
                  { fileBlockBase64 = Just dataText
                  , fileBlockMimeType = fileMimeType filename
                  , fileBlockId = fieldText "id" block
                  , fileBlockExtras = Map.fromList [("filename", String filename)]
                  , fileBlockFileId = Nothing
                  , fileBlockUrl = Nothing
                  , fileBlockIndex = Nothing
                  , fileBlockUnknownFields = Map.empty
                  }
            Nothing ->
              Left (ContentUnsupportedBlock "file_data without a filename is not portable.")
        Nothing ->
          Left (ContentUnsupportedBlock "Keys base64, url, or file_id required for file blocks.")
    _ ->
      Left (ContentUnsupportedBlock "Keys base64, url, or file_id required for file blocks.")

-- | The MIME type of a filename, taken from its extension.
fileMimeType :: Text -> Maybe Text
fileMimeType filename
  | Text.null extension = Nothing
  | otherwise = Map.lookup extension mimeTypes
  where
    extension =
      let (before, lastDot) = Text.breakOnEnd "." (Text.toLower filename)
       in if Text.null before then "" else Text.drop 1 lastDot
    mimeTypes =
      Map.fromList
        [ ("pdf", "application/pdf")
        , ("txt", "text/plain")
        , ("md", "text/plain")
        , ("html", "text/html")
        , ("wav", "audio/wav")
        , ("mp3", "audio/mpeg")
        , ("png", "image/png")
        , ("jpg", "image/jpeg")
        , ("jpeg", "image/jpeg")
        , ("gif", "image/gif")
        ]

-- | Normalise one message's content, converting its OpenAI and LangChain v0 blocks.
--
-- A content array is walked element by element: an OpenAI data block
-- (@input_audio@ or @file@) is converted with 'convertOpenAIFormatToDataBlock'
-- and a conversion failure leaves the element unchanged, while a LangChain v0
-- block (@image@, @audio@ or @file@ carrying a @source_type@) is converted with
-- 'convertLegacyV0ContentBlockToV1', and a v0 block the converter does not
-- recognise leaves the element unchanged. Every other element passes through.
-- Any other content passes through unchanged. When no element changed the same
-- message value is returned because 'withNormalizableContent' is not called.
normalizeMessage :: ContentNormalizable m => m -> m
normalizeMessage message =
  let content = normalizableContent message
      changed = walkContent content
  in if changed /= content
     then withNormalizableContent changed message
     else message

-- | Walk the content of a message, converting only the OpenAI data blocks.
--
-- A non-array content passes through, and an array element that is not an
-- OpenAI data block passes through unchanged.
walkContent :: Value -> Value
walkContent (Array elements) = Array (Vector.map convertDataBlock elements)
walkContent other = other

-- | Convert a content block element into a standard block, or leave it when it
-- is not one or the conversion fails.
--
-- A LangChain v0 block (@image@, @audio@ or @file@ carrying a @source_type@) is
-- converted first with 'convertLegacyV0ContentBlockToV1', whose guard matches
-- the same @source_type@ gate, so an already standard block is not re-read and
-- its JSON keys are not reordered. An OpenAI data block (@input_audio@ or
-- @file@) is then converted with 'convertOpenAIFormatToDataBlock', and a
-- conversion failure leaves the element unchanged. Every other element passes
-- through.
convertDataBlock :: Value -> Value
convertDataBlock element
  | isV0Block element = blockToValue (convertLegacyV0ContentBlockToV1 element)
  | isOpenAIDataBlock Nothing element =
      case convertOpenAIFormatToDataBlock element of
        Right block -> blockToValue block
        Left _ -> element
  | otherwise = element

-- | Whether a JSON object carries a member.
hasKey :: Text -> Value -> Bool
hasKey key (Object fields) = KeyMap.member (Key.fromText key) fields
hasKey _ _ = False

-- | Whether a content block carries the LangChain v0 shape.
--
-- A block is v0 when its @type@ names @image@, @audio@ or @file@ and it carries
-- a @source_type@ key. This matches the gate of
-- 'LangChain.Core.Messages.Content.LangChainV0.legacyV0ContentBlock', so the v0
-- converter is applied only to genuine v0 blocks and never to an already
-- standard block.
isV0Block :: Value -> Bool
isV0Block block =
  case fieldText "type" block of
    Just kind -> kind `elem` ["image", "audio", "file"] && hasKey "source_type" block
    Nothing -> False

-- | Convert a single standard block back to its JSON value.
blockToValue :: ContentBlock -> Value
blockToValue block = contentBlockToValue block

-- | Normalise a list of messages with 'normalizeMessage'.
normalizeMessages :: ContentNormalizable m => [m] -> [m]
normalizeMessages = Prelude.map normalizeMessage

-- | Whether a request block is the given OpenAI data block.
--
-- Validates the three request-block shapes an OpenAI message may carry: an
-- @image_url@ block (@image_url.url@ text, only other key @detail@), an
-- @input_audio@ block (@input_audio.data@ and @input_audio.format@ text), and a
-- @file@ block (@file.file_data@ or @file.file_id@ text). The @kind@ filters the
-- block kind: @Nothing@ accepts any of the three shapes, and a @Just kind@
-- accepts only that shape.
isOpenAIDataBlock :: Maybe Text -> Value -> Bool
isOpenAIDataBlock kind value = case kind of
  Just wanted -> blockTypeIs wanted value && blockShapeValid wanted value
  Nothing ->
    imageUrlBlockValid value || inputAudioBlockValid value || fileBlockValid value

-- | Split @data:<mime>;base64,<data>@ into the MIME type and the data.
--
-- Returns 'Just' @'(mime, data)'@ when @url@ is a well formed data URI, and
-- 'Nothing' otherwise. A data URI that carries no MIME type, or one whose
-- payload is missing, yields 'Nothing'.
parseDataUri :: Text -> Maybe (Text, Text)
parseDataUri url = do
  rest <- Text.stripPrefix "data:" url
  let (mime, afterMime) = Text.breakOn ";" rest
  payload <- Text.stripPrefix ";base64," afterMime
  if Text.null mime || Text.null payload
    then Nothing
    else Just (mime, payload)

-- | The invocation-parameter keys that carry redundant or sensitive data.
--
-- These are dropped from the parameters before tracing, because they describe
-- the call setup rather than the request the tracer cares about.
tracingRedundantKeys :: [Text]
tracingRedundantKeys = ["tools", "functions", "messages", "response_format"]

-- | The invocation parameters a model call carries, with the tracing-redundant keys removed.
--
-- Drops the @tools@, @functions@, @messages@ and @response_format@ keys from a
-- JSON object, keeping every other key such as @temperature@. A value that is
-- not a JSON object is returned unchanged.
filterInvocationParamsForTracing :: Value -> Value
filterInvocationParamsForTracing params =
  case params of
    Object fields ->
      object
        [ (key, value)
        | (key, value) <- KeyMap.toList fields
        , Key.toText key `notElem` tracingRedundantKeys
        ]
    _ -> params

-- | Whether the request block of the given kind passes the strict shape check.
blockShapeValid :: Text -> Value -> Bool
blockShapeValid "image_url" = imageUrlBlockValid
blockShapeValid "input_audio" = inputAudioBlockValid
blockShapeValid "file" = fileBlockValid
blockShapeValid _ = const False

-- | A valid @image_url@ request block.
--
-- Its @image_url@ object carries @url@ as text and, as its only other key,
-- @detail@.
imageUrlBlockValid :: Value -> Bool
imageUrlBlockValid value =
  blockTypeIs "image_url" value
    && case fieldOf "image_url" value of
          Just (Object fields) -> keysSubset ["url", "detail"] (keysOf (Object fields))
          _ -> False

-- | A valid @input_audio@ request block.
--
-- Its @input_audio@ object carries both @data@ and @format@ as text.
inputAudioBlockValid :: Value -> Bool
inputAudioBlockValid value =
  blockTypeIs "input_audio" value
    && case fieldOf "input_audio" value of
          Just (Object fields) ->
            isJust (fieldText "data" (Object fields))
            && isJust (fieldText "format" (Object fields))
          _ -> False

-- | A valid @file@ request block.
--
-- Its @file@ object carries @file_data@ or @file_id@ as text.
fileBlockValid :: Value -> Bool
fileBlockValid value =
  blockTypeIs "file" value
    && case fieldOf "file" value of
          Just (Object fields) ->
            isJust (fieldText "file_data" (Object fields))
            || isJust (fieldText "file_id" (Object fields))
          _ -> False

-- | The object keys of a JSON object as text, empty for a non-object.
keysOf :: Value -> [Text]
keysOf (Object fields) = [Key.toText key | (key, _) <- KeyMap.toList fields]
keysOf _ = []

-- | Whether every key is in the allowed set.
keysSubset :: [Text] -> [Text] -> Bool
keysSubset allowed keys = all (`elem` allowed) keys

-- | Whether a JSON value names the given block type.
blockTypeIs :: Text -> Value -> Bool
blockTypeIs expected value = fieldText "type" value == Just expected

-- | A member of a JSON object, when the object carries one.
fieldOf :: Text -> Value -> Maybe Value
fieldOf key (Object fields) = KeyMap.lookup (Key.fromText key) fields
fieldOf _ _ = Nothing

-- | A field of a JSON object, when its value is text.
fieldText :: Text -> Value -> Maybe Text
fieldText key value = case fieldOf key value of
  Just (String text) -> Just text
  _ -> Nothing
