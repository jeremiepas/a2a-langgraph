-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | Content normalisation before a model call.
--
-- Rewrites the OpenAI and LangChain v0 content shapes a message may hold into
-- standard blocks, leaving an already standard message unchanged. The
-- 'ContentNormalizable' class names what a message type must expose to be
-- normalised, and the local 'NormalizeTestMessage' type exercises it.
module LangChain.Core.Messages.Content.Normalize
    ( ContentNormalizable (..)
    , NormalizeTestMessage (..)
    , isOpenAIDataBlock
    , parseDataUri
    , filterInvocationParamsForTracing
   ) where

import Data.Aeson (Value (..), object)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text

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
