-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The AI message and chunk, tool calls and usage metadata.
--
-- This module holds the usage metadata of an assistant message. The three
-- counts are required and the two detail objects are maps of integer counts
-- that a provider may leave absent or only partly fill.
module LangChain.Core.Messages.AI
  ( UsageMetadata (..)
  , usageMetadataToJson
  , usageMetadataFromJson
  ) where

import Data.Aeson (Value (..), fromJSON, object, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Pair, Result (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Base (MessageError (..))

-- | The token usage of an assistant message.
--
-- The record follows the Python @UsageMetadata@: the input, output and total
-- token counts are required, while the input and output details are maps of
-- provider-specific integer counts. Every detail key is optional and the
-- details need not sum to the full count.
data UsageMetadata = UsageMetadata
  { usageInputTokens :: !Int
  -- ^ The input (or prompt) token count.
  , usageOutputTokens :: !Int
  -- ^ The output (or completion) token count.
  , usageTotalTokens :: !Int
  -- ^ The total token count.
  , usageInputTokenDetails :: !(Map Text Int)
  -- ^ The provider-specific input token counts.
  , usageOutputTokenDetails :: !(Map Text Int)
  -- ^ The provider-specific output token counts.
  }
  deriving stock (Eq, Show)

-- | Write usage metadata in the Python JSON form.
--
-- The writer emits the three required counts and writes each detail object
-- only when its map is non-empty, matching the Python dump of a record whose
-- detail key is absent.
usageMetadataToJson :: UsageMetadata -> Value
usageMetadataToJson usage =
  object
    ( [ "input_tokens" .= usageInputTokens usage
      , "output_tokens" .= usageOutputTokens usage
      , "total_tokens" .= usageTotalTokens usage
      ]
        <> detailField "input_token_details" (usageInputTokenDetails usage)
        <> detailField "output_token_details" (usageOutputTokenDetails usage)
    )

-- | Read usage metadata from the Python JSON form.
--
-- The three counts are required integers. An absent or null detail object
-- reads as an empty map, and every detail value must be an integer, following
-- the Python @int@ annotation of the two detail dictionaries.
usageMetadataFromJson :: Value -> Either MessageError UsageMetadata
usageMetadataFromJson (Object objectValue) = do
  inputTokens <- requiredInt "input_tokens" objectValue
  outputTokens <- requiredInt "output_tokens" objectValue
  totalTokens <- requiredInt "total_tokens" objectValue
  inputDetails <- detailMap "input_token_details" objectValue
  outputDetails <- detailMap "output_token_details" objectValue
  pure
    UsageMetadata
      { usageInputTokens = inputTokens
      , usageOutputTokens = outputTokens
      , usageTotalTokens = totalTokens
      , usageInputTokenDetails = inputDetails
      , usageOutputTokenDetails = outputDetails
      }
usageMetadataFromJson _ =
  Left
    ( MessageError
        "usageMetadataFromJson: expected a JSON object"
    )

-- | Write a non-empty detail map under its Python key.
detailField :: Key -> Map Text Int -> [Pair]
detailField key details
  | Map.null details = []
  | otherwise = [key .= details]

-- | Read an optional detail object into an integer map.
--
-- An absent or null field is the empty map. A field that is not an object, or
-- an object with a non-integer value, is a 'MessageError'.
detailMap :: Key -> KeyMap.KeyMap Value -> Either MessageError (Map Text Int)
detailMap key objectValue =
  case KeyMap.lookup key objectValue of
    Nothing -> Right Map.empty
    Just Null -> Right Map.empty
    Just (Object details) ->
      Map.fromList <$> traverse readDetail (KeyMap.toList details)
    Just _ ->
      Left
        ( MessageError
            ( "usageMetadataFromJson: the "
                <> Key.toText key
                <> " field is not an object"
            )
        )
  where
    readDetail (name, value) = do
      count <-
        case fromJSON value of
          Success intValue -> Right intValue
          Error _ ->
            Left
              ( MessageError
                  ( "usageMetadataFromJson: the "
                      <> Key.toText key
                      <> " field holds a non-integer value"
                  )
              )
      pure (Key.toText name, count)

-- | Read a required integer field.
requiredInt :: Key -> KeyMap.KeyMap Value -> Either MessageError Int
requiredInt key objectValue =
  case KeyMap.lookup key objectValue of
    Just value ->
      case fromJSON value of
        Success intValue -> Right intValue
        Error _ ->
          Left
            ( MessageError
                ( "usageMetadataFromJson: the "
                    <> Key.toText key
                    <> " field is missing or not an integer"
                )
            )
    Nothing ->
      Left
        ( MessageError
            ( "usageMetadataFromJson: the "
                <> Key.toText key
                <> " field is missing or not an integer"
            )
        )
