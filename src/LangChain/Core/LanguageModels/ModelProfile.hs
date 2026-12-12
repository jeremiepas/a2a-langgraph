-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The capability description of a chat model.
--
-- This module ports @libs/core/langchain_core/language_models/model_profile.py@
-- of @langchain-core@ 1.8.6. A 'ModelProfile' is a map from a capability name
-- to its JSON value: every Python field is optional and a key the library does
-- not declare is kept as data. 'modelProfileUnknownKeys' and
-- 'modelProfileWarning' report the undeclared keys, and the @profile*@
-- accessors decode one declared key with a typed result.
module LangChain.Core.LanguageModels.ModelProfile
  ( ModelProfile (..)
  , modelProfileDeclaredKeys
  , modelProfileUnknownKeys
  , modelProfileWarning
  , warnModelProfile
  , profileName
  , profileStatus
  , profileReleaseDate
  , profileLastUpdated
  , profileOpenWeights
  , profileMaxInputTokens
  , profileTextInputs
  , profileImageInputs
  , profileImageUrlInputs
  , profilePdfInputs
  , profileAudioInputs
  , profileVideoInputs
  , profileImageToolMessage
  , profilePdfToolMessage
  , profileMaxOutputTokens
  , profileReasoningOutput
  , profileReasoningEffortLevels
  , profileReasoningEffortDefault
  , profileTextOutputs
  , profileImageOutputs
  , profileAudioOutputs
  , profileVideoOutputs
  , profileToolCalling
  , profileToolChoice
  , profileToolCallStreaming
  , profileMidConversationSystemMessages
  , profileMidConversationTools
  , profileStructuredOutput
  , profileAttachment
  , profileTemperature
  ) where

import Data.Aeson (FromJSON, Result (..), Value, fromJSON)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import System.IO (stderr)

-- | The capabilities a chat model describes.
--
-- The map is the faithful shape of the Python @total=False@ profile: a declared
-- key may be absent, and a key the library does not declare stays in the map
-- unchanged.
newtype ModelProfile = ModelProfile
  { unModelProfile :: Map Text Value
  -- ^ The capability entries of the profile by name.
  }
  deriving stock (Eq, Show)

-- | The 30 declared profile keys, in the Python annotation order.
modelProfileDeclaredKeys :: [Text]
modelProfileDeclaredKeys =
  [ "name"
  , "status"
  , "release_date"
  , "last_updated"
  , "open_weights"
  , "max_input_tokens"
  , "text_inputs"
  , "image_inputs"
  , "image_url_inputs"
  , "pdf_inputs"
  , "audio_inputs"
  , "video_inputs"
  , "image_tool_message"
  , "pdf_tool_message"
  , "max_output_tokens"
  , "reasoning_output"
  , "reasoning_effort_levels"
  , "reasoning_effort_default"
  , "text_outputs"
  , "image_outputs"
  , "audio_outputs"
  , "video_outputs"
  , "tool_calling"
  , "tool_choice"
  , "tool_call_streaming"
  , "mid_conversation_system_messages"
  , "mid_conversation_tools"
  , "structured_output"
  , "attachment"
  , "temperature"
  ]

-- | The undeclared keys of a profile, in sorted order.
--
-- This is the Python @sorted(set(profile) - declared)@. The map already keeps
-- its keys sorted, so filtering preserves the order.
modelProfileUnknownKeys :: ModelProfile -> [Text]
modelProfileUnknownKeys (ModelProfile profile) =
  filter (`Set.notMember` declaredKeys) (Map.keys profile)
  where
    declaredKeys = Set.fromList modelProfileDeclaredKeys

-- | The one warning a profile with undeclared keys produces.
--
-- A profile with only declared keys, or an empty profile, gives 'Nothing'. The
-- warning names the undeclared keys in sorted order in Python's list form and
-- says to consider upgrading @langchain-core@.
modelProfileWarning :: ModelProfile -> Maybe Text
modelProfileWarning profile =
  case modelProfileUnknownKeys profile of
    [] -> Nothing
    unknownKeys ->
      Just
        ( "Unrecognized keys in model profile: "
            <> renderKeyList unknownKeys
            <> ". This may indicate a version mismatch between langchain-core "
            <> "and your provider package. Consider upgrading langchain-core."
        )

-- | Write the profile warning to standard error, if there is one.
warnModelProfile :: ModelProfile -> IO ()
warnModelProfile profile =
  case modelProfileWarning profile of
    Nothing -> pure ()
    Just warning -> TextIO.hPutStrLn stderr warning

-- | Render keys the way Python renders a list of strings in a warning.
renderKeyList :: [Text] -> Text
renderKeyList keys = "[" <> Text.intercalate ", " (map quoteKey keys) <> "]"
  where
    quoteKey key = "'" <> key <> "'"

-- | Decode one profile key, answering 'Nothing' when it is absent or mistyped.
profileField :: FromJSON a => Text -> ModelProfile -> Maybe a
profileField key (ModelProfile profile) =
  case Map.lookup key profile of
    Nothing -> Nothing
    Just value -> case fromJSON value of
      Success decoded -> Just decoded
      Error _ -> Nothing

-- | The human-readable model name, when it is a text.
profileName :: ModelProfile -> Maybe Text
profileName = profileField "name"

-- | The model lifecycle status, when it is a text.
profileStatus :: ModelProfile -> Maybe Text
profileStatus = profileField "status"

-- | The model release date, when it is a text.
profileReleaseDate :: ModelProfile -> Maybe Text
profileReleaseDate = profileField "release_date"

-- | The date the model was last updated, when it is a text.
profileLastUpdated :: ModelProfile -> Maybe Text
profileLastUpdated = profileField "last_updated"

-- | Whether the model weights are openly available, when it is a boolean.
profileOpenWeights :: ModelProfile -> Maybe Bool
profileOpenWeights = profileField "open_weights"

-- | The maximum context window in tokens, when it is an integer.
profileMaxInputTokens :: ModelProfile -> Maybe Int
profileMaxInputTokens = profileField "max_input_tokens"

-- | Whether text inputs are supported, when it is a boolean.
profileTextInputs :: ModelProfile -> Maybe Bool
profileTextInputs = profileField "text_inputs"

-- | Whether image inputs are supported, when it is a boolean.
profileImageInputs :: ModelProfile -> Maybe Bool
profileImageInputs = profileField "image_inputs"

-- | Whether image URL inputs are supported, when it is a boolean.
profileImageUrlInputs :: ModelProfile -> Maybe Bool
profileImageUrlInputs = profileField "image_url_inputs"

-- | Whether PDF inputs are supported, when it is a boolean.
profilePdfInputs :: ModelProfile -> Maybe Bool
profilePdfInputs = profileField "pdf_inputs"

-- | Whether audio inputs are supported, when it is a boolean.
profileAudioInputs :: ModelProfile -> Maybe Bool
profileAudioInputs = profileField "audio_inputs"

-- | Whether video inputs are supported, when it is a boolean.
profileVideoInputs :: ModelProfile -> Maybe Bool
profileVideoInputs = profileField "video_inputs"

-- | Whether images can be included in tool-message content, when it is a boolean.
profileImageToolMessage :: ModelProfile -> Maybe Bool
profileImageToolMessage = profileField "image_tool_message"

-- | Whether PDFs can be included in tool-message content, when it is a boolean.
profilePdfToolMessage :: ModelProfile -> Maybe Bool
profilePdfToolMessage = profileField "pdf_tool_message"

-- | The maximum output tokens, when it is an integer.
profileMaxOutputTokens :: ModelProfile -> Maybe Int
profileMaxOutputTokens = profileField "max_output_tokens"

-- | Whether reasoning output is supported, when it is a boolean.
profileReasoningOutput :: ModelProfile -> Maybe Bool
profileReasoningOutput = profileField "reasoning_output"

-- | The supported reasoning-effort levels, when they are a text list.
profileReasoningEffortLevels :: ModelProfile -> Maybe [Text]
profileReasoningEffortLevels = profileField "reasoning_effort_levels"

-- | The provider's default reasoning-effort level, when it is a text.
profileReasoningEffortDefault :: ModelProfile -> Maybe Text
profileReasoningEffortDefault = profileField "reasoning_effort_default"

-- | Whether text outputs are supported, when it is a boolean.
profileTextOutputs :: ModelProfile -> Maybe Bool
profileTextOutputs = profileField "text_outputs"

-- | Whether image outputs are supported, when it is a boolean.
profileImageOutputs :: ModelProfile -> Maybe Bool
profileImageOutputs = profileField "image_outputs"

-- | Whether audio outputs are supported, when it is a boolean.
profileAudioOutputs :: ModelProfile -> Maybe Bool
profileAudioOutputs = profileField "audio_outputs"

-- | Whether video outputs are supported, when it is a boolean.
profileVideoOutputs :: ModelProfile -> Maybe Bool
profileVideoOutputs = profileField "video_outputs"

-- | Whether tool calling is supported, when it is a boolean.
profileToolCalling :: ModelProfile -> Maybe Bool
profileToolCalling = profileField "tool_calling"

-- | Whether tool choice is supported, when it is a boolean.
profileToolChoice :: ModelProfile -> Maybe Bool
profileToolChoice = profileField "tool_choice"

-- | Whether structured tool-call streaming is supported, when it is a boolean.
profileToolCallStreaming :: ModelProfile -> Maybe Bool
profileToolCallStreaming = profileField "tool_call_streaming"

-- | Whether mid-conversation system messages are supported, when it is a boolean.
profileMidConversationSystemMessages :: ModelProfile -> Maybe Bool
profileMidConversationSystemMessages =
  profileField "mid_conversation_system_messages"

-- | Whether tools can be added mid-conversation, when it is a boolean.
profileMidConversationTools :: ModelProfile -> Maybe Bool
profileMidConversationTools = profileField "mid_conversation_tools"

-- | Whether native structured output is supported, when it is a boolean.
profileStructuredOutput :: ModelProfile -> Maybe Bool
profileStructuredOutput = profileField "structured_output"

-- | Whether file attachments are supported, when it is a boolean.
profileAttachment :: ModelProfile -> Maybe Bool
profileAttachment = profileField "attachment"

-- | Whether a temperature parameter is supported, when it is a boolean.
profileTemperature :: ModelProfile -> Maybe Bool
profileTemperature = profileField "temperature"
