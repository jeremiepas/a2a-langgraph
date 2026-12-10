module LangChain.Core.LanguageModels.ModelProfileSpec (spec) where

import Data.Aeson (Value, toJSON)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangChain.Core.LanguageModels.ModelProfile
  ( ModelProfile (..)
  , modelProfileDeclaredKeys
  , modelProfileUnknownKeys
  , modelProfileWarning
  , profileMaxInputTokens
  , profileMaxOutputTokens
  , profileReasoningEffortLevels
  , profileToolCalling
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the model profile and its unknown-key warning.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.ModelProfile" $ do
  it "declares the 30 Python model-profile keys" $ do
    length modelProfileDeclaredKeys `shouldBe` 30
    modelProfileDeclaredKeys
      `shouldBe` [ "name"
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

  it "A declared-only profile is silent: produces no warning for max_input_tokens and tool_calling" $ do
    modelProfileUnknownKeys declaredProfile `shouldBe` []
    modelProfileWarning declaredProfile `shouldBe` Nothing
    modelProfileWarning emptyProfile `shouldBe` Nothing

  it "An extra key is reported once: produces one warning naming another then future_field and saying to consider upgrading langchain-core" $ do
    modelProfileUnknownKeys extraProfile `shouldBe` ["another", "future_field"]
    modelProfileWarning extraProfile
      `shouldBe` Just
        ( "Unrecognized keys in model profile: ['another', 'future_field']. "
            <> "This may indicate a version mismatch between langchain-core "
            <> "and your provider package. Consider upgrading langchain-core."
        )

  it "keeps an extra key through a map round trip and reads a mistyped key as Nothing" $ do
    let profile =
          ModelProfile
            ( Map.fromList
                [ ("max_input_tokens", intValue 100)
                , ("reasoning_effort_levels", stringsValue ["low", "high"])
                , ("future_field", textValue "kept")
                ]
            )
        roundTripped = ModelProfile (unModelProfile profile)
    Map.lookup "future_field" (unModelProfile roundTripped)
      `shouldBe` Just (textValue "kept")
    profileMaxInputTokens profile `shouldBe` Just 100
    profileReasoningEffortLevels profile
      `shouldBe` Just ["low", "high"]
    profileMaxOutputTokens profile `shouldBe` Nothing
    profileToolCalling mistypedProfile `shouldBe` Nothing

-- | A profile with only declared keys.
declaredProfile :: ModelProfile
declaredProfile =
  ModelProfile
    ( Map.fromList
        [ ("max_input_tokens", intValue 100)
        , ("tool_calling", toJSON True)
        ]
    )

-- | A profile with two undeclared keys.
extraProfile :: ModelProfile
extraProfile =
  ModelProfile
    ( Map.fromList
        [ ("max_input_tokens", intValue 100)
        , ("future_field", toJSON True)
        , ("another", textValue "val")
        ]
    )

-- | The empty profile.
emptyProfile :: ModelProfile
emptyProfile = ModelProfile Map.empty

-- | A profile whose tool-calling key has the wrong type.
mistypedProfile :: ModelProfile
mistypedProfile =
  ModelProfile (Map.fromList [("tool_calling", textValue "yes")])

-- | A JSON integer value.
intValue :: Int -> Value
intValue = toJSON

-- | A JSON text value.
textValue :: Text -> Value
textValue = toJSON

-- | A JSON list of text values.
stringsValue :: [Text] -> Value
stringsValue = toJSON
