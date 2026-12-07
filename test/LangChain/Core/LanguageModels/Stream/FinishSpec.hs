module LangChain.Core.LanguageModels.Stream.FinishSpec (spec) where

import Data.Aeson (Value, toJSON)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.LanguageModels.Stream.Finish
  ( FinishFields (..)
  , finishFields
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the finish fields of a provider response.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Stream.Finish" $ do
  it "copies finish_reason pause_turn, normalized_finish_reason other and finish_state suspended exactly" $ do
    finishFields providerMetadata False False
      `shouldBe` FinishFields
        { finishReason = Just "pause_turn"
        , finishNormalizedReason = Just "other"
        , finishState = Just "suspended"
        }

  it "returns empty fields for stop_reason only, for an empty map and for Nothing" $ do
    finishFields Nothing False False `shouldBe` emptyFields
    finishFields (Just Map.empty) False False `shouldBe` emptyFields
    finishFields
      (Just (Map.fromList [("stop_reason", toJSON ("end_turn" :: Text))]))
      False
      False
      `shouldBe` emptyFields

  it "keeps a raw reason on its own and adds no reason from the flags" $ do
    finishFields
      (Just (Map.fromList [("finish_reason", toJSON ("stop" :: Text))]))
      True
      True
      `shouldBe` FinishFields (Just "stop") Nothing Nothing

  it "leaves out an empty string and a falsey non-text value" $ do
    let metadata =
          Just
            ( Map.fromList
                [ ("finish_reason", toJSON ("" :: Text))
                , ("normalized_finish_reason", toJSON (0 :: Int))
                , ("finish_state", toJSON (False :: Bool))
                ]
            )
    finishFields metadata True True `shouldBe` emptyFields

-- | The exact response metadata of the pass-through scenario.
providerMetadata :: Maybe (Map Text Value)
providerMetadata =
  Just
    ( Map.fromList
        [ ("model_provider", textValue "anthropic")
        , ("finish_reason", textValue "pause_turn")
        , ("normalized_finish_reason", textValue "other")
        , ("finish_state", textValue "suspended")
        ]
    )

-- | The record that every absent or untruthy provider field gives.
emptyFields :: FinishFields
emptyFields = FinishFields Nothing Nothing Nothing

-- | A JSON string value.
textValue :: Text -> Value
textValue = toJSON
