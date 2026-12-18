module LangGraph.Managed.BaseSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import LangGraph.Managed.Base
import LangGraph.Scratchpad (PregelScratchpad (..), newScratchpad)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A 'RemainingSteps'-shaped specification: the stop step minus the step.
remainingSteps :: ManagedValueSpec
remainingSteps =
  ManagedValueSpec (\pad -> Aeson.toJSON (scratchpadStop pad - scratchpadStep pad))

spec :: Spec
spec = describe "LangGraph.Managed.Base" $ do
  it "stores a RemainingSteps spec under a field name and reads it back" $ do
    let mapping = Map.fromList [("remaining_steps", remainingSteps)] :: ManagedValueMapping
    pad <- newScratchpad 2 5 []
    case Map.lookup "remaining_steps" mapping of
      Nothing -> fail "remaining_steps is not in the mapping"
      Just found -> managedGet found pad `shouldBe` Aeson.toJSON (3 :: Int)

  it "recognises a registered field as managed and any other as not" $ do
    let mapping = Map.fromList [("remaining_steps", remainingSteps)] :: ManagedValueMapping
    isManagedValue "remaining_steps" mapping `shouldBe` True
    isManagedValue "count" mapping `shouldBe` False
