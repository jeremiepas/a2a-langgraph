module LangGraph.Managed.IsLastStepSpec (spec) where

import Data.Aeson qualified as Aeson
import LangGraph.Managed.Base (ManagedValueSpec (..))
import LangGraph.Managed.IsLastStep (isLastStep, isLastStepSpec)
import LangGraph.Scratchpad (newScratchpad)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangGraph.Managed.IsLastStep" $ do
  it "is true at step 4 stop 5 and false at step 3" $ do
    last' <- newScratchpad 4 5 []
    before <- newScratchpad 3 5 []
    isLastStep last' `shouldBe` True
    isLastStep before `shouldBe` False

  it "is false when the step equals the stop, true for a one-step run" $ do
    atStop <- newScratchpad 5 5 []
    single <- newScratchpad 0 1 []
    isLastStep atStop `shouldBe` False
    isLastStep single `shouldBe` True

  it "exposes the value through its managed specification" $ do
    pad <- newScratchpad 4 5 []
    managedGet isLastStepSpec pad `shouldBe` Aeson.toJSON True
