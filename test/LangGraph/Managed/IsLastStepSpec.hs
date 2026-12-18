module LangGraph.Managed.IsLastStepSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangGraph.Managed.Base (ManagedValueMapping, ManagedValueSpec (..), isManagedValue)
import LangGraph.Managed.IsLastStep (isLastStep, isLastStepSpec, remainingSteps, remainingStepsSpec)
import LangGraph.Pregel.Validate (GraphDeclaration (..), NodeDeclaration (..), ValidationError (..), emptyGraphDeclaration, validateGraph)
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

  it "gives 3 at step 2 and 1 at step 4 for stop 5" $ do
    early <- newScratchpad 2 5 []
    late <- newScratchpad 4 5 []
    remainingSteps early `shouldBe` 3
    remainingSteps late `shouldBe` 1

  it "gives 1 exactly when it is the last step" $ do
    single <- newScratchpad 0 1 []
    two <- newScratchpad 0 2 []
    remainingSteps single `shouldBe` 1
    remainingSteps two `shouldBe` 2
    isLastStep two `shouldBe` False

  it "registers a RemainingSteps field as managed, not a channel" $ do
    -- A state with a channel field @count@ and a managed field
    -- @remaining_steps@: the managed field is in the managed mapping, it is not
    -- among the channels, and a node may read it although it is no channel.
    -- (The plain, optional and required declaration forms of a Python state
    -- schema belong to the state graph builder; this change has no declaration
    -- syntax to vary.)
    let managed = Map.fromList [("remaining_steps", remainingStepsSpec)] :: ManagedValueMapping
        channels = ["count"] :: [Text]
        decl =
          emptyGraphDeclaration
            { declaredChannels = channels
            , declaredManaged = Map.keys managed
            , declaredNodeChannels = [NodeDeclaration "agent" ["count", "remaining_steps"] ["count"]]
            }
    isManagedValue "remaining_steps" managed `shouldBe` True
    isManagedValue "count" managed `shouldBe` False
    filter (`isManagedValue` managed) channels `shouldBe` []
    validateGraph decl `shouldBe` Right ()
    validateGraph decl {declaredManaged = []}
      `shouldBe` Left (UnknownNodeRead "agent" "remaining_steps" "['count']")
    pad <- newScratchpad 2 5 []
    fmap (`managedGet` pad) (Map.lookup "remaining_steps" managed) `shouldBe` Just (Aeson.toJSON (3 :: Int))

  it "exposes the remaining steps through its managed specification" $ do
    pad <- newScratchpad 2 5 []
    managedGet remainingStepsSpec pad `shouldBe` Aeson.toJSON (3 :: Int)
