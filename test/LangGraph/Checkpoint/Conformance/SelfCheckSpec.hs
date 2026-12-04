module LangGraph.Checkpoint.Conformance.SelfCheckSpec (spec) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointSaver
  , checkpointSerdeConfig
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( allCapabilities
  )
import LangGraph.Checkpoint.Conformance.Initializer
  ( checkpointerTest
  , declaring
  )
import LangGraph.Checkpoint.Conformance.Report
  ( CapabilityReport (..)
  , CapabilityResult (..)
  , conformanceLevel
  , passedAll
  )
import LangGraph.Checkpoint.Conformance.Validate
  ( defaultValidateOptions
  , validate
  )
import LangGraph.Checkpoint.Memory
  ( memoryCheckpointSaver
  , newMemorySaver
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The self-check: the in-memory saver declares all nine capabilities and
-- passes the complete validation.
spec :: Spec
spec = describe "self-check" $ do
  it "passes 92 checks with nine detected capabilities and FULL" $ do
    let registration =
          declaring
            (Set.toList allCapabilities)
            (checkpointerTest "InMemorySaver" newMemoryTestSaver)
    report <- validate registration defaultValidateOptions
    let results = Map.elems (reportResults report)
    reportSaverName report `shouldBe` "InMemorySaver"
    Map.size (reportResults report) `shouldBe` 9
    map resultDetected results `shouldBe` replicate 9 True
    sum (map resultTestsPassed results) `shouldBe` 92
    sum (map resultTestsFailed results) `shouldBe` 0
    concatMap resultFailures results `shouldBe` []
    passedAll report `shouldBe` True
    conformanceLevel report `shouldBe` "FULL"

-- | The in-memory saver the self-check runs the suite against.
newMemoryTestSaver :: IO (CheckpointSaver Text)
newMemoryTestSaver =
  memoryCheckpointSaver <$> newMemorySaver checkpointSerdeConfig
