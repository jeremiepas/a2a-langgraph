module LangGraph.Checkpoint.Conformance.ReportSpec (spec) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapPrune, CapPut, CapPutWrites)
  , allCapabilities
  )
import LangGraph.Checkpoint.Conformance.Report
  ( CapabilityReport (..)
  , CapabilityResult (..)
  , conformanceLevel
  , passedAll
  , passedAllBase
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The pass predicates and the four conformance levels.
spec :: Spec
spec = describe "report" $ do
  it "computes FULL when every detected capability passes" $ do
    let report = allPassing
    passedAllBase report `shouldBe` True
    passedAll report `shouldBe` True
    conformanceLevel report `shouldBe` "FULL"

  it "computes BASE+PARTIAL for a failing detected extended capability" $ do
    let report =
          allPassing
            { reportResults =
                Map.insert
                  CapPrune
                  (failing CapPrune)
                  (reportResults allPassing)
            }
    passedAllBase report `shouldBe` True
    passedAll report `shouldBe` False
    conformanceLevel report `shouldBe` "BASE+PARTIAL"

  it "computes BASE for one passing base capability" $ do
    let report =
          CapabilityReport
            { reportSaverName = "PartialSaver"
            , reportResults =
                Map.fromList
                  [ (CapPut, passing CapPut)
                  , (CapPutWrites, failing CapPutWrites)
                  ]
            }
    passedAllBase report `shouldBe` False
    passedAll report `shouldBe` False
    conformanceLevel report `shouldBe` "BASE"

  it "computes NONE when nothing passes" $ do
    let report =
          CapabilityReport
            { reportSaverName = "FailingSaver"
            , reportResults =
                Map.fromList
                  [ (capability, failing capability)
                  | capability <- Set.toList allCapabilities
                  ]
            }
    passedAllBase report `shouldBe` False
    passedAll report `shouldBe` False
    conformanceLevel report `shouldBe` "NONE"

-- | A report in which every capability is detected and passes.
allPassing :: CapabilityReport
allPassing =
  CapabilityReport
    { reportSaverName = "InMemorySaver"
    , reportResults =
        Map.fromList
          [ (capability, passing capability)
          | capability <- Set.toList allCapabilities
          ]
    }

-- | A detected capability that passed its checks.
passing :: Capability -> CapabilityResult
passing capability =
  CapabilityResult
    { resultCapability = capability
    , resultDetected = True
    , resultPassed = Just True
    , resultTestsPassed = 1
    , resultTestsFailed = 0
    , resultTestsSkipped = 0
    , resultFailures = []
    }

-- | A detected capability that failed one check.
failing :: Capability -> CapabilityResult
failing capability =
  CapabilityResult
    { resultCapability = capability
    , resultDetected = True
    , resultPassed = Just False
    , resultTestsPassed = 0
    , resultTestsFailed = 1
    , resultTestsSkipped = 0
    , resultFailures = ["one check failed"]
    }
