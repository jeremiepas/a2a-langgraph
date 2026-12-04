module LangGraph.Checkpoint.Conformance.ReportSpec (spec) where

import Data.Aeson.Text (encodeToLazyText)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as TextLazy
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapCopyThread, CapList, CapPrune, CapPut, CapPutWrites)
  , allCapabilities
  , capabilityName
  )
import LangGraph.Checkpoint.Conformance.Report
  ( CapabilityReport (..)
  , CapabilityResult (..)
  , Progress (..)
  , conformanceLevel
  , dotProgress
  , passedAll
  , passedAllBase
  , quietProgress
  , renderReport
  , reportToJSON
  , verboseProgress
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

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

  it "renders the sections and (not implemented) for an undetected copy_thread" $ do
    let report =
          allPassing
            { reportResults =
                Map.insert
                  CapCopyThread
                  (undetected CapCopyThread)
                  (reportResults allPassing)
            }
        rendered = renderReport report
    rendered `shouldSatisfy` Text.isInfixOf "BASE CAPABILITIES"
    rendered `shouldSatisfy` Text.isInfixOf "EXTENDED CAPABILITIES"
    rendered `shouldSatisfy` Text.isInfixOf "copy_thread: (not implemented)"
    last (Text.lines rendered) `shouldBe` "Result: FULL (8/8)"

  it "renders Result: FULL (9/9) for a fully passing report" $ do
    last (Text.lines (renderReport allPassing))
      `shouldBe` "Result: FULL (9/9)"

  it "renders the saver name, FULL and all nine capabilities in JSON" $ do
    let json =
          TextLazy.toStrict (encodeToLazyText (reportToJSON allPassing))
    json `shouldSatisfy` Text.isInfixOf "\"InMemorySaver\""
    json `shouldSatisfy` Text.isInfixOf "\"FULL\""
    mapM_
      (\capability ->
        json
          `shouldSatisfy` Text.isInfixOf
            ("\"" <> capabilityName capability <> "\"")
      )
      (Set.toList allCapabilities)

  it "writes nothing in quiet mode" $ do
    output <- newIORef ([] :: [Text])
    let progress = quietProgress
    progressCapabilityStart progress CapList True
    progressCheckResult progress CapList "passes" True Nothing
    progressCheckResult progress CapList "fails" False (Just "a failure")
    progressCapabilityEnd progress CapList
    readIORef output `shouldReturn` []

  it "writes four dots and one F in dot mode" $ do
    output <- newIORef ([] :: [Text])
    let progress = dotProgress (\text -> modifyIORef' output (<> [text]))
    progressCapabilityStart progress CapList True
    mapM_
      (\name -> progressCheckResult progress CapList name True Nothing)
      ["first", "second", "third", "fourth"]
    progressCheckResult progress CapList "fifth" False (Just "a failure")
    progressCapabilityEnd progress CapList
    readIORef output `shouldReturn` [".", ".", ".", ".", "F", "\n"]

  it "writes the crossed name and indented error in verbose mode" $ do
    output <- newIORef ([] :: [Text])
    let progress = verboseProgress (\text -> modifyIORef' output (<> [text]))
    progressCapabilityStart progress CapList True
    progressCheckResult
      progress
      CapList
      "list orders newest first"
      False
      (Just "expected cp3 first")
    progressCapabilityEnd progress CapList
    Text.concat
      <$> readIORef output
      `shouldReturn` "✗ list orders newest first\n    expected cp3 first\n"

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

-- | A capability the saver did not detect.
undetected :: Capability -> CapabilityResult
undetected capability =
  CapabilityResult
    { resultCapability = capability
    , resultDetected = False
    , resultPassed = Nothing
    , resultTestsPassed = 0
    , resultTestsFailed = 0
    , resultTestsSkipped = 1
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
