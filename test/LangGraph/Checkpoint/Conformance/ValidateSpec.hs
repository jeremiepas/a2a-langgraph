module LangGraph.Checkpoint.Conformance.ValidateSpec (spec) where

import Control.Monad (forM_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointSaver
  , checkpointSerdeConfig
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (..)
  , allCapabilities
  )
import LangGraph.Checkpoint.Conformance.Initializer
  ( CheckpointerTest (..)
  , checkpointerTest
  )
import LangGraph.Checkpoint.Conformance.Report
  ( CapabilityReport (..)
  , CapabilityResult (..)
  , passedAll
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , checksFor
  )
import LangGraph.Checkpoint.Conformance.Validate
  ( ValidateOptions (..)
  , defaultValidateOptions
  , validate
  )
import LangGraph.Checkpoint.Memory
  ( memoryCheckpointSaver
  , newMemorySaver
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

-- | The validation run: its entries, selection, fresh savers and lifespan.
spec :: Spec
spec = describe "validate" $ do
  it "creates nine savers when all nine capabilities are declared" $ do
    created <- newIORef (0 :: Int)
    let registration =
          ( checkpointerTest
              "AllNineSaver"
              (modifyIORef' created (+ 1) >> newTestSaver)
          )
            { registeredCapabilities = allCapabilities
            , registeredSkipped = Set.empty
            }
    report <- validate registration defaultValidateOptions
    readIORef created `shouldReturn` 9
    Map.size (reportResults report) `shouldBe` 9
    Map.keys (reportResults report)
      `shouldBe` Set.toAscList allCapabilities
    map resultDetected (Map.elems (reportResults report))
      `shouldBe` replicate 9 True
    passedAll report `shouldBe` True
    sum (map resultTestsPassed (Map.elems (reportResults report)))
      `shouldBe` 92
    map resultTestsFailed (Map.elems (reportResults report))
      `shouldBe` replicate 9 0

  it "counts the shared checks per capability" $ do
    let checks :: Capability -> [Check (CheckpointSaver Text)]
        checks = checksFor
        capabilities = Set.toAscList allCapabilities
        expected =
          Map.fromList
            [ (CapPut, 17)
            , (CapPutWrites, 10)
            , (CapGetTuple, 11)
            , (CapList, 16)
            , (CapDeleteThread, 5)
            , (CapDeleteForRuns, 7)
            , (CapCopyThread, 8)
            , (CapPrune, 8)
            , (CapDeltaChannelHistory, 10)
            ]
        actual =
          Map.fromList
            [ (capability, length (checks capability))
            | capability <- capabilities
            ]
    actual `shouldBe` expected
    sum (Map.elems actual) `shouldBe` 92
    forM_ capabilities $ \capability ->
      map checkCapability (checks capability)
        `shouldBe` replicate (expected Map.! capability) capability
    let names = concatMap (map checkName . checks) capabilities
    length names `shouldBe` 92
    length (nub names) `shouldBe` 92

  it "selects get_tuple only and skips the other eight" $ do
    created <- newIORef (0 :: Int)
    let registration =
          ( checkpointerTest
              "SelectedSaver"
              (modifyIORef' created (+ 1) >> newTestSaver)
          )
            { registeredCapabilities = allCapabilities
            , registeredSkipped = Set.empty
            }
        options =
          defaultValidateOptions
            { validateSelection = Just (Set.singleton CapGetTuple)
            }
    report <- validate registration options
    readIORef created `shouldReturn` 1
    Map.size (reportResults report) `shouldBe` 9
    let results = Map.elems (reportResults report)
        selected = Map.lookup CapGetTuple (reportResults report)
    fmap resultDetected selected `shouldBe` Just True
    fmap resultTestsSkipped selected `shouldBe` Just 0
    length (filter ((== 1) . resultTestsSkipped) results) `shouldBe` 8
    length (filter (not . resultDetected) results) `shouldBe` 8
    map resultPassed (filter (not . resultDetected) results)
      `shouldBe` replicate 8 Nothing

  it "records an undeclared copy_thread as not implemented without creating a saver" $ do
    created <- newIORef (0 :: Int)
    let registration =
          checkpointerTest
            "BaseOnlySaver"
            (modifyIORef' created (+ 1) >> newTestSaver)
        options =
          defaultValidateOptions
            { validateSelection = Just (Set.singleton CapCopyThread)
            }
    report <- validate registration options
    readIORef created `shouldReturn` 0
    case Map.lookup CapCopyThread (reportResults report) of
      Nothing -> fail "expected a copy_thread entry"
      Just result -> do
        resultDetected result `shouldBe` False
        resultPassed result `shouldBe` Nothing
        resultTestsSkipped result `shouldBe` 1

  it "runs the lifespan once around the whole run" $ do
    events <- newIORef ([] :: [String])
    let lifespan = do
          modifyIORef' events (<> ["start"])
          pure (modifyIORef' events (<> ["end"]))
        registration =
          ( checkpointerTest
              "LifespanSaver"
              (modifyIORef' events (<> ["saver"]) >> newTestSaver)
          )
            { registeredCapabilities = allCapabilities
            , registeredSkipped = Set.empty
            , registeredLifespan = lifespan
            }
        options =
          defaultValidateOptions
            { validateSelection = Just (Set.singleton CapGetTuple)
            }
    _ <- validate registration options
    readIORef events `shouldReturn` ["start", "saver", "end"]

-- | The in-memory saver the counting registrations use.
newTestSaver :: IO (CheckpointSaver Text)
newTestSaver =
  memoryCheckpointSaver <$> newMemorySaver checkpointSerdeConfig
