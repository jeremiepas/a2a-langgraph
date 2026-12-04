module LangGraph.Checkpoint.ConformanceSpec (spec) where

import Control.Exception (AsyncException (ThreadKilled), Exception (..), throwIO)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Set qualified as Set
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointSaver
  , checkpointSerdeConfig
  )
import LangGraph.Checkpoint.Conformance (conformanceSpec)
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapGetTuple, CapList, CapPrune, CapPut)
  , allCapabilities
  )
import LangGraph.Checkpoint.Conformance.Initializer
  ( CheckpointerTest (..)
  , checkpointerTest
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , checksFor
  , runCheck
  )
import LangGraph.Checkpoint.Memory
  ( memoryCheckpointSaver
  , newMemorySaver
  )
import Test.Hspec
  ( Spec
  , describe
  , hspec
  , it
  , shouldBe
  , shouldReturn
  , shouldThrow
  )

-- | An exception with a known rendering.
data Thrown = Thrown
  deriving stock (Show)

instance Exception Thrown where
  displayException _ = "thrown"

-- | The runner of a capability group runs every check and records its outcome.
spec :: Spec
spec = describe "conformance" $ do
  it "runs a passing, a throwing and a failing check without aborting" $ do
    let passing =
          Check
            { checkName = "passes"
            , checkCapability = CapPut
            , checkRun = \() -> pure Nothing
            }
        throwing =
          Check
            { checkName = "throws"
            , checkCapability = CapPut
            , checkRun = \() -> throwIO Thrown
            }
        failing =
          Check
            { checkName = "fails"
            , checkCapability = CapPut
            , checkRun = \() -> pure (Just "differs")
            }
    results <- mapM (runCheck ()) [passing, throwing, failing]
    results
      `shouldBe` [ Nothing
                 , Just "throws: thrown"
                 , Just "differs"
                 ]

  it "rethrows an asynchronous exception instead of reporting it" $ do
    let interrupted =
          Check
            { checkName = "interrupts"
            , checkCapability = CapPut
            , checkRun = \() -> throwIO ThreadKilled
            }
    runCheck () interrupted `shouldThrow` (== ThreadKilled)

  it "One fresh saver per capability group" $ do
    created <- newIORef (0 :: Int)
    let registration =
          ( checkpointerTest
              "CountingSaver"
              (modifyIORef' created (+ 1) >> newTestSaver)
          )
            { registeredCapabilities =
                Set.fromList [CapPut, CapGetTuple, CapList]
            , registeredSkipped = Set.empty
            }
    hspec (conformanceSpec registration)
    readIORef created `shouldReturn` 3

  it "The lifespan runs once around the whole suite" $ do
    events <- newIORef ([] :: [String])
    let lifespan = do
          modifyIORef' events (<> ["start"])
          pure (modifyIORef' events (<> ["end"]))
        registration =
          ( checkpointerTest
              "LifespanSaver"
              (modifyIORef' events (<> ["saver"]) >> newTestSaver)
          )
            { registeredCapabilities =
                Set.fromList [CapPut, CapGetTuple, CapList]
            , registeredSkipped = Set.empty
            , registeredLifespan = lifespan
            }
    hspec (conformanceSpec registration)
    readIORef events
      `shouldReturn` ["start", "saver", "saver", "saver", "end"]

  it "A skipped capability has no block" $ do
    created <- newIORef (0 :: Int)
    let registration =
          ( checkpointerTest
              "SkippingSaver"
              (modifyIORef' created (+ 1) >> newTestSaver)
          )
            { registeredCapabilities = allCapabilities
            , registeredSkipped = Set.singleton CapPrune
            }
    hspec (conformanceSpec registration)
    readIORef created `shouldReturn` 8

  -- conformanceSpec renders one describe block per capability and builds its
  -- examples from checksFor, so a unique check name lands in exactly one block.
  it "builds one block per capability from the 92 shared checks" $ do
    let checks :: Capability -> [Check (CheckpointSaver Text)]
        checks = checksFor
        capabilities = Set.toAscList allCapabilities
        names =
          concatMap
            (map checkName . checks)
            capabilities
    [capability | capability <- capabilities, not (null (checks capability))]
      `shouldBe` capabilities
    length names `shouldBe` 92
    length (nub names) `shouldBe` 92
    map checkCapability (concatMap checks capabilities)
      `shouldBe` concatMap (\capability -> replicate (length (checks capability)) capability) capabilities

-- | The in-memory saver the counting registrations use.
newTestSaver :: IO (CheckpointSaver Text)
newTestSaver =
  memoryCheckpointSaver <$> newMemorySaver checkpointSerdeConfig
