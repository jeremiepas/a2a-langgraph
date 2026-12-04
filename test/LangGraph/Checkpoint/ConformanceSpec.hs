module LangGraph.Checkpoint.ConformanceSpec (spec) where

import Control.Exception (Exception (..), throwIO)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Set qualified as Set
import LangGraph.Checkpoint.Conformance (conformanceSpec)
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapGetTuple, CapList, CapPrune, CapPut)
  , allCapabilities
  )
import LangGraph.Checkpoint.Conformance.Initializer
  ( CheckpointerTest (..)
  , checkpointerTest
  )
import LangGraph.Checkpoint.Conformance.Spec (Check (..), runCheck)
import Test.Hspec (Spec, describe, hspec, it, shouldBe, shouldReturn)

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
                 , Just "thrown"
                 , Just "differs"
                 ]

  it "creates one fresh saver per declared capability group" $ do
    created <- newIORef (0 :: Int)
    let registration =
          ( checkpointerTest
              "CountingSaver"
              (modifyIORef' created (+ 1) >> pure (0 :: Int))
          )
            { registeredCapabilities =
                Set.fromList [CapPut, CapGetTuple, CapList]
            , registeredSkipped = Set.empty
            }
    hspec (conformanceSpec registration)
    readIORef created `shouldReturn` 3

  it "runs the lifespan once around the whole suite" $ do
    events <- newIORef ([] :: [String])
    let lifespan = do
          modifyIORef' events (<> ["start"])
          pure (modifyIORef' events (<> ["end"]))
        registration =
          ( checkpointerTest
              "LifespanSaver"
              (modifyIORef' events (<> ["saver"]) >> pure (0 :: Int))
          )
            { registeredCapabilities =
                Set.fromList [CapPut, CapGetTuple, CapList]
            , registeredSkipped = Set.empty
            , registeredLifespan = lifespan
            }
    hspec (conformanceSpec registration)
    readIORef events
      `shouldReturn` ["start", "saver", "saver", "saver", "end"]

  it "has no block and creates no saver for a skipped capability" $ do
    created <- newIORef (0 :: Int)
    let registration =
          ( checkpointerTest
              "SkippingSaver"
              (modifyIORef' created (+ 1) >> pure (0 :: Int))
          )
            { registeredCapabilities = allCapabilities
            , registeredSkipped = Set.singleton CapPrune
            }
    hspec (conformanceSpec registration)
    readIORef created `shouldReturn` 8
