module LangGraph.Checkpoint.ConformanceSpec (spec) where

import Control.Exception (Exception (..), throwIO)
import LangGraph.Checkpoint.Conformance.Capabilities (Capability (CapPut))
import LangGraph.Checkpoint.Conformance.Spec (Check (..), runCheck)
import Test.Hspec (Spec, describe, it, shouldBe)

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
