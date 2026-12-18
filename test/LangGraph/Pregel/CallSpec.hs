module LangGraph.Pregel.CallSpec (spec) where

import Control.Exception (try)
import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef, newIORef, readIORef)
import LangGraph.Pregel.Call
import Test.Hspec (Spec, describe, it, shouldBe)

int :: Int -> Aeson.Value
int = Aeson.toJSON

-- | A task doubling its input.
double :: Task
double = mkTask "double" $ \v -> pure (case v of Aeson.Number n -> Aeson.Number (n * 2); _ -> v)

spec :: Spec
spec = describe "LangGraph.Pregel.Call" $ do
  it "a task is called, its future awaited and the configured name reported" $ do
    names <- newIORef []
    let stub c = do
          modifyIORef names (taskIdentifier (callTask c) :)
          newFuture (taskBody (callTask c) (callInput c))
        named = double {taskOpts = taskOptions {taskName = Just "custom_double"}}
    future <- call (Just stub) named (int 4)
    awaitFuture future >>= (`shouldBe` int 8)
    readIORef names >>= (`shouldBe` ["custom_double"])

  it "the label is the identifier when no name is given" $
    taskIdentifier double `shouldBe` "double"

  it "calling outside a graph fails" $ do
    r <- try (call Nothing double (int 1))
    case r of
      Left CallOutsideGraph -> pure ()
      Right _ -> fail "expected CallOutsideGraph"
