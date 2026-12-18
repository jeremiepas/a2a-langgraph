module LangGraph.Pregel.TimeoutSpec (spec) where

import LangGraph.Pregel.Timeout
import LangGraph.Types
  ( GraphError (..)
  , RefreshMode (..)
  , TimeoutPolicy (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangGraph.Pregel.Timeout" $ do
  it "a scalar timeout becomes the run timeout" $ do
    coerceTimeoutPolicy Nothing `shouldBe` Right Nothing
    coerceTimeoutPolicy (Just (TimeoutDuration 0.25))
      `shouldBe` Right (Just (TimeoutPolicy (Just 0.25) Nothing RefreshAuto))
    let idle = TimeoutPolicy Nothing (Just 1.5) RefreshAuto
    coerceTimeoutPolicy (Just (TimeoutExisting idle)) `shouldBe` Right (Just idle)

  it "a non-positive timeout is rejected" $ do
    coerceTimeoutPolicy (Just (TimeoutDuration 0))
      `shouldBe` Left (InvalidUpdateError "run_timeout must be greater than 0")
    coerceTimeoutPolicy (Just (TimeoutDuration (-1)))
      `shouldBe` Left (InvalidUpdateError "run_timeout must be greater than 0")
