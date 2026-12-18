module LangGraph.Pregel.TimeoutSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (try)
import Data.Aeson qualified as Aeson
import Data.Map qualified as Map
import LangGraph.Pregel.Node
  ( Node (..)
  , NodeChannels (..)
  , NodeResult (..)
  , mkNode
  , runNodeAttempt
  )
import LangGraph.Pregel.Timeout
import LangGraph.Types
  ( GraphError (..)
  , RefreshMode (..)
  , TimeoutKind (..)
  , TimeoutPolicy (..)
  )
import LangGraph.Types.Config (defaultRunConfig)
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

  it "an expired attempt is a node timeout" $ do
    let slow =
          (mkNode "aslow" (NodeSingle "input") ["input"] $ \_ _ -> do
            threadDelay 1000000
            pure (NodeUpdate Aeson.Null))
            { nodeTimeout = Just (TimeoutPolicy Nothing (Just 0.05) RefreshAuto)
            }
    result <-
      try (runNodeAttempt slow (Map.fromList [("input", Aeson.Null)]) defaultRunConfig)
    result `shouldBe` Left (NodeTimeoutError "aslow" 0.05 TimeoutIdle)
