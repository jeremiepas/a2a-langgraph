module LangGraph.Types.TypesSpec (spec) where

import Data.Aeson (decode, toJSON)
import Data.List (nub)
import LangGraph.Types
  (Durability (DurabilityAsync, DurabilityExit, DurabilitySync),
   StreamMode (StreamCheckpoints, StreamCustom, StreamDebug, StreamMessages, StreamTasks,
     StreamTools, StreamUpdates, StreamValues),
   Value,
   defaultDurability)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the shared types of the LangGraph graph.
spec :: Spec
spec = describe "LangGraph.Types" $ do
  describe "Value" $ do
    it "is an alias of Data.Aeson.Value" $ do
      let value :: Value = toJSON (1 :: Int)
      value `shouldBe` toJSON (1 :: Int)
      decode "1" `shouldBe` Just value
  describe "StreamMode" $ do
    it "enumerates the eight distinct stream modes in the Python order" $ do
      let modes :: [StreamMode] = [minBound .. maxBound]
      length modes `shouldBe` 8
      nub modes `shouldBe` modes
      modes `shouldBe`
        [ StreamValues
        , StreamUpdates
        , StreamCheckpoints
        , StreamTasks
        , StreamDebug
        , StreamMessages
        , StreamCustom
        , StreamTools
        ]
  describe "Durability" $ do
    it "enumerates the three distinct durability modes in the Python order" $ do
      let durabilities :: [Durability] = [minBound .. maxBound]
      length durabilities `shouldBe` 3
      nub durabilities `shouldBe` durabilities
      durabilities `shouldBe` [DurabilitySync, DurabilityAsync, DurabilityExit]
    it "defaults to the async durability" $ do
      defaultDurability `shouldBe` DurabilityAsync
