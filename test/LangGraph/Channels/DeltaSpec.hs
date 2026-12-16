module LangGraph.Channels.DeltaSpec (spec) where

import LangGraph.Channels.Delta
  ( DeltaChannel (..)
  , newDeltaChannel
  , newDeltaChannelWithFrequency
  , defaultDeltaFrequency
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The reducer that folds the writes of a step into the current value.
sumReducer :: Int -> [Int] -> Int
sumReducer acc batch = acc + sum batch

-- | A fresh delta channel over 'Int' with the sum reducer and the empty value 0.
freshChannel :: DeltaChannel Int
freshChannel = newDeltaChannel sumReducer 0

-- | The tests of the delta channel.
spec :: Spec
spec = describe "LangGraph.Channels.Delta" $ do
  describe "the default snapshot frequency" $ do
    it "is 100" $ do
      deltaFrequency freshChannel `shouldBe` 100
    it "matches the explicit frequency of 100" $ do
      newDeltaChannelWithFrequency sumReducer 0 100 `shouldBe` Right freshChannel
  describe "the snapshot frequency validation" $ do
    it "rejects a frequency of zero" $ do
      newDeltaChannelWithFrequency sumReducer 0 0
        `shouldBe` Left "snapshot_frequency must be a positive int, got 0"
    it "rejects a negative frequency" $ do
      newDeltaChannelWithFrequency sumReducer 0 (-1)
        `shouldBe` Left "snapshot_frequency must be a positive int, got -1"
  describe "a fresh channel" $ do
    it "carries the declared empty value and is empty" $ do
      deltaEmpty freshChannel `shouldBe` 0
      deltaValue freshChannel `shouldBe` Nothing
      deltaFrequency freshChannel `shouldBe` defaultDeltaFrequency
