{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.TopicSpec (spec) where

import Data.Text (Text)
import LangGraph.Channels.Base
  ( channelAvailable
  , channelCopy
  , channelConsume
  , channelFinish
  , channelRead
  , channelReplay
  , channelRestore
  , channelStored
  , channelUpdate
  )
import LangGraph.Channels.Topic
  ( Topic (..)
  , newTopic
  , newTopicAccumulate
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Errors (LangGraphError (EmptyChannel))
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A fresh, empty topic channel.
freshChannel :: Topic Text
freshChannel = newTopic

-- | A fresh, empty topic channel that accumulates values across steps.
freshAccumulateChannel :: Topic Text
freshAccumulateChannel = newTopicAccumulate

-- | Apply an update to a topic channel, failing the test on an unexpected
-- error.
applyUpdate :: Topic Text -> [[Text]] -> IO (Topic Text, Bool)
applyUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | The tests of the topic channel.
spec :: Spec
spec = describe "LangGraph.Channels.Topic" $ do
  describe "an empty channel" $ do
    it "is unavailable and fails to read" $ do
      channelAvailable freshChannel `shouldBe` False
      channelRead freshChannel `shouldBe` Left EmptyChannel
    it "tolerates an empty step without change" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
    it "has an absent stored form" $ do
      channelStored freshChannel `shouldBe` Nothing
  describe "the updates" $ do
    it "shows the last step only without accumulation and clears on an empty update" $ do
      (channel, _) <- applyUpdate freshChannel [["a"], ["b"]]
      channelRead channel `shouldBe` Right ["a", "b"]
      (next, _) <- applyUpdate channel [["c", "d"], ["d"]]
      channelRead next `shouldBe` Right ["c", "d", "d"]
      (cleared, changed) <- applyUpdate next []
      changed `shouldBe` True
      channelRead cleared `shouldBe` Left EmptyChannel
      (stillEmpty, stillChanged) <- applyUpdate cleared []
      stillChanged `shouldBe` False
      (filled, _) <- applyUpdate stillEmpty [["e"]]
      channelRead filled `shouldBe` Right ["e"]
    it "appends across steps with accumulation and the restored channel appends e" $ do
      (channel, _) <- applyUpdate freshAccumulateChannel [["a"], ["b"]]
      channelRead channel `shouldBe` Right ["a", "b"]
      (next, _) <- applyUpdate channel [["b"], ["c", "d"], ["d"]]
      channelRead next `shouldBe` Right ["a", "b", "b", "c", "d", "d"]
      (same, changed) <- applyUpdate next []
      changed `shouldBe` False
      channelRead same `shouldBe` Right ["a", "b", "b", "c", "d", "d"]
      let restored = channelRestore same (channelStored same)
      (updated, _) <- applyUpdate restored [["e"]]
      channelRead updated `shouldBe` Right ["a", "b", "b", "c", "d", "d", "e"]
  describe "the defaults" $ do
    it "copies the channel independently" $ do
      (channel, _) <- applyUpdate freshChannel [["e"]]
      let copy = channelCopy channel
      (updated, _) <- applyUpdate copy [["f"]]
      channelRead channel `shouldBe` Right ["e"]
      channelRead updated `shouldBe` Right ["f"]
    it "consumes the channel with no change" $ do
      (channel, _) <- applyUpdate freshChannel [["e"]]
      channelConsume channel `shouldBe` Right (channel, False)
    it "finishes the channel with no change" $ do
      (channel, _) <- applyUpdate freshChannel [["e"]]
      channelFinish channel `shouldBe` Right (channel, False)
    it "replays the writes one step at a time" $ do
      channelReplay freshChannel [["a"], ["b"]] `shouldBe` Right (Topic False ["b"])
      channelReplay freshAccumulateChannel [["a"], ["b"]]
        `shouldBe` Right (Topic True ["a", "b"])
  describe "restore" $ do
    it "restores the same value and the accumulate flag" $ do
      (channel, _) <- applyUpdate freshChannel [["a"]]
      let restored = channelRestore channel (channelStored channel)
      topicAccumulate restored `shouldBe` False
      channelAvailable restored `shouldBe` True
      channelRead restored `shouldBe` Right ["a"]
      channelStored restored `shouldBe` Just ["a"]
    it "restores the accumulated value and the accumulate flag" $ do
      (channel, _) <- applyUpdate freshAccumulateChannel [["a"]]
      let restored = channelRestore channel (channelStored channel)
      topicAccumulate restored `shouldBe` True
      channelAvailable restored `shouldBe` True
      channelRead restored `shouldBe` Right ["a"]
      channelStored restored `shouldBe` Just ["a"]
    it "keeps the original unchanged after restoring and updating" $ do
      (channel, _) <- applyUpdate freshAccumulateChannel [["a"]]
      let restored = channelRestore channel (channelStored channel)
      (updated, _) <- applyUpdate restored [["b"]]
      channelRead channel `shouldBe` Right ["a"]
      channelRead updated `shouldBe` Right ["a", "b"]
