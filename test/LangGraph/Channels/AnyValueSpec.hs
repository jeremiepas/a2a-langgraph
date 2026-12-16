{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.AnyValueSpec (spec) where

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
import LangGraph.Channels.AnyValue
  ( AnyValue (..)
  , newAnyValue
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Errors (LangGraphError (EmptyChannel))
import qualified LangGraph.Types as Types
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A fresh, empty any value channel named 'count'.
freshChannel :: AnyValue Int
freshChannel = newAnyValue "count"

-- | Apply an update to a channel, failing the test on an unexpected error.
applyUpdate :: AnyValue Int -> [Types.ChannelUpdate Int] -> IO (AnyValue Int, Bool)
applyUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | The tests of the any value channel.
spec :: Spec
spec = describe "LangGraph.Channels.AnyValue" $ do
  describe "an empty channel" $ do
    it "is unavailable and fails to read" $ do
      channelAvailable freshChannel `shouldBe` False
      channelRead freshChannel `shouldBe` Left EmptyChannel
    it "tolerates an empty step without change" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
    it "has an absent stored form" $ do
      channelStored freshChannel `shouldBe` Nothing
  describe "the updates" $ do
    it "stores the last of several values and clears on an empty update" $ do
      (channel, changed) <-
        applyUpdate freshChannel
          [ Types.ChannelUpdateValue 1
          , Types.ChannelUpdateValue 2
          , Types.ChannelUpdateValue 3
          ]
      changed `shouldBe` True
      channelAvailable channel `shouldBe` True
      channelRead channel `shouldBe` Right 3
      (cleared, clearedChanged) <- applyUpdate channel []
      clearedChanged `shouldBe` True
      channelAvailable cleared `shouldBe` False
      channelRead cleared `shouldBe` Left EmptyChannel
    it "accepts any number of values without a guard and stores the last" $ do
      (channel, changed) <-
        applyUpdate freshChannel
          [ Types.ChannelUpdateValue 1
          , Types.ChannelUpdateOverwrite 2
          , Types.ChannelUpdateValue 3
          ]
      changed `shouldBe` True
      channelAvailable channel `shouldBe` True
      channelRead channel `shouldBe` Right 3
    it "accepts an overwrite as a single write" $ do
      (channel, changed) <- applyUpdate freshChannel [Types.ChannelUpdateOverwrite 7]
      changed `shouldBe` True
      channelAvailable channel `shouldBe` True
      channelRead channel `shouldBe` Right 7
    it "an empty update reports no change when the channel is already empty" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
  describe "the stored form" $ do
    it "is the value and absent when empty" $ do
      channelStored freshChannel `shouldBe` Nothing
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 7]
      channelStored channel `shouldBe` Just 7
      (cleared, _) <- applyUpdate channel []
      channelStored cleared `shouldBe` Nothing
    it "round-trips through the stored form" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 7]
      let restored = channelRestore channel (channelStored channel)
      channelRead restored `shouldBe` Right 7
      channelAvailable restored `shouldBe` True
      channelStored restored `shouldBe` Just 7
  describe "the defaults" $ do
    it "copies the channel independently" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let copy = channelCopy channel
      (updated, _) <- applyUpdate copy [Types.ChannelUpdateValue 99]
      channelRead channel `shouldBe` Right 42
      channelRead updated `shouldBe` Right 99
    it "consumes the channel with no change" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      channelConsume channel `shouldBe` Right (channel, False)
    it "finishes the channel with no change" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      channelFinish channel `shouldBe` Right (channel, False)
    it "replays the writes one step at a time" $ do
      channelReplay freshChannel [Types.ChannelUpdateValue 1, Types.ChannelUpdateValue 2]
        `shouldBe` Right (AnyValue "count" (Just 2))
  describe "restore" $ do
    it "restores the same value and configuration" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      anyValueKey restored `shouldBe` "count"
      channelRead restored `shouldBe` Right 42
      channelAvailable restored `shouldBe` True
      channelStored restored `shouldBe` Just 42
    it "keeps the original unchanged after restoring and updating" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      (updated, _) <- applyUpdate restored [Types.ChannelUpdateValue 99]
      channelRead channel `shouldBe` Right 42
      channelRead updated `shouldBe` Right 99
