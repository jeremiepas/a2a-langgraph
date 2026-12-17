{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.EphemeralValueSpec (spec) where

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
import LangGraph.Channels.EphemeralValue
  ( EphemeralValue (..)
  , newEphemeralValue
  , newEphemeralValueNoGuard
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Errors
  ( GraphError (InvalidUpdateError)
  , LangGraphError (EmptyChannel, GraphError)
  )
import qualified LangGraph.Types as Types
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A fresh, empty ephemeral value channel named 'count', with the guard
--   enabled.
freshChannel :: EphemeralValue Int
freshChannel = newEphemeralValue "count"

-- | A fresh, empty ephemeral value channel named 'count', with the guard
--   disabled.
noGuardChannel :: EphemeralValue Int
noGuardChannel = newEphemeralValueNoGuard "count"

-- | Apply an update to a channel, failing the test on an unexpected error.
applyUpdate :: EphemeralValue Int -> [Types.ChannelUpdate Int] -> IO (EphemeralValue Int, Bool)
applyUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | The tests of the ephemeral value channel.
spec :: Spec
spec = describe "LangGraph.Channels.EphemeralValue" $ do
  describe "an empty channel" $ do
    it "is unavailable and fails to read" $ do
      channelAvailable freshChannel `shouldBe` False
      channelRead freshChannel `shouldBe` Left EmptyChannel
    it "tolerates an empty step without change" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
    it "has an absent stored form" $ do
      channelStored freshChannel `shouldBe` Nothing
  describe "the updates" $ do
    it "a value lives for one step and clears on the next update" $ do
      (channel, changed) <- applyUpdate freshChannel [Types.ChannelUpdateValue 3]
      changed `shouldBe` True
      channelAvailable channel `shouldBe` True
      channelRead channel `shouldBe` Right 3
      (cleared, clearedChanged) <- applyUpdate channel []
      clearedChanged `shouldBe` True
      channelAvailable cleared `shouldBe` False
      channelRead cleared `shouldBe` Left EmptyChannel
    it "accepts an overwrite as a single write" $ do
      (channel, changed) <- applyUpdate freshChannel [Types.ChannelUpdateOverwrite 7]
      changed `shouldBe` True
      channelAvailable channel `shouldBe` True
      channelRead channel `shouldBe` Right 7
    it "the guard rejects two values and guard disabled stores the last" $ do
      channelUpdate freshChannel [Types.ChannelUpdateValue 5, Types.ChannelUpdateValue 6]
        `shouldBe`
          Left
            ( GraphError
                (InvalidUpdateError
                  "At key 'count': EphemeralValue(guard=True) can receive only one value per step. Use guard=False if you want to store any one of multiple values.")
              )
      (noGuard, changed) <-
        applyUpdate noGuardChannel [Types.ChannelUpdateValue 5, Types.ChannelUpdateOverwrite 6]
      changed `shouldBe` True
      channelRead noGuard `shouldBe` Right 6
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
        `shouldBe` Right (EphemeralValue "count" (Just 2) True)
  describe "restore" $ do
    it "restores the same value and configuration" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      ephemeralValueKey restored `shouldBe` "count"
      channelRead restored `shouldBe` Right 42
      channelAvailable restored `shouldBe` True
      channelStored restored `shouldBe` Just 42
      ephemeralValueGuard restored `shouldBe` True
    it "keeps the original unchanged after restoring and updating" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      (updated, _) <- applyUpdate restored [Types.ChannelUpdateValue 99]
      channelRead channel `shouldBe` Right 42
      channelRead updated `shouldBe` Right 99
