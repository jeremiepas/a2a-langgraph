{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.UntrackedValueSpec (spec) where

import Data.Map.Strict as Map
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
import LangGraph.Channels.UntrackedValue
  ( UntrackedValue (..)
  , newUntrackedValue
  , newUntrackedValueNoGuard
  )
import LangGraph.Checkpoint.Serde.Base (SerdeType)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Errors
  ( GraphError (InvalidUpdateError)
  , LangGraphError (EmptyChannel, GraphError)
  )
import qualified LangGraph.Types as Types
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A fresh, empty untracked value channel named 'count', with the guard
--   enabled.
freshChannel :: UntrackedValue Int
freshChannel = newUntrackedValue "count"

-- | A fresh, empty untracked value channel named 'count', with the guard
--   disabled.
noGuardChannel :: UntrackedValue Int
noGuardChannel = newUntrackedValueNoGuard "count"

-- | Apply an update to a channel, failing the test on an unexpected error.
applyUpdate :: SerdeType a => UntrackedValue a -> [Types.ChannelUpdate a] -> IO (UntrackedValue a, Bool)
applyUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | The tests of the untracked value channel.
spec :: Spec
spec = describe "LangGraph.Channels.UntrackedValue" $ do
  describe "an empty channel" $ do
    it "is unavailable and fails to read" $ do
      channelAvailable freshChannel `shouldBe` False
      channelRead freshChannel `shouldBe` Left EmptyChannel
    it "tolerates an empty step without change" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
    it "has an absent stored form" $ do
      channelStored freshChannel `shouldBe` Nothing
  describe "the updates" $ do
    it "stores the last value without clearing it" $ do
      (channel, changed) <- applyUpdate freshChannel [Types.ChannelUpdateValue 3]
      changed `shouldBe` True
      channelAvailable channel `shouldBe` True
      channelRead channel `shouldBe` Right 3
      (next, nextChanged) <- applyUpdate channel [Types.ChannelUpdateValue 4]
      nextChanged `shouldBe` True
      channelAvailable next `shouldBe` True
      channelRead next `shouldBe` Right 4
    it "tolerates an empty step without clearing" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 3]
      (unchanged, changed) <- applyUpdate channel []
      changed `shouldBe` False
      channelAvailable unchanged `shouldBe` True
      channelRead unchanged `shouldBe` Right 3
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
                  "At key 'count': UntrackedValue(guard=True) can receive only one value per step. Use guard=False if you want to store any one of multiple values.")
              )
      (noGuard, changed) <-
        applyUpdate noGuardChannel [Types.ChannelUpdateValue 5, Types.ChannelUpdateOverwrite 6]
      changed `shouldBe` True
      channelRead noGuard `shouldBe` Right 6
  describe "the stored form" $ do
    it "is always absent, even with a value" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      channelStored channel `shouldBe` Nothing
    it "restores an empty channel from the checkpoint" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      channelAvailable restored `shouldBe` False
      channelRead restored `shouldBe` Left EmptyChannel
    it "keeps the key and the guard, ignoring the stored form" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      untrackedValueKey restored `shouldBe` "count"
      untrackedValueGuard restored `shouldBe` True
  describe "the defaults" $ do
    it "copies the channel, preserving the value" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let copy = channelCopy channel
      channelAvailable copy `shouldBe` True
      channelRead copy `shouldBe` Right 42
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
        `shouldBe` Right (UntrackedValue "count" (Just 2) True)
  describe "the checkpoint" $ do
    it "an untracked value does not survive a checkpoint" $ do
      let channel = newUntrackedValue "state" :: UntrackedValue (Map Text Text)
          testData :: Map Text Text = Map.fromList [("session", "test"), ("temp", "dir")]
          newData :: Map Text Text = Map.fromList [("session", "updated"), ("temp", "newdir")]
      channelRead channel `shouldBe` Left EmptyChannel
      (updated, changed) <- applyUpdate channel [Types.ChannelUpdateValue testData]
      changed `shouldBe` True
      channelRead updated `shouldBe` Right testData
      (next, nextChanged) <- applyUpdate updated [Types.ChannelUpdateValue newData]
      nextChanged `shouldBe` True
      channelRead next `shouldBe` Right newData
      channelStored next `shouldBe` Nothing
      let restored = channelRestore next (channelStored next)
      channelAvailable restored `shouldBe` False
      channelRead restored `shouldBe` Left EmptyChannel
