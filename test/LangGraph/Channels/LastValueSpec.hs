{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.LastValueSpec (spec) where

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
import LangGraph.Channels.LastValue
  ( LastValue (..)
  , LastValueAfterFinish (..)
  , newLastValue
  , newLastValueAfterFinish
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Errors
  ( ErrorCode (InvalidConcurrentGraphUpdate)
  , GraphError (InvalidUpdateError)
  , LangGraphError (EmptyChannel, GraphError)
  , withTroubleshooting
  )
import qualified LangGraph.Types as Types
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A fresh, empty last value channel named 'count'.
freshChannel :: LastValue Int
freshChannel = newLastValue "count"

-- | Apply an update to a channel, failing the test on an unexpected error.
applyUpdate :: LastValue Int -> [Types.ChannelUpdate Int] -> IO (LastValue Int, Bool)
applyUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | A fresh, empty last value after finish channel named 'count'.
freshAfterFinishChannel :: LastValueAfterFinish Int
freshAfterFinishChannel = newLastValueAfterFinish "count"

-- | Apply an update to a last value after finish channel, failing the test on
-- an unexpected error.
applyAfterFinishUpdate
  :: LastValueAfterFinish Int -> [Types.ChannelUpdate Int] -> IO (LastValueAfterFinish Int, Bool)
applyAfterFinishUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | Finish a last value after finish channel, failing the test on an
-- unexpected error.
finishAfterFinishChannel
  :: LastValueAfterFinish Int -> IO (LastValueAfterFinish Int, Bool)
finishAfterFinishChannel channel = case channelFinish channel of
  Right result -> return result
  Left failure -> fail $ "unexpected finish error: " ++ show failure

-- | Consume a last value after finish channel, failing the test on an
-- unexpected error.
consumeAfterFinishChannel
  :: LastValueAfterFinish Int -> IO (LastValueAfterFinish Int, Bool)
consumeAfterFinishChannel channel = case channelConsume channel of
  Right result -> return result
  Left failure -> fail $ "unexpected consume error: " ++ show failure

-- | The tests of the last value channel.
spec :: Spec
spec = describe "LangGraph.Channels.LastValue" $ do
  describe "an empty channel" $ do
    it "is unavailable and fails to read" $ do
      channelAvailable freshChannel `shouldBe` False
      channelRead freshChannel `shouldBe` Left EmptyChannel
    it "tolerates an empty step without change" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
    it "has an absent stored form" $ do
      channelStored freshChannel `shouldBe` Nothing
  describe "the updates" $ do
    it "stores one value per step and round-trips through the stored form" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 3]
      (updated, changed) <- applyUpdate channel [Types.ChannelUpdateValue 4]
      changed `shouldBe` True
      channelAvailable updated `shouldBe` True
      channelRead updated `shouldBe` Right 4
      let restored = channelRestore updated (channelStored updated)
      channelRead restored `shouldBe` Right 4
    it "accepts an overwrite as a single write" $ do
      (channel, changed) <- applyUpdate freshChannel [Types.ChannelUpdateOverwrite 7]
      changed `shouldBe` True
      channelAvailable channel `shouldBe` True
      channelRead channel `shouldBe` Right 7
    it "reports an invalid update as an error naming the key and the error code" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 4]
      channelUpdate channel [Types.ChannelUpdateValue 5, Types.ChannelUpdateValue 6]
        `shouldBe`
          Left
            ( GraphError
                (InvalidUpdateError
                  (withTroubleshooting InvalidConcurrentGraphUpdate
                    "At key 'count': Can receive only one value per step. Use an Annotated key to handle multiple values."))
              )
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
        `shouldBe` Right (LastValue "count" (Just 2))
  describe "restore" $ do
    it "restores the same value and configuration" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      lastValueKey restored `shouldBe` "count"
      channelRead restored `shouldBe` Right 42
      channelAvailable restored `shouldBe` True
      channelStored restored `shouldBe` Just 42
    it "keeps the original unchanged after restoring and updating" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      (updated, _) <- applyUpdate restored [Types.ChannelUpdateValue 99]
      channelRead channel `shouldBe` Right 42
      channelRead updated `shouldBe` Right 99
  describe "LastValueAfterFinish" $ do
    it "makes a value readable only after finish and clears it on consume" $ do
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue 7]
      channelRead channel `shouldBe` Left EmptyChannel
      (finished, changed) <- finishAfterFinishChannel channel
      changed `shouldBe` True
      channelRead finished `shouldBe` Right 7
      (consumed, consumedChanged) <- consumeAfterFinishChannel finished
      consumedChanged `shouldBe` True
      channelRead consumed `shouldBe` Left EmptyChannel
    it "stores the last of several writes without an invalid-update error" $ do
      (channel, changed) <- applyAfterFinishUpdate freshAfterFinishChannel
        [ Types.ChannelUpdateValue 1
        , Types.ChannelUpdateOverwrite 2
        , Types.ChannelUpdateValue 3
        ]
      changed `shouldBe` True
      (finished, _) <- finishAfterFinishChannel channel
      channelRead finished `shouldBe` Right 3
    it "clears the finished flag when written again" $ do
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue 7]
      (finished, _) <- finishAfterFinishChannel channel
      (rewritten, changed) <- applyAfterFinishUpdate finished [Types.ChannelUpdateValue 8]
      changed `shouldBe` True
      channelRead rewritten `shouldBe` Left EmptyChannel
      (refinished, _) <- finishAfterFinishChannel rewritten
      channelRead refinished `shouldBe` Right 8
    it "leaves a finished channel unchanged on an empty update" $ do
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue 7]
      (finished, _) <- finishAfterFinishChannel channel
      (unchanged, changed) <- applyAfterFinishUpdate finished []
      changed `shouldBe` False
      unchanged `shouldBe` finished
      channelRead unchanged `shouldBe` Right 7
    it "reports no change when finishing without a value or twice" $ do
      channelFinish freshAfterFinishChannel `shouldBe` Right (freshAfterFinishChannel, False)
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue 7]
      (finished, firstChanged) <- finishAfterFinishChannel channel
      firstChanged `shouldBe` True
      (_, secondChanged) <- finishAfterFinishChannel finished
      secondChanged `shouldBe` False
    it "stores the pair of the value and the finished flag and is absent when empty" $ do
      channelStored freshAfterFinishChannel `shouldBe` Nothing
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue 7]
      channelStored channel `shouldBe` Just (7, False)
      (finished, _) <- finishAfterFinishChannel channel
      channelStored finished `shouldBe` Just (7, True)
    it "round-trips through the stored form" $ do
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue 7]
      (finished, _) <- finishAfterFinishChannel channel
      let restored = channelRestore finished (channelStored finished)
      channelRead restored `shouldBe` Right 7
      channelAvailable restored `shouldBe` True
