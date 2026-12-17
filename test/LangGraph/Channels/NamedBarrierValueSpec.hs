{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.NamedBarrierValueSpec (spec) where

import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text, pack)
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
import LangGraph.Channels.NamedBarrierValue
  ( NamedBarrierValue (..)
  , NamedBarrierValueAfterFinish (..)
  , newNamedBarrierValue
  , newNamedBarrierValueAfterFinish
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

-- | The names the barrier waits for.
barrierNames :: Set Text
barrierNames = Set.fromList ["a", "b"]

-- | A fresh, empty named barrier value channel named 'join'.
freshChannel :: NamedBarrierValue Text
freshChannel = newNamedBarrierValue "join" barrierNames

-- | Apply an update to a named barrier value channel, failing the test on an
-- unexpected error.
applyUpdate
  :: NamedBarrierValue Text -> [Types.ChannelUpdate Text] -> IO (NamedBarrierValue Text, Bool)
applyUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | Consume a named barrier value channel, failing the test on an
-- unexpected error.
consumeChannel
  :: NamedBarrierValue Text -> IO (NamedBarrierValue Text, Bool)
consumeChannel channel = case channelConsume channel of
  Right result -> return result
  Left failure -> fail $ "unexpected consume error: " ++ show failure

-- | The invalid update error that rejects a value outside the names, naming the
-- key, the value and the names.
unknownValueError :: Text -> LangGraphError
unknownValueError value =
  let message =
        "At key 'join': The channel received an unknown value: " <> pack (show value)
        <> ". Only the following values are expected: " <> pack (show barrierNames)
  in GraphError (InvalidUpdateError (withTroubleshooting InvalidConcurrentGraphUpdate message))

-- | A fresh, empty named barrier value after finish channel named 'join'.
freshAfterFinishChannel :: NamedBarrierValueAfterFinish Text
freshAfterFinishChannel = newNamedBarrierValueAfterFinish "join" barrierNames

-- | Apply an update to a named barrier value after finish channel, failing the
-- test on an unexpected error.
applyAfterFinishUpdate
  :: NamedBarrierValueAfterFinish Text -> [Types.ChannelUpdate Text] -> IO (NamedBarrierValueAfterFinish Text, Bool)
applyAfterFinishUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | Finish a named barrier value after finish channel, failing the test on an
-- unexpected error.
finishAfterFinishChannel
  :: NamedBarrierValueAfterFinish Text -> IO (NamedBarrierValueAfterFinish Text, Bool)
finishAfterFinishChannel channel = case channelFinish channel of
  Right result -> return result
  Left failure -> fail $ "unexpected finish error: " ++ show failure

-- | Consume a named barrier value after finish channel, failing the test on an
-- unexpected error.
consumeAfterFinishChannel
  :: NamedBarrierValueAfterFinish Text -> IO (NamedBarrierValueAfterFinish Text, Bool)
consumeAfterFinishChannel channel = case channelConsume channel of
  Right result -> return result
  Left failure -> fail $ "unexpected consume error: " ++ show failure

-- | The tests of the named barrier value channel.
spec :: Spec
spec = describe "LangGraph.Channels.NamedBarrierValue" $ do
  describe "an empty channel" $ do
    it "is unavailable and fails to read" $ do
      channelAvailable freshChannel `shouldBe` False
      channelRead freshChannel `shouldBe` Left EmptyChannel
    it "tolerates an empty step without change" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
    it "has an absent stored form" $ do
      channelStored freshChannel `shouldBe` Nothing
  describe "the updates" $ do
    it "the barrier opens when every name is seen and consume clears it" $ do
      (channel, firstChanged) <- applyUpdate freshChannel [Types.ChannelUpdateValue "a"]
      firstChanged `shouldBe` True
      channelAvailable channel `shouldBe` False
      channelRead channel `shouldBe` Left EmptyChannel
      (updated, changed) <- applyUpdate channel [Types.ChannelUpdateValue "b"]
      changed `shouldBe` True
      channelAvailable updated `shouldBe` True
      channelRead updated `shouldBe` Right ()
      (consumed, consumedChanged) <- consumeChannel updated
      consumedChanged `shouldBe` True
      channelAvailable consumed `shouldBe` False
      channelRead consumed `shouldBe` Left EmptyChannel
      channelStored consumed `shouldBe` Nothing
    it "records each name only once per step" $ do
      (channel, firstChanged) <- applyUpdate freshChannel [Types.ChannelUpdateValue "a", Types.ChannelUpdateValue "a"]
      firstChanged `shouldBe` True
      (updated, changed) <- applyUpdate channel [Types.ChannelUpdateValue "a"]
      changed `shouldBe` False
      channelRead updated `shouldBe` Left EmptyChannel
    it "rejects a value outside the names naming the key, value and names" $ do
      channelUpdate freshChannel [Types.ChannelUpdateValue "c"] `shouldBe`
        Left (unknownValueError "c")
      channelUpdate freshChannel [Types.ChannelUpdateOverwrite "c"] `shouldBe`
        Left (unknownValueError "c")
    it "keeps the seen names in the stored form and restores them" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue "a"]
      channelStored channel `shouldBe` Just (Set.fromList ["a"])
      let restored = channelRestore channel (channelStored channel)
      channelRead restored `shouldBe` Left EmptyChannel
      (updated, _) <- applyUpdate restored [Types.ChannelUpdateValue "b"]
      channelRead updated `shouldBe` Right ()
  describe "the defaults" $ do
    it "copies the channel independently" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue "a"]
      let copy = channelCopy channel
      (updated, _) <- applyUpdate copy [Types.ChannelUpdateValue "b"]
      channelRead channel `shouldBe` Left EmptyChannel
      channelRead updated `shouldBe` Right ()
    it "replays the writes one step at a time" $ do
      channelReplay freshChannel [Types.ChannelUpdateValue "a", Types.ChannelUpdateValue "b"]
        `shouldBe`
          Right (NamedBarrierValue "join" barrierNames (Set.fromList ["a", "b"]))
  describe "NamedBarrierValueAfterFinish" $ do
    it "the after-finish variant waits for finish and clears on consume" $ do
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue "a"]
      (updated, _) <- applyAfterFinishUpdate channel [Types.ChannelUpdateValue "b"]
      channelRead updated `shouldBe` Left EmptyChannel
      (finished, changed) <- finishAfterFinishChannel updated
      changed `shouldBe` True
      channelRead finished `shouldBe` Right ()
      (consumed, consumedChanged) <- consumeAfterFinishChannel finished
      consumedChanged `shouldBe` True
      channelRead consumed `shouldBe` Left EmptyChannel
      channelStored consumed `shouldBe` Nothing
    it "reports no change when finishing without all names or twice" $ do
      channelFinish freshAfterFinishChannel `shouldBe` Right (freshAfterFinishChannel, False)
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue "a"]
      channelFinish channel `shouldBe` Right (channel, False)
      (updated, _) <- applyAfterFinishUpdate channel [Types.ChannelUpdateValue "b"]
      (finished, firstChanged) <- finishAfterFinishChannel updated
      firstChanged `shouldBe` True
      (_, secondChanged) <- finishAfterFinishChannel finished
      secondChanged `shouldBe` False
    it "consumes without change before finish or when a name is missing" $ do
      channelConsume freshAfterFinishChannel `shouldBe` Right (freshAfterFinishChannel, False)
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue "a"]
      (_, firstChanged) <- consumeAfterFinishChannel channel
      firstChanged `shouldBe` False
      (finished, finishedChanged) <- finishAfterFinishChannel channel
      finishedChanged `shouldBe` False
      (afterConsumed, changed) <- consumeAfterFinishChannel finished
      changed `shouldBe` False
      channelRead afterConsumed `shouldBe` Left EmptyChannel
    it "stores the pair of the seen names and the finished flag and is absent when empty" $ do
      channelStored freshAfterFinishChannel `shouldBe` Nothing
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue "a"]
      channelStored channel `shouldBe` Just (Set.fromList ["a"], False)
      (updated, _) <- applyAfterFinishUpdate channel [Types.ChannelUpdateValue "b"]
      channelStored updated `shouldBe` Just (Set.fromList ["a", "b"], False)
      (finished, _) <- finishAfterFinishChannel updated
      channelStored finished `shouldBe` Just (Set.fromList ["a", "b"], True)
    it "round-trips through the stored form" $ do
      (channel, _) <- applyAfterFinishUpdate freshAfterFinishChannel [Types.ChannelUpdateValue "a"]
      (updated, _) <- applyAfterFinishUpdate channel [Types.ChannelUpdateValue "b"]
      (finished, _) <- finishAfterFinishChannel updated
      let restored = channelRestore finished (channelStored finished)
      channelRead restored `shouldBe` Right ()
      channelAvailable restored `shouldBe` True
      namedBarrierValueAfterFinishKey restored `shouldBe` "join"
