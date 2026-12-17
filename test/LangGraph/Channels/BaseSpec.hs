{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.BaseSpec (spec) where

import qualified Data.Set as Set
import Data.Text (Text)
import qualified LangGraph.Channels as Channels
import LangGraph.Channels.Base
  ( Channel
  , ChannelValue
  , ChannelUpdate
  , ChannelStored
  , channelAvailable
  , channelCopy
  , channelConsume
  , channelFinish
  , channelRead
  , channelReplay
  , channelRestore
  , channelStored
  , channelUpdate
  , matchOverwrite
  )
import LangGraph.Channels.MissingSerde (missingSerdeAccepted)
import LangGraph.Checkpoint.Serde.Base
  ( defaultSerdeConfig
  , dumpsTyped
  , loadsTyped
  )
import LangGraph.Errors (GraphError (InvalidUpdateError), LangGraphError (EmptyChannel, GraphError))
import qualified LangGraph.Types as Types
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A test channel that holds an optional integer, mirroring the interface of
--   the last-value channel.
newtype TestChannel = TestChannel (Maybe Int)
  deriving (Eq, Show)

-- | A fresh, empty test channel.
freshChannel :: TestChannel
freshChannel = TestChannel Nothing

-- | The instance of 'Channel' for the test channel.
--
-- Only the required operations are implemented; the defaults for availability,
-- copy, consume, finish and replay are used.
instance Channel TestChannel where
  type ChannelValue TestChannel = Int
  type ChannelUpdate TestChannel = Types.ChannelUpdate Int
  type ChannelStored TestChannel = Int

  channelUpdate (TestChannel current) updates = case updates of
    [] -> Right (TestChannel current, False)
    [Types.ChannelUpdateValue value] ->
      let next = Just value
       in Right (TestChannel next, current /= next)
    [Types.ChannelUpdateOverwrite value] ->
      let next = Just value
       in Right (TestChannel next, current /= next)
    _ -> Left
      ( GraphError
          (InvalidUpdateError "At key 'test': Can receive only one value per step.")
        )

  channelRead (TestChannel value) = case value of
    Just v -> Right v
    Nothing -> Left EmptyChannel

  channelStored (TestChannel value) = value

  channelRestore _ stored = TestChannel stored

-- | Apply an update to a channel, failing the test on an unexpected error.
applyUpdate :: TestChannel -> [Types.ChannelUpdate Int] -> IO (TestChannel, Bool)
applyUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | The tests of the channel interface.
spec :: Spec
spec = describe "LangGraph.Channels.Base" $ do
  describe "an empty channel" $ do
    it "is unavailable and fails to read" $ do
      channelAvailable freshChannel `shouldBe` False
      channelRead freshChannel `shouldBe` Left EmptyChannel
    it "tolerates an empty step without change" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
    it "has an absent stored form" $ do
      channelStored freshChannel `shouldBe` Nothing
  describe "an updated channel" $ do
    it "is available and reads its value" $ do
      (channel, changed) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      changed `shouldBe` True
      channelAvailable channel `shouldBe` True
      channelRead channel `shouldBe` Right 42
    it "reports no change when the value is rewritten" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      (_, changed) <- applyUpdate channel [Types.ChannelUpdateValue 42]
      changed `shouldBe` False
    it "stores the written value" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      channelStored channel `shouldBe` Just 42
    it "reports an invalid update as an error" $ do
      channelUpdate freshChannel [Types.ChannelUpdateValue 1, Types.ChannelUpdateValue 2]
        `shouldBe`
          Left
            ( GraphError
                (InvalidUpdateError
                  "At key 'test': Can receive only one value per step.")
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
        `shouldBe` Right (TestChannel (Just 2))
  describe "restore" $ do
    it "restores the same value and configuration" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      channelRead restored `shouldBe` Right 42
      channelAvailable restored `shouldBe` True
      channelStored restored `shouldBe` Just 42
    it "restores an empty channel from an absent stored form" $ do
      let restored = channelRestore freshChannel Nothing
      channelRead restored `shouldBe` Left EmptyChannel
      channelAvailable restored `shouldBe` False
      channelStored restored `shouldBe` Nothing
    it "keeps the original unchanged after restoring and updating" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      (updated, _) <- applyUpdate restored [Types.ChannelUpdateValue 99]
      channelRead channel `shouldBe` Right 42
      channelRead updated `shouldBe` Right 99
  describe "matchOverwrite" $ do
    it "matches an overwrite to its value" $ do
      matchOverwrite (Types.ChannelUpdateOverwrite (["b"] :: [Text]))
        `shouldBe`
          Just (["b"] :: [Text])
    it "matches a plain value to nothing" $ do
      matchOverwrite (Types.ChannelUpdateValue (["b"] :: [Text])) `shouldBe` Nothing
  describe "the compile check" $ do
    it "rejects a kind whose stored form has no SerdeType instance" $ do
      accepted <- missingSerdeAccepted
      accepted `shouldBe` False
  describe "the stored form" $ do
    it "is serializable and round-trips through the serializer" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let stored = channelStored channel
      case loadsTyped defaultSerdeConfig (dumpsTyped stored) of
        Right restored -> (restored :: Maybe Int) `shouldBe` Just 42
        Left failure -> fail $ "unexpected serializer error: " ++ show failure
  describe "the umbrella module" $ do
    it "re-exports the base class and the ten channel kinds" $ do
      -- The ten channel kinds are exported by the umbrella: the qualified
      -- type annotations are the compile-time check.
      let lastValue :: Channels.LastValue Int = Channels.newLastValue "count"
          lastValueAfterFinish :: Channels.LastValueAfterFinish Int =
            Channels.newLastValueAfterFinish "count"
          topic :: Channels.Topic Int = Channels.newTopic
          binaryOperatorAggregate :: Channels.BinaryOperatorAggregate Int =
            Channels.newBinaryOperatorAggregate (+) Nothing
          ephemeralValue :: Channels.EphemeralValue Int =
            Channels.newEphemeralValue "count"
          anyValue :: Channels.AnyValue Int = Channels.newAnyValue "count"
          untrackedValue :: Channels.UntrackedValue Int =
            Channels.newUntrackedValue "count"
          namedBarrierValue :: Channels.NamedBarrierValue Text =
            Channels.newNamedBarrierValue "join" (Set.singleton "a")
          namedBarrierValueAfterFinish :: Channels.NamedBarrierValueAfterFinish Text =
            Channels.newNamedBarrierValueAfterFinish "join" (Set.singleton "a")
          deltaChannel :: Channels.DeltaChannel [Int] =
            Channels.newDeltaChannel (\acc batch -> acc ++ concat batch) []
      -- The base class is exported: every kind is an instance of it, and the
      -- availability operation is read through the umbrella.
      let isAvailable :: Channels.Channel c => c -> Bool
          isAvailable = Channels.channelAvailable
      isAvailable lastValue `shouldBe` False
      isAvailable lastValueAfterFinish `shouldBe` False
      isAvailable topic `shouldBe` False
      isAvailable binaryOperatorAggregate `shouldBe` False
      isAvailable ephemeralValue `shouldBe` False
      isAvailable anyValue `shouldBe` False
      isAvailable untrackedValue `shouldBe` False
      isAvailable namedBarrierValue `shouldBe` False
      isAvailable namedBarrierValueAfterFinish `shouldBe` False
      isAvailable deltaChannel `shouldBe` False
