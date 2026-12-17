{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.DeltaSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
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
import LangGraph.Channels.Delta
  ( DeltaChannel (..)
  , newDeltaChannel
  , newDeltaChannelWithFrequency
  , defaultDeltaFrequency
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError
  , defaultSerdeConfig
  , dumpsTyped
  , loadsTyped
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types (DeltaSnapshot (..))
import LangGraph.Errors
  ( ErrorCode (InvalidConcurrentGraphUpdate)
  , GraphError (InvalidUpdateError)
  , LangGraphError (EmptyChannel, GraphError)
  , withTroubleshooting
  )
import qualified LangGraph.Types as Types
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The reducer that folds the writes of a step into the current value.
sumReducer :: Int -> [Int] -> Int
sumReducer acc batch = acc + sum batch

-- | A fresh delta channel over 'Int' with the sum reducer and the empty value 0.
freshChannel :: DeltaChannel Int
freshChannel = newDeltaChannel sumReducer 0

-- | The reducer that appends the writes of a step to the current value.
appendReducer :: [Text] -> [[Text]] -> [Text]
appendReducer acc batch = acc ++ concat batch

-- | A fresh delta channel over '[Text]' with the append reducer and the empty
--   value [].
freshTextChannel :: DeltaChannel [Text]
freshTextChannel = newDeltaChannel appendReducer []

-- | Apply an update to a text channel, failing the test on an unexpected
--   error.
applyTextUpdate
  :: DeltaChannel [Text] -> [Types.ChannelUpdate [Text]] -> IO (DeltaChannel [Text], Bool)
applyTextUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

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
    it "is unavailable until updated" $ do
      channelAvailable freshChannel `shouldBe` False
      channelRead freshChannel `shouldBe` Left EmptyChannel
  describe "the updates" $ do
    it "folds the whole batch of a step in a single reducer call" $ do
      (channel, changed) <- applyTextUpdate freshTextChannel
        [ Types.ChannelUpdateValue ["a"]
        , Types.ChannelUpdateValue ["b"]
        , Types.ChannelUpdateValue ["c"]
        ]
      changed `shouldBe` True
      channelAvailable channel `shouldBe` True
      channelRead channel `shouldBe` Right ["a", "b", "c"]
    it "folds the next step on the current value" $ do
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      (updated, changed) <- applyTextUpdate channel [Types.ChannelUpdateValue ["b"]]
      changed `shouldBe` True
      channelRead updated `shouldBe` Right ["a", "b"]
    it "tolerates an empty step without change" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      (unchanged, changed) <- applyTextUpdate channel []
      changed `shouldBe` False
      channelRead unchanged `shouldBe` Right ["a"]
    it "folds the first batch from the empty value" $ do
      (channel, changed) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      changed `shouldBe` True
      channelRead channel `shouldBe` Right ["a"]
  describe "the overwrite updates" $ do
    it "an overwrite replaces the value, drops the writes before it and ignores the writes after it" $ do
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      (updated, changed) <- applyTextUpdate
        channel
        [ Types.ChannelUpdateValue ["b"]
        , Types.ChannelUpdateOverwrite ["new"]
        , Types.ChannelUpdateValue ["c"]
        ]
      changed `shouldBe` True
      channelAvailable updated `shouldBe` True
      channelRead updated `shouldBe` Right ["new"]
    it "an overwrite makes the channel available from empty" $ do
      (channel, changed) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateOverwrite ["new"]]
      changed `shouldBe` True
      channelRead channel `shouldBe` Right ["new"]
    it "rejects two overwrites in one step with the one-overwrite rule" $ do
      channelUpdate freshTextChannel
        [ Types.ChannelUpdateOverwrite ["b"]
        , Types.ChannelUpdateOverwrite ["c"]
        ]
        `shouldBe`
          Left
            ( GraphError
                (InvalidUpdateError
                  (withTroubleshooting InvalidConcurrentGraphUpdate
                    "Can receive only one Overwrite value per super-step."))
              )
  describe "the stored form" $ do
    it "is always absent" $ do
      channelStored freshChannel `shouldBe` Nothing
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      channelStored channel `shouldBe` Nothing
    it "decodes the snapshot blob written by the checkpoint builder" $ do
      let blob = dumpsTyped (DeltaSnapshot (["a", "b"] :: [Text]))
      (loadsTyped defaultSerdeConfig blob ::
        Either SerdeError (Either [Text] (DeltaSnapshot [Text])))
        `shouldBe` Right (Right (DeltaSnapshot ["a", "b"]))
  describe "the restore" $ do
    it "restores the empty value from an absent stored form" $ do
      let restored = channelRestore freshChannel Nothing
      deltaEmpty restored `shouldBe` 0
      deltaFrequency restored `shouldBe` defaultDeltaFrequency
      channelAvailable restored `shouldBe` True
      channelRead restored `shouldBe` Right 0
    it "uses a plain value as-is" $ do
      let restored = channelRestore freshChannel (Just (Left 42))
      channelAvailable restored `shouldBe` True
      channelRead restored `shouldBe` Right 42
    it "restores a snapshot blob to its wrapped value" $ do
      let restored = channelRestore freshChannel (Just (Right (DeltaSnapshot 42)))
      channelAvailable restored `shouldBe` True
      channelRead restored `shouldBe` Right 42
    it "restores the same configuration" $ do
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      let restored = channelRestore channel (Just (Left ["b"]))
      deltaEmpty restored `shouldBe` []
      deltaFrequency restored `shouldBe` defaultDeltaFrequency
      channelRead restored `shouldBe` Right ["b"]
  describe "the defaults" $ do
    it "copies the channel, preserving the value" $ do
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      let copy = channelCopy channel
      channelRead copy `shouldBe` Right ["a"]
      (updated, _) <- applyTextUpdate copy [Types.ChannelUpdateValue ["b"]]
      channelRead channel `shouldBe` Right ["a"]
      channelRead updated `shouldBe` Right ["a", "b"]
    it "consumes the channel with no change" $ do
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      channelConsume channel `shouldBe` Right (channel, False)
    it "finishes the channel with no change" $ do
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      channelFinish channel `shouldBe` Right (channel, False)
    it "replays the writes through a single reducer call" $ do
      channelReplay freshTextChannel
        [ Types.ChannelUpdateValue ["a"]
        , Types.ChannelUpdateValue ["b"]
        ]
        `shouldBe`
          Right
            (DeltaChannel
              appendReducer
              []
              defaultDeltaFrequency
              (Just ["a", "b"]))
    it "replays the last overwrite as the new base" $ do
      channelReplay freshTextChannel
        [ Types.ChannelUpdateValue ["a"]
        , Types.ChannelUpdateOverwrite ["new"]
        , Types.ChannelUpdateValue ["b"]
        ]
        `shouldBe`
          Right
            (DeltaChannel
              appendReducer
              []
              defaultDeltaFrequency
              (Just ["new", "b"]))
    it "replays the writes oldest first through the reducer from the seed" $ do
      let seeded = channelRestore freshTextChannel (Just (Left ["seed"]))
      fmap channelRead
        ( channelReplay seeded
            [ Types.ChannelUpdateValue ["a"]
            , Types.ChannelUpdateValue ["b"]
            ]
        )
        `shouldBe` Right (Right ["seed", "a", "b"])
    it "the last overwrite of a replay is the new base" $ do
      let restored = channelRestore freshTextChannel Nothing
      fmap channelRead
        ( channelReplay restored
            [ Types.ChannelUpdateValue ["a"]
            , Types.ChannelUpdateOverwrite ["x"]
            , Types.ChannelUpdateValue ["y"]
            ]
        )
        `shouldBe` Right (Right ["x", "y"])
    it "batches two writes in one reducer call" $ do
      let batching = newDeltaChannel
            (\acc batch -> acc ++ [T.intercalate "+" (concat batch)])
            []
          seeded = channelRestore batching (Just (Left ["seed"]))
      fmap channelRead
        ( channelReplay seeded
            [ Types.ChannelUpdateValue ["a"]
            , Types.ChannelUpdateValue ["b"]
            ]
        )
        `shouldBe` Right (Right ["seed", "a+b"])
    it "replays multiple overwrites without error" $ do
      channelReplay freshTextChannel
        [ Types.ChannelUpdateOverwrite ["b"]
        , Types.ChannelUpdateOverwrite ["c"]
        ]
        `shouldBe`
          Right
            (DeltaChannel
              appendReducer
              []
              defaultDeltaFrequency
              (Just ["c"]))
    it "replays nothing and leaves the channel unchanged" $ do
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      channelReplay channel [] `shouldBe` Right channel
