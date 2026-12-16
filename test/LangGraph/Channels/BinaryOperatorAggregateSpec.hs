{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.BinaryOperatorAggregateSpec (spec) where

import Data.Map.Strict qualified as Map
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
import LangGraph.Channels.BinaryOperatorAggregate
  ( BinaryOperatorAggregate (..)
  , newBinaryOperatorAggregate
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

-- | A fresh binary operator aggregate channel over 'Int' with the empty value
--   0.
freshChannel :: BinaryOperatorAggregate Int
freshChannel = newBinaryOperatorAggregate (+) (Just 0)

-- | A fresh binary operator aggregate channel over '[Text]' with the empty
--   value [].
freshTextChannel :: BinaryOperatorAggregate [Text]
freshTextChannel = newBinaryOperatorAggregate (++) (Just [])

-- | A fresh binary operator aggregate channel over 'Int' without an empty
--   value.
freshNoEmptyChannel :: BinaryOperatorAggregate Int
freshNoEmptyChannel = newBinaryOperatorAggregate (+) Nothing

-- | Apply an update to a channel, failing the test on an unexpected error.
applyUpdate
  :: BinaryOperatorAggregate Int
     -> [Types.ChannelUpdate Int]
     -> IO (BinaryOperatorAggregate Int, Bool)
applyUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | Apply an update to a text channel, failing the test on an unexpected
--   error.
applyTextUpdate
  :: BinaryOperatorAggregate [Text]
     -> [Types.ChannelUpdate [Text]]
     -> IO (BinaryOperatorAggregate [Text], Bool)
applyTextUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | Apply an update to a map channel, failing the test on an unexpected
--   error.
applyMapUpdate
  :: BinaryOperatorAggregate (Map.Map Text Int)
     -> [Types.ChannelUpdate (Map.Map Text Int)]
     -> IO (BinaryOperatorAggregate (Map.Map Text Int), Bool)
applyMapUpdate channel updates = case channelUpdate channel updates of
  Right result -> return result
  Left failure -> fail $ "unexpected update error: " ++ show failure

-- | A fresh binary operator aggregate channel over 'Map.Map Text Int' with the
--   empty map.
freshMapChannel :: BinaryOperatorAggregate (Map.Map Text Int)
freshMapChannel =
  newBinaryOperatorAggregate
    (Map.union :: Map.Map Text Int -> Map.Map Text Int -> Map.Map Text Int)
    (Just (Map.empty :: Map.Map Text Int))

-- | The tests of the binary operator aggregate channel.
spec :: Spec
spec = describe "LangGraph.Channels.BinaryOperatorAggregate" $ do
  describe "a channel with a declared empty value" $ do
    it "starts from the declared empty value" $ do
      channelAvailable freshChannel `shouldBe` True
      channelRead freshChannel `shouldBe` Right 0
      channelStored freshChannel `shouldBe` Just 0
    it "folds with the operator across steps and round-trips the stored form" $ do
      (channel, _) <- applyUpdate
        freshChannel
        [ Types.ChannelUpdateValue 1
        , Types.ChannelUpdateValue 2
        , Types.ChannelUpdateValue 3
        ]
      channelRead channel `shouldBe` Right 6
      (updated, changed) <- applyUpdate channel [Types.ChannelUpdateValue 4]
      changed `shouldBe` True
      channelRead updated `shouldBe` Right 10
      let restored = channelRestore updated (channelStored updated)
      channelRead restored `shouldBe` Right 10
    it "folds from the empty map" $ do
      channelRead freshMapChannel `shouldBe` Right (Map.empty :: Map.Map Text Int)
      (updated, _) <- applyMapUpdate freshMapChannel [Types.ChannelUpdateValue (Map.singleton "a" 1)]
      channelRead updated `shouldBe` Right (Map.singleton "a" 1)
      (updated2, _) <- applyMapUpdate updated [Types.ChannelUpdateValue (Map.singleton "b" 2)]
      channelRead updated2 `shouldBe` Right (Map.fromList [("a", 1), ("b", 2)])
    it "tolerates an empty step without change" $ do
      channelUpdate freshChannel [] `shouldBe` Right (freshChannel, False)
  describe "a channel without an empty value" $ do
    it "is unavailable until its first update" $ do
      channelAvailable freshNoEmptyChannel `shouldBe` False
      channelRead freshNoEmptyChannel `shouldBe` Left EmptyChannel
      channelStored freshNoEmptyChannel `shouldBe` Nothing
    it "makes the first update the value instead of folding it" $ do
      (channel, changed) <- applyUpdate freshNoEmptyChannel [Types.ChannelUpdateValue 5]
      changed `shouldBe` True
      channelRead channel `shouldBe` Right 5
      (updated, _) <- applyUpdate channel [Types.ChannelUpdateValue 3]
      channelRead updated `shouldBe` Right 8
    it "stays unavailable after restoring an absent stored form" $ do
      let restored = channelRestore freshNoEmptyChannel (channelStored freshNoEmptyChannel)
      channelAvailable restored `shouldBe` False
      channelRead restored `shouldBe` Left EmptyChannel
      channelStored restored `shouldBe` Nothing
  describe "the overwrite updates" $ do
    it "an overwrite replaces the fold and drops the writes after it" $ do
      (channel, _) <- applyTextUpdate freshTextChannel [Types.ChannelUpdateValue ["a"]]
      (updated, changed) <- applyTextUpdate
        channel
        [ Types.ChannelUpdateOverwrite ["b"]
        , Types.ChannelUpdateValue ["c"]
        ]
      changed `shouldBe` True
      channelAvailable updated `shouldBe` True
      channelRead updated `shouldBe` Right ["b"]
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
  describe "the defaults" $ do
    it "copies the channel independently" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let copy = channelCopy channel
      (updated, _) <- applyUpdate copy [Types.ChannelUpdateValue 99]
      channelRead channel `shouldBe` Right 42
      channelRead updated `shouldBe` Right 141
    it "consumes the channel with no change" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      channelConsume channel `shouldBe` Right (channel, False)
    it "finishes the channel with no change" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      channelFinish channel `shouldBe` Right (channel, False)
    it "replays the writes one step at a time" $ do
      channelReplay freshChannel [Types.ChannelUpdateValue 1, Types.ChannelUpdateValue 2]
        `shouldBe` Right (BinaryOperatorAggregate (+) (Just 0) (Just 3))
  describe "restore" $ do
    it "restores the same value and configuration" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      binaryOperatorAggregateEmpty restored `shouldBe` Just 0
      channelAvailable restored `shouldBe` True
      channelRead restored `shouldBe` Right 42
      channelStored restored `shouldBe` Just 42
    it "keeps the original unchanged after restoring and updating" $ do
      (channel, _) <- applyUpdate freshChannel [Types.ChannelUpdateValue 42]
      let restored = channelRestore channel (channelStored channel)
      (updated, _) <- applyUpdate restored [Types.ChannelUpdateValue 99]
      channelRead channel `shouldBe` Right 42
      channelRead updated `shouldBe` Right 141
