module LangGraph.Pregel.ReplaySpec (spec) where

import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangGraph.Channels.BinaryOperatorAggregate (BinaryOperatorAggregate, newBinaryOperatorAggregate)
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  , withAllowlist
  )
import LangGraph.Checkpoint.Memory (memoryCheckpointSaver, newMemorySaver)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig, dumpsTyped, loadsTyped, serdeTags)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types ()
import LangGraph.Errors (LangGraphError (EmptyChannel))
import LangGraph.Pregel.Graph
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop (LoopInput (..))
import LangGraph.Pregel.Replay (newReplayState, replayCheckpoint)
import LangGraph.Types (ChannelUpdate (..), StateSnapshot (..), Value)
import LangGraph.Types.Config (toCheckpointConfig)
import Control.Monad ((<=<))
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe, shouldSatisfy)

-- | The tests of the replay of an older checkpoint.
spec :: Spec
spec = describe "LangGraph.Pregel.Replay" $ do
  it "a replay reruns only the node after the checkpoint" $ do
    (graph, thread, calls) <- replayGraph
    _ <- invoke graph (defaultInvokeOptions thread) (InputValue (Aeson.toJSON (1 :: Int)))
    history <- getStateHistory graph thread defaultHistoryOptions
    beforeB <- case [s | s <- history, stateSnapshotNext s == ["node_b"]] of
      s : _ -> maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig s))
      [] -> fail "no checkpoint before node_b"
    writeIORef calls []
    result <- invoke graph (defaultInvokeOptions beforeB) NoInput
    invokeValue result `shouldBe` Aeson.toJSON ["a" :: Text, "b"]
    readIORef calls >>= (`shouldBe` ["node_b"])
    -- the replay forks: the original branch keeps its checkpoints and the fork is a new one
    after <- getStateHistory graph thread defaultHistoryOptions
    length after `shouldBe` length history + 2
    let sources = [metadataSource =<< stateSnapshotMetadata s | s <- after]
    length (filter (== Just SourceFork) sources) `shouldBe` 1
  it "two forks of the same checkpoint do not mix" $ do
    (graph, thread, _) <- replayGraph
    _ <- invoke graph (defaultInvokeOptions thread) (InputValue (Aeson.toJSON (1 :: Int)))
    history <- getStateHistory graph thread defaultHistoryOptions
    beforeB <- case [s | s <- history, stateSnapshotNext s == ["node_b"]] of
      s : _ -> maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig s))
      [] -> fail "no checkpoint before node_b"
    fork1 <- updateState graph beforeB (Just "node_a") [("value", Aeson.toJSON ["fork1" :: Text])]
    fork2 <- updateState graph beforeB (Just "node_a") [("value", Aeson.toJSON ["fork2" :: Text])]
    configCheckpoint fork1 `shouldNotBe` configCheckpoint fork2
    r1 <- invoke graph (defaultInvokeOptions fork1) NoInput
    r2 <- invoke graph (defaultInvokeOptions fork2) NoInput
    invokeValue r1 `shouldBe` Aeson.toJSON ["a" :: Text, "fork1", "b"]
    invokeValue r2 `shouldBe` Aeson.toJSON ["a" :: Text, "fork2", "b"]
    -- the original branch keeps its checkpoints
    after <- getStateHistory graph thread defaultHistoryOptions
    let ids = map (configCheckpoint <=< (toCheckpointConfig . stateSnapshotConfig))
    mapM_ (\i -> ids after `shouldSatisfy` (i `elem`)) (ids history)
  it "loads the pre-replay subgraph checkpoint on the first visit and the latest after" $ do
    (graph, _, _) <- replayGraph
    let inner = (rootConfig (ThreadId "inner")) {configNamespace = Just (CheckpointNamespace "inner")}
    _ <- invoke graph (defaultInvokeOptions inner) (InputValue (Aeson.toJSON (1 :: Int)))
    found <- saverList (pregelSaver graph) (Just inner) mempty Nothing Nothing
    tuples <- either (fail . show) pure found
    case tuples of
      newest : older : _ -> do
        replay <- newReplayState (fromMaybe (error "no id") (configCheckpoint (tupleConfig newest)))
        let ids = fmap (fmap (configCheckpoint . tupleConfig))
        first <- replayCheckpoint replay (pregelSaver graph) inner
        second <- replayCheckpoint replay (pregelSaver graph) inner
        ids (either (const Nothing) Just first) `shouldBe` Just (Just (configCheckpoint (tupleConfig older)))
        ids (either (const Nothing) Just second) `shouldBe` Just (Just (configCheckpoint (tupleConfig newest)))
      _ -> fail "expected at least two checkpoints"
  where
    -- node_a writes to value and starts node_b through the channel to_b
    replayGraph = do
      saver <- newSaver
      calls <- newIORef ([] :: [Text])
      let texts xs = Aeson.toJSON (xs :: [Text])
          node name trigger writes =
            GraphNode name [trigger] (\_ -> modifyIORef calls (<> [name]) >> pure writes)
          graph =
            Pregel
              { pregelNodes =
                  [ node "node_a" "start" [("value", texts ["a"]), ("to_b", Aeson.toJSON (1 :: Int))]
                  , node "node_b" "to_b" [("value", texts ["b"])]
                  ]
              , pregelChannels = [intChannel "start", intChannel "to_b", listChannel "value"]
              , pregelInput = SelectOne "start"
              , pregelOutput = SelectOne "value"
              , pregelSaver = saver
              , pregelEncode = encodeAny
              , pregelInterruptBefore = Nothing
              , pregelInterruptAfter = Nothing
              , pregelWriters = defaultWriters
              }
      pure (graph, rootConfig (ThreadId "replay"), calls)
    newSaver :: IO (CheckpointSaver Value)
    newSaver =
      withAllowlist (serdeTags (Proxy :: Proxy Value)) . memoryCheckpointSaver
        <$> newMemorySaver checkpointSerdeConfig
    decodeAny :: Aeson.FromJSON a => Value -> Either LangGraphError a
    decodeAny v = case Aeson.fromJSON v of
      Aeson.Success n -> Right n
      Aeson.Error _ -> Left EmptyChannel
    intChannel :: Text -> SomeChannel Value
    intChannel name =
      SomeChannel
        ChannelRestoreSpec
          { restoreName = name
          , restoreChannel = newLastValue name :: LastValue Int
          , restoreNeedsHistory = False
          , restoreDecodeStored = decodeAny
          , restoreDecodeWrite = fmap ChannelUpdateValue . decodeAny
          }
    listChannel :: Text -> SomeChannel Value
    listChannel name =
      SomeChannel
        ChannelRestoreSpec
          { restoreName = name
          , restoreChannel = newBinaryOperatorAggregate (<>) Nothing :: BinaryOperatorAggregate [Text]
          , restoreNeedsHistory = False
          , restoreDecodeStored = decodeAny
          , restoreDecodeWrite = fmap ChannelUpdateValue . decodeAny
          }
    -- the stored form of a channel is its JSON value, read back through the typed serializer
    encodeAny :: SomeChannel Value -> Maybe Value
    encodeAny (SomeChannel sp) = do
      stored <- channelStored (restoreChannel sp)
      case loadsTyped defaultSerdeConfig (dumpsTyped stored) of
        Right n -> Just (Aeson.toJSON (n :: Int))
        Left _ -> case loadsTyped defaultSerdeConfig (dumpsTyped stored) of
          Right xs -> Just (Aeson.toJSON (xs :: [Text]))
          Left _ -> Nothing
