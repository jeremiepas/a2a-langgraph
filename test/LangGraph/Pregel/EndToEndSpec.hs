module LangGraph.Pregel.EndToEndSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Checkpoint.Base (CheckpointMetadata (..), CheckpointSaver, CheckpointSource (..), ThreadId (..), checkpointSerdeConfig, rootConfig, withAllowlist)
import LangGraph.Checkpoint.Memory (memoryCheckpointSaver, newMemorySaver)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig, dumpsTyped, loadsTyped, serdeTags)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types ()
import LangGraph.Errors (LangGraphError (EmptyChannel))
import LangGraph.Pregel.Graph
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop (LoopInput (..))
import LangGraph.Types (ChannelUpdate (..), StateSnapshot (..), StreamMode (..), Value)
import LangGraph.Types.Config (toCheckpointConfig)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The end-to-end test of a two-node graph through the public operations.
spec :: Spec
spec = describe "LangGraph.Pregel.EndToEnd" $
  it "invokes, streams, reads the history and forks a two-node graph" $ do
    saver <- newSaver
    let graph = chainGraph saver
        num n = Aeson.toJSON (n :: Int)
        thread name = rootConfig (ThreadId name)
        nodeChunk node channel n = Aeson.object [node Aeson..= Aeson.object [channel Aeson..= (n :: Int)]]
    -- invoke
    invoked <- invoke graph (defaultInvokeOptions (thread "invoke")) (InputValue (num 2))
    invokeValue invoked `shouldBe` num 4
    invokeInterrupts invoked `shouldBe` []
    -- stream with updates on a second thread
    streamed <-
      stream
        (graph {pregelOutput = SelectMany ["inbox", "output"]})
        (StreamOptions (defaultInvokeOptions (thread "stream")) [StreamUpdates])
        (InputValue (num 2))
    streamChunks streamed
      `shouldBe` [(StreamUpdates, nodeChunk "one" "inbox" 3), (StreamUpdates, nodeChunk "two" "output" 4)]
    -- history of the invoked thread, newest first
    history <- getStateHistory graph (thread "invoke") defaultHistoryOptions
    map stateSnapshotNext history `shouldBe` [[], ["two"], ["one"]]
    -- update at the checkpoint before node two, then invoke the returned configuration
    beforeTwo <- case [s | s <- history, stateSnapshotNext s == ["two"]] of
      s : _ -> maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig s))
      [] -> fail "no checkpoint before node two"
    forked <- updateState graph beforeTwo (Just "one") [("inbox", num 10)]
    updated <- getState graph forked
    fmap metadataSource (stateSnapshotMetadata updated) `shouldBe` Just (Just SourceUpdate)
    stateSnapshotNext updated `shouldBe` ["two"]
    result <- invoke graph (defaultInvokeOptions forked) NoInput
    invokeValue result `shouldBe` num 11
    -- the original branch is untouched
    original <- getState graph (thread "invoke")
    stateSnapshotValues original `shouldBe` num 4
  where
    intOf :: NodeContext -> Text -> Int
    intOf context name = fromMaybe 0 (nodeRead context name >>= Aeson.parseMaybe Aeson.parseJSON)
    newSaver :: IO (CheckpointSaver Value)
    newSaver =
      withAllowlist (serdeTags (Proxy :: Proxy Value)) . memoryCheckpointSaver
        <$> newMemorySaver checkpointSerdeConfig
    chainGraph saver =
      Pregel
        { pregelNodes =
            [ GraphNode "one" ["input"] (\c -> pure [("inbox", Aeson.toJSON (intOf c "input" + 1))])
            , GraphNode "two" ["inbox"] (\c -> pure [("output", Aeson.toJSON (intOf c "inbox" + 1))])
            ]
        , pregelChannels = map intChannel ["input", "inbox", "output"]
        , pregelInput = SelectOne "input"
        , pregelOutput = SelectOne "output"
        , pregelSaver = saver
        , pregelEncode = encodeInt
        , pregelInterruptBefore = Nothing
        , pregelInterruptAfter = Nothing
        , pregelWriters = defaultWriters
        }
    decodeInt :: Value -> Either LangGraphError Int
    decodeInt v = case Aeson.fromJSON v of
      Aeson.Success n -> Right n
      Aeson.Error _ -> Left EmptyChannel
    intChannel :: Text -> SomeChannel Value
    intChannel name =
      SomeChannel
        ChannelRestoreSpec
          { restoreName = name
          , restoreChannel = newLastValue name :: LastValue Int
          , restoreNeedsHistory = False
          , restoreDecodeStored = decodeInt
          , restoreDecodeWrite = fmap ChannelUpdateValue . decodeInt
          }
    encodeInt :: SomeChannel Value -> Maybe Value
    encodeInt (SomeChannel sp) = do
      stored <- channelStored (restoreChannel sp)
      n <- either (const Nothing) Just (loadsTyped defaultSerdeConfig (dumpsTyped stored))
      Just (Aeson.toJSON (n :: Int))
