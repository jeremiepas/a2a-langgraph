module LangGraph.Pregel.GraphSpec (spec) where

import Control.Exception (Exception (..), SomeException, throwIO, try)
import Data.Aeson qualified as Aeson
import LangGraph.Channels.BinaryOperatorAggregate (BinaryOperatorAggregate, newBinaryOperatorAggregate)
import LangGraph.Types (PregelTask (..), StateSnapshot (..))
import LangGraph.Types.Config (toCheckpointConfig)
import Data.Aeson.Types qualified as Aeson
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import Data.Map qualified as Map
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import LangGraph.Checkpoint.Base (CheckpointConfig (..), CheckpointMetadata (..), CheckpointSaver, CheckpointSource (..), MetadataValue (..), ThreadId (..), checkpointSerdeConfig, rootConfig, withAllowlist)
import LangGraph.Pregel.Algo (BreakpointSelector (..))
import LangGraph.Checkpoint.Memory (memoryCheckpointSaver, newMemorySaver)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig, dumpsTyped, loadsTyped, serdeTags)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types ()
import LangGraph.Errors (LangGraphError (EmptyChannel))
import LangGraph.Interrupt (interrupt)
import LangGraph.Pregel.Graph
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop (LoopInput (..))
import LangGraph.Types (ChannelUpdate (..), Interrupt (..), StreamMode (..), Value)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | The failure of the second node of the state test.
newtype ConnectionError = ConnectionError String

instance Show ConnectionError where
  show (ConnectionError m) = m

instance Exception ConnectionError

-- | The tests of the compiled graph module.
spec :: Spec
spec = describe "LangGraph.Pregel.Graph" $ do
  describe "RunStart" $ do
    it "selects the empty start when the thread has no checkpoint" $ do
      selectRunStart False False False `shouldBe` StartEmpty
      selectRunStart False True True `shouldBe` StartEmpty
    it "selects the replay start when a checkpoint identifier is addressed" $ do
      selectRunStart True True False `shouldBe` StartReplay
      selectRunStart True True True `shouldBe` StartReplay
    it "selects the resume start when the input is absent, a command or a repeated run" $
      selectRunStart True False True `shouldBe` StartResume
    it "selects the fresh start when a checkpoint exists and the input is new" $
      selectRunStart True False False `shouldBe` StartFresh
  describe "invoke" $ do
    it "the same run through invoke and through stream" $ do
      saver <- newSaver
      result <- invoke (chainGraph saver) (defaultInvokeOptions (rootConfig (ThreadId "values"))) (InputValue (Aeson.toJSON (2 :: Int)))
      invokeValue result `shouldBe` Aeson.toJSON (4 :: Int)
      invokeInterrupts result `shouldBe` []
    it "returns the chunk list for a mode other than values" $ do
      saver <- newSaver
      let options = (defaultInvokeOptions (rootConfig (ThreadId "updates"))) {invokeMode = StreamUpdates}
          graph = (chainGraph saver) {pregelOutput = SelectMany ["inbox", "output"]}
      result <- invoke graph options (InputValue (Aeson.toJSON (2 :: Int)))
      invokeValue result
        `shouldBe` Aeson.toJSON
          [ Aeson.object ["one" Aeson..= Aeson.object ["inbox" Aeson..= (3 :: Int)]]
          , Aeson.object ["two" Aeson..= Aeson.object ["output" Aeson..= (4 :: Int)]]
          ]
    it "includes the interrupts of a paused run" $ do
      saver <- newSaver
      let ask =
            GraphNode "ask" ["input"] $ \context -> do
              answer <- interrupt (nodeInterrupt context) (Aeson.String "How old are you?")
              pure [("output", answer)]
          graph = (chainGraph saver) {pregelNodes = [ask]}
      result <- invoke graph (defaultInvokeOptions (rootConfig (ThreadId "paused"))) (InputValue (Aeson.toJSON (2 :: Int)))
      map interruptValue (invokeInterrupts result) `shouldBe` [Aeson.String "How old are you?"]
  describe "stream" $ do
    it "yields one updates chunk per finished node" $ do
      saver <- newSaver
      let options = StreamOptions (defaultInvokeOptions (rootConfig (ThreadId "stream-updates"))) [StreamUpdates]
      let graph = (chainGraph saver) {pregelOutput = SelectMany ["inbox", "output"]}
      result <- stream graph options (InputValue (Aeson.toJSON (2 :: Int)))
      streamChunks result
        `shouldBe` [ (StreamUpdates, Aeson.object ["one" Aeson..= Aeson.object ["inbox" Aeson..= (3 :: Int)]])
                   , (StreamUpdates, Aeson.object ["two" Aeson..= Aeson.object ["output" Aeson..= (4 :: Int)]])
                   ]
    it "emits several modes in event order" $ do
      saver <- newSaver
      let options = StreamOptions (defaultInvokeOptions (rootConfig (ThreadId "stream-both"))) [StreamValues, StreamUpdates]
          graph = (chainGraph saver) {pregelOutput = SelectMany ["inbox", "output"]}
      result <- stream graph options (InputValue (Aeson.toJSON (2 :: Int)))
      map fst (streamChunks result) `shouldBe` [StreamUpdates, StreamValues, StreamUpdates, StreamValues]
      lookup StreamValues (reverse (streamChunks result))
        `shouldBe` Just (Aeson.object ["inbox" Aeson..= (3 :: Int), "output" Aeson..= (4 :: Int)])
  describe "getState" $
    it "the live snapshot applies the write of the finished sibling" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "state")
          num n = Aeson.toJSON (n :: Int)
          graph =
            Pregel
              { pregelNodes =
                  [ GraphNode "one" ["input"] (\_ -> pure [("value", num 2)])
                  , GraphNode "two" ["input"] (\_ -> throwIO (ConnectionError "I'm not good"))
                  ]
              , pregelChannels = [intChannel "input", additiveChannel "value"]
              , pregelInput = SelectMany ["input", "value"]
              , pregelOutput = SelectMany ["value"]
              , pregelSaver = saver
              , pregelEncode = encodeInt
              , pregelInterruptBefore = Nothing
              , pregelInterruptAfter = Nothing
              , pregelWriters = defaultWriters
              }
      failed <-
        try (invoke graph (defaultInvokeOptions thread) (InputValue (Aeson.object ["input" Aeson..= num 0, "value" Aeson..= num 1])))
          :: IO (Either SomeException InvokeResult)
      case failed of
        Left _ -> pure ()
        Right _ -> expectationFailure "the second node should fail"
      live <- getState graph thread
      stateSnapshotValues live `shouldBe` Aeson.object ["value" Aeson..= num 3]
      stateSnapshotNext live `shouldBe` ["two"]
      let byName name = [t | t <- stateSnapshotTasks live, pregelTaskName t == name]
      map pregelTaskResult (byName "one") `shouldBe` [Just (Aeson.object ["value" Aeson..= num 2])]
      map (fmap show . pregelTaskError) (byName "two") `shouldBe` [Just "I'm not good"]
      checkpointConfig <- maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig live))
      atCheckpoint <- getState graph checkpointConfig
      stateSnapshotValues atCheckpoint `shouldBe` Aeson.object ["value" Aeson..= num 1]
      stateSnapshotNext atCheckpoint `shouldBe` ["one", "two"]
  describe "getStateHistory" $
    it "a paused run has one history entry per saved checkpoint" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "history")
          num n = Aeson.toJSON (n :: Int)
          node name from to = GraphNode name [from] (\_ -> pure [(to, num 1)])
          graph =
            Pregel
              { pregelNodes =
                  [ node "start" "input" "a"
                  , node "step_1" "a" "b"
                  , node "step_2" "b" "c"
                  , node "step_3" "c" "d"
                  ]
              , pregelChannels = map intChannel ["input", "a", "b", "c", "d"]
              , pregelInput = SelectOne "input"
              , pregelOutput = SelectOne "d"
              , pregelSaver = saver
              , pregelEncode = encodeInt
              , pregelInterruptBefore = Nothing
              , pregelInterruptAfter = Just (NamedNodes ["step_1", "step_2", "step_3"])
              , pregelWriters = defaultWriters
              }
          nexts = map stateSnapshotNext
      _ <- invoke graph (defaultInvokeOptions thread) (InputValue (num 0))
      first <- getStateHistory graph thread defaultHistoryOptions
      nexts first `shouldBe` [["step_2"], ["step_1"], ["start"]]
      _ <- invoke graph (defaultInvokeOptions thread) NoInput
      second <- getStateHistory graph thread defaultHistoryOptions
      length second `shouldBe` 4
      nexts second `shouldBe` [["step_3"], ["step_2"], ["step_1"], ["start"]]
      map (fmap metadataStep . stateSnapshotMetadata) second `shouldBe` map (Just . Just) [2, 1, 0, -1]
      limited <- getStateHistory graph thread defaultHistoryOptions {historyLimit = Just 2}
      nexts limited `shouldBe` [["step_3"], ["step_2"]]
      newest <- case second of
        s : _ -> pure s
        [] -> fail "empty history"
      cursor <- maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig newest))
      older <- getStateHistory graph thread defaultHistoryOptions {historyBefore = Just cursor}
      nexts older `shouldBe` [["step_2"], ["step_1"], ["start"]]
      filtered <- getStateHistory graph thread defaultHistoryOptions {historyFilter = Map.fromList [("source", MetaText "input")]}
      nexts filtered `shouldBe` [["start"]]
  describe "updateState" $ do
    it "an update at an older checkpoint forks the run" $ do
      (graph, thread, calls) <- forkGraph
      _ <- invoke graph (defaultInvokeOptions thread) (InputValue (Aeson.toJSON (1 :: Int)))
      history <- getStateHistory graph thread defaultHistoryOptions
      beforeB <- case [s | s <- history, stateSnapshotNext s == ["node_b"]] of
        s : _ -> maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig s))
        [] -> fail "no checkpoint before node_b"
      forked <- updateState graph beforeB (Just "node_a") [("value", Aeson.toJSON ["x" :: Text])]
      updated <- getState graph forked
      fmap metadataSource (stateSnapshotMetadata updated) `shouldBe` Just (Just SourceUpdate)
      parent <- maybe (fail "no parent configuration") pure (stateSnapshotParentConfig updated >>= toCheckpointConfig)
      configCheckpoint parent `shouldBe` configCheckpoint beforeB
      stateSnapshotNext updated `shouldBe` ["node_b"]
      writeIORef calls []
      result <- invoke graph (defaultInvokeOptions forked) NoInput
      invokeValue result `shouldBe` Aeson.toJSON ["a" :: Text, "x", "b"]
      readIORef calls >>= (`shouldBe` ["node_b"])
    it "infers the last advancing node and refuses an unknown node or a missing as_node" $ do
      (graph, thread, _) <- forkGraph
      _ <- invoke graph (defaultInvokeOptions thread) (InputValue (Aeson.toJSON (1 :: Int)))
      let refused action = do
            outcome <- try action :: IO (Either SomeException CheckpointConfig)
            either (const (pure ())) (const (expectationFailure "the update should be refused")) outcome
      refused (updateState graph thread (Just "nowhere") [("value", Aeson.toJSON ["y" :: Text])])
      refused $
        bulkUpdateState
          graph
          thread
          [[StateUpdateRequest Nothing [("value", Aeson.toJSON ["y" :: Text])], StateUpdateRequest (Just "node_a") []]]
      inferred <- updateState graph thread Nothing [("value", Aeson.toJSON ["y" :: Text])]
      after <- getState graph inferred
      stateSnapshotValues after `shouldBe` Aeson.toJSON ["a" :: Text, "b", "y"]
  where
    -- node_a writes to value and starts node_b through the channel to_b, which its writers also write
    forkGraph = do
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
              , pregelWriters = \name writes -> if name == "node_a" then writes <> [("to_b", Aeson.toJSON (1 :: Int))] else writes
              }
      pure (graph, rootConfig (ThreadId "fork"), calls)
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
    decodeAny :: Aeson.FromJSON a => Value -> Either LangGraphError a
    decodeAny v = case Aeson.fromJSON v of
      Aeson.Success n -> Right n
      Aeson.Error _ -> Left EmptyChannel
    -- the stored form of any channel is its JSON value, read back through the typed serializer
    encodeAny :: SomeChannel Value -> Maybe Value
    encodeAny sp = case encodeInt sp of
      Just v -> Just v
      Nothing -> encodeTexts sp
    encodeTexts :: SomeChannel Value -> Maybe Value
    encodeTexts (SomeChannel sp) = do
      stored <- channelStored (restoreChannel sp)
      xs <- either (const Nothing) Just (loadsTyped defaultSerdeConfig (dumpsTyped stored))
      Just (Aeson.toJSON (xs :: [Text]))
    additiveChannel :: Text -> SomeChannel Value
    additiveChannel name =
      SomeChannel
        ChannelRestoreSpec
          { restoreName = name
          , restoreChannel = newBinaryOperatorAggregate (+) Nothing :: BinaryOperatorAggregate Int
          , restoreNeedsHistory = False
          , restoreDecodeStored = decodeInt
          , restoreDecodeWrite = fmap ChannelUpdateValue . decodeInt
          }
    newSaver :: IO (CheckpointSaver Value)
    newSaver =
      withAllowlist (serdeTags (Proxy :: Proxy Value)) . memoryCheckpointSaver
        <$> newMemorySaver checkpointSerdeConfig
    intOf :: NodeContext -> Text -> Int
    intOf context name = fromMaybe 0 (nodeRead context name >>= Aeson.parseMaybe Aeson.parseJSON)
    -- node one reads input and writes input plus one to inbox; node two does the same from inbox to output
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
