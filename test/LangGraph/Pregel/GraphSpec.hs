module LangGraph.Pregel.GraphSpec (spec) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Exception (Exception (..), SomeException, throwIO, try)
import Data.Aeson qualified as Aeson
import Data.Char (isDigit)
import Data.List (sortOn)
import LangGraph.Cache.Base (Cache (..))
import LangGraph.Cache.Key (defaultCacheKey)
import LangGraph.Channels.BinaryOperatorAggregate (BinaryOperatorAggregate, newBinaryOperatorAggregate)
import LangGraph.Pregel.Replay (newReplayState)
import LangGraph.Pregel.Write (sendValue)
import LangGraph.Retry (defaultRetryPolicy)
import LangGraph.Types
  ( CachePolicy (..)
  , Command (..)
  , Durability (..)
  , Goto (..)
  , PregelTask (..)
  , ResumeValue (..)
  , RetryPolicy (..)
  , Send (..)
  , StateSnapshot (..)
  )
import LangGraph.Types.Config (toCheckpointConfig)
import Data.Aeson.Types qualified as Aeson
import Data.Maybe (fromMaybe, isJust)
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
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
import LangGraph.Pregel.Constants (tasksChannel)
import LangGraph.Pregel.Graph
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop (LoopError (..), LoopInput (..))
import LangGraph.Types (ChannelUpdate (..), Interrupt (..), StreamMode (..), Value)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldReturn, shouldSatisfy)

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
                  , GraphNode "two" ["input"] (\_ -> threadDelay 20000 >> throwIO (ConnectionError "I'm not good"))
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
          graph = chainOfSteps saver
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
  describe "through the public API" $ do
    it "two questions in one node are answered in order" $ twoQuestions DurabilitySync
    it "two questions in one node are answered in order under durability exit" $ twoQuestions DurabilityExit
    it "a resume at an addressed checkpoint keeps the answers already given" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "addressed-resume")
          options = defaultInvokeOptions thread
          ask n c = interrupt (nodeInterrupt c) (Aeson.object ["value" Aeson..= (n :: Int)])
          textOf v = case v of
            Aeson.String t -> t
            _ -> ""
          body c = do
            a <- ask 1 c
            b <- ask 2 c
            pure [("my_key", Aeson.String (textOf a <> " " <> textOf b))]
          graph =
            mkGraph saver [GraphNode "ask" ["input"] body] [intChannel "input", textChannel "my_key"] (SelectOne "input") (SelectOne "my_key")
          asked r = map interruptValue (invokeInterrupts r)
      _ <- invoke graph options (InputValue (int 0))
      second <- invoke graph options (resumeWith (ResumeOne (Aeson.String "answer 1")))
      asked second `shouldBe` [Aeson.object ["value" Aeson..= int 2]]
      paused <- getState graph thread
      addressed <- maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig paused))
      configCheckpoint addressed `shouldSatisfy` isJust
      final <- invoke graph (defaultInvokeOptions addressed) (resumeWith (ResumeOne (Aeson.String "answer 2")))
      invokeInterrupts final `shouldSatisfy` null
      invokeValue final `shouldBe` Aeson.String "answer 1 answer 2"
    it "a resume by identifier at an addressed checkpoint answers the interrupts" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "addressed-by-id")
          options = defaultInvokeOptions thread
          asker name out = GraphNode name ["input"] $ \c -> do
            answer <- interrupt (nodeInterrupt c) (Aeson.String ("question " <> name))
            pure [(out, answer)]
          graph =
            mkGraph
              saver
              [asker "a" "out_a", asker "b" "out_b"]
              [intChannel "input", textChannel "out_a", textChannel "out_b"]
              (SelectOne "input")
              (SelectMany ["out_a", "out_b"])
      _ <- invoke graph options (InputValue (int 0))
      paused <- getState graph thread
      addressed <- maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig paused))
      let answers =
            Map.fromList
              [ (ident, Aeson.String (if interruptValue i == Aeson.String "question a" then "x" else "y"))
              | i <- stateSnapshotInterrupts paused
              , Just ident <- [interruptId i]
              ]
      Map.size answers `shouldBe` 2
      done <- invoke graph (defaultInvokeOptions addressed) (resumeWith (ResumeById answers))
      invokeValue done `shouldBe` Aeson.object ["out_a" Aeson..= ("x" :: Text), "out_b" Aeson..= ("y" :: Text)]
    it "invoking the configuration an update returned saves no fork checkpoint" $ do
      (graph, thread, _) <- forkGraph
      _ <- invoke graph (defaultInvokeOptions thread) (InputValue (Aeson.toJSON (1 :: Int)))
      history <- getStateHistory graph thread defaultHistoryOptions
      beforeB <- case [s | s <- history, stateSnapshotNext s == ["node_b"]] of
        s : _ -> maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig s))
        [] -> fail "no checkpoint before node_b"
      forked <- updateState graph beforeB (Just "node_a") [("value", Aeson.toJSON ["x" :: Text])]
      _ <- invoke graph (defaultInvokeOptions forked) NoInput
      after <- getStateHistory graph thread defaultHistoryOptions
      -- one update checkpoint, and the loop checkpoint node_b saves
      length after `shouldBe` length history + 2
      [metadataSource m | s <- after, Just m <- [stateSnapshotMetadata s]] `shouldSatisfy` notElem (Just SourceFork)
    it "a resume value that is a JSON object reaches the node" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "structured")
          approved = Aeson.object ["approved" Aeson..= True]
          approve c = do
            answer <- interrupt (nodeInterrupt c) (Aeson.String "approve?")
            -- the node reports what it received: the whole object, not a map of identifiers
            pure [("out", Aeson.String (if answer == approved then "approved" else "other"))]
          graph = mkGraph saver [GraphNode "approve" ["input"] approve] [intChannel "input", textChannel "out"] (SelectOne "input") (SelectOne "out")
      first <- invoke graph (defaultInvokeOptions thread) (InputValue (int 0))
      map interruptValue (invokeInterrupts first) `shouldBe` [Aeson.String "approve?"]
      done <- invoke graph (defaultInvokeOptions thread) (resumeWith (ResumeOne approved))
      invokeInterrupts done `shouldSatisfy` null
      invokeValue done `shouldBe` Aeson.String "approved"
    it "a node asks again until the answer is valid (through invoke)" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "age")
          options = defaultInvokeOptions thread
          ask c q = interrupt (nodeInterrupt c) (Aeson.String q)
          adult answer = case answer of
            Aeson.String t
              | not (Text.null t) && Text.all isDigit t && (read (Text.unpack t) :: Int) >= 18 -> Just (read (Text.unpack t) :: Int)
            _ -> Nothing
          settle c answer = maybe (ask c "invalid response" >>= settle c) pure (adult answer)
          nodeBody c = do
            age <- ask c "How old are you?" >>= settle c
            pure [("out", int age)]
          graph = mkGraph saver [GraphNode "node" ["input"] nodeBody] [intChannel "input", intChannel "out"] (SelectOne "input") (SelectOne "out")
          asked r = map interruptValue (invokeInterrupts r)
          reply t = invoke graph options (resumeWith (ResumeOne (Aeson.String t)))
      first <- invoke graph options (InputValue (int 0))
      asked first `shouldBe` [Aeson.String "How old are you?"]
      reply "13" >>= (`shouldBe` [Aeson.String "invalid response"]) . asked
      reply "15" >>= (`shouldBe` [Aeson.String "invalid response"]) . asked
      final <- reply "19"
      invokeValue final `shouldBe` int 19
    it "a resumed step reuses the identifier of its succeeded task" $ failedStep DurabilitySync
    it "a resumed step reuses the identifier of its succeeded task under durability exit" $ failedStep DurabilityExit
    it "two nodes that interrupt in one step give both interrupts and are resumed by identifier" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "both")
          options = defaultInvokeOptions thread
          asker name out = GraphNode name ["input"] $ \c -> do
            answer <- interrupt (nodeInterrupt c) (Aeson.String ("question " <> name))
            pure [(out, answer)]
          graph =
            mkGraph
              saver
              [asker "a" "out_a", asker "b" "out_b"]
              [intChannel "input", textChannel "out_a", textChannel "out_b"]
              (SelectOne "input")
              (SelectMany ["out_a", "out_b"])
      first <- invoke graph options (InputValue (int 0))
      let raised = sortOn fst [(interruptValue i, ident) | i <- invokeInterrupts first, Just ident <- [interruptId i]]
      map fst raised `shouldBe` [Aeson.String "question a", Aeson.String "question b"]
      bare <- try (invoke graph options (resumeWith (ResumeOne (Aeson.String "x"))))
      case bare of
        Left (LoopAmbiguousResume found) -> length found `shouldBe` 2
        Left other -> expectationFailure ("unexpected failure: " <> show other)
        Right _ -> expectationFailure "a bare resume while two interrupts wait should be refused"
      let answers = Map.fromList [(ident, Aeson.String (if v == Aeson.String "question a" then "x" else "y")) | (v, ident) <- raised]
      done <- invoke graph options (resumeWith (ResumeById answers))
      invokeValue done `shouldBe` Aeson.object ["out_a" Aeson..= ("x" :: Text), "out_b" Aeson..= ("y" :: Text)]
    it "a Send written by a node runs as a push task in the next step" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "push")
          options = defaultInvokeOptions thread
          fan = GraphNode "fan" ["input"] (\_ -> pure [(tasksChannel, sendValue (Send "worker" (int 5) Nothing))])
          worker = GraphNode "worker" [] (\c -> pure [("total", int (maybe 0 intOfValue (nodeSend c) + 1))])
          graph =
            (mkGraph saver [fan, worker] [intChannel "input", intChannel "total"] (SelectOne "input") (SelectOne "total"))
              { pregelInterruptAfter = Just (NamedNodes ["fan"])
              }
      paused <- invoke graph options (InputValue (int 0))
      invokeInterrupts paused `shouldSatisfy` null
      -- the pending Send is saved with the checkpoint, so the state names the push task
      paused' <- getState graph thread
      stateSnapshotNext paused' `shouldBe` ["worker"]
      done <- invoke graph options NoInput
      invokeValue done `shouldBe` int 6
    it "a command goto starts the named node" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "goto")
          options = defaultInvokeOptions thread
          nodeA = GraphNode "a" ["input"] (\_ -> pure [("out", int 1)])
          nodeB = GraphNode "b" ["branch:to:b"] (\_ -> pure [("out", int 99)])
          graph =
            mkGraph
              saver
              [nodeA, nodeB]
              [intChannel "input", intChannel "out", textChannel "branch:to:b"]
              (SelectOne "input")
              (SelectOne "out")
      first <- invoke graph options (InputValue (int 0))
      invokeValue first `shouldBe` int 1
      second <- invoke graph options (InputCommand (Command Nothing Nothing Nothing (GotoNodes ["b"])))
      invokeValue second `shouldBe` int 99
    it "the durability mode changes how many checkpoints a paused run keeps" $ do
      let counts durability = do
            saver <- newSaver
            let thread = rootConfig (ThreadId "durability")
                options = (defaultInvokeOptions thread) {invokeDurability = durability}
                graph = chainOfSteps saver
                count = length <$> getStateHistory graph thread defaultHistoryOptions
            _ <- invoke graph options (InputValue (int 0))
            first <- count
            _ <- invoke graph options NoInput
            second <- count
            _ <- invoke graph options NoInput
            third <- count
            pure [first, second, third]
      counts DurabilitySync `shouldReturn` [3, 4, 5]
      counts DurabilityAsync `shouldReturn` [3, 4, 5]
      counts DurabilityExit `shouldReturn` [1, 2, 3]
    it "a hidden node is left out of the updates chunks" $ do
      saver <- newSaver
      let hide n = if graphNodeName n == "one" then n {graphNodeTags = ["langsmith:hidden"]} else n
          base = chainGraph saver
          graph = base {pregelNodes = map hide (pregelNodes base), pregelOutput = SelectMany ["inbox", "output"]}
          options = StreamOptions (defaultInvokeOptions (rootConfig (ThreadId "hidden"))) [StreamUpdates]
      result <- stream graph options (InputValue (int 2))
      map snd (streamChunks result) `shouldBe` [Aeson.object ["two" Aeson..= Aeson.object ["output" Aeson..= int 4]]]
    it "streamTo hands the chunks over as the run advances" $ do
      saver <- newSaver
      seen <- newIORef []
      let graph = (chainGraph saver) {pregelOutput = SelectMany ["inbox", "output"]}
          options = StreamOptions (defaultInvokeOptions (rootConfig (ThreadId "stream-to"))) [StreamUpdates]
          sink ns mode chunk = modifyIORef seen (<> [(ns, mode, chunk)])
      interrupts <- streamTo graph options sink (InputValue (int 2))
      interrupts `shouldSatisfy` null
      readIORef seen
        `shouldReturn` [ ([], StreamUpdates, Aeson.object ["one" Aeson..= Aeson.object ["inbox" Aeson..= int 3]])
                       , ([], StreamUpdates, Aeson.object ["two" Aeson..= Aeson.object ["output" Aeson..= int 4]])
                       ]
    it "a cached node is not run again and its chunk says so" $ do
      saver <- newSaver
      cache <- newMapCache
      calls <- newIORef (0 :: Int)
      let policy = CachePolicy defaultCacheKey Nothing
          counting = GraphNode "one" ["input"] (\c -> modifyIORef calls (+ 1) >> pure [("inbox", int (intOf c "input" + 1))])
          second = GraphNode "two" ["inbox"] (\c -> pure [("output", int (intOf c "inbox" + 1))])
          graph = (chainGraph saver) {pregelNodes = [counting {graphNodeCachePolicy = Just policy}, second], pregelOutput = SelectMany ["inbox", "output"]}
          streamed name =
            stream
              graph
              (StreamOptions ((defaultInvokeOptions (rootConfig (ThreadId name))) {invokeCache = Just cache}) [StreamUpdates])
              (InputValue (int 2))
      _ <- streamed "cache-1"
      result <- streamed "cache-2"
      readIORef calls `shouldReturn` 1
      map snd (streamChunks result)
        `shouldBe` [ Aeson.object ["one" Aeson..= Aeson.object ["inbox" Aeson..= int 3], "__metadata__" Aeson..= Aeson.object ["cached" Aeson..= True]]
                   , Aeson.object ["two" Aeson..= Aeson.object ["output" Aeson..= int 4]]
                   ]
    it "a subgraph of a replayed run loads the checkpoint it had before the replayed point" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "child")
          options = defaultInvokeOptions thread
          add c = pure [("total", int (intOf c "input"))]
          child = mkGraph saver [GraphNode "add" ["input"] add] [intChannel "input", additiveChannel "total"] (SelectOne "input") (SelectOne "total")
      _ <- invoke child options (InputValue (int 2))
      _ <- invoke child options (InputValue (int 3))
      history <- getStateHistory child thread defaultHistoryOptions
      latest <- case history of
        s : _ -> maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig s))
        [] -> fail "no history"
      replay <- maybe (fail "no checkpoint identifier") newReplayState (configCheckpoint latest)
      -- the first visit starts from the checkpoint before the latest one, where the total is 2
      first <- invoke child (options {invokeReplay = Just replay}) (InputValue (int 10))
      invokeValue first `shouldBe` int 12
      -- the next visit continues from what the replay wrote
      next <- invoke child (options {invokeReplay = Just replay}) (InputValue (int 1))
      invokeValue next `shouldBe` int 13
  where
    int :: Int -> Value
    int = Aeson.toJSON
    resumeWith r = InputCommand (Command Nothing Nothing (Just r) (GotoNodes []))
    intOfValue :: Value -> Int
    intOfValue = fromMaybe 0 . Aeson.parseMaybe Aeson.parseJSON
    mkGraph :: CheckpointSaver Value -> [GraphNode] -> [SomeChannel Value] -> ChannelSelector -> ChannelSelector -> Pregel
    mkGraph saver nodes channels input output =
      Pregel
        { pregelNodes = nodes
        , pregelChannels = channels
        , pregelInput = input
        , pregelOutput = output
        , pregelSaver = saver
        , pregelEncode = encodeAny
        , pregelInterruptBefore = Nothing
        , pregelInterruptAfter = Nothing
        , pregelWriters = defaultWriters
        }
    -- a hidden start node, then three steps; a breakpoint after every visible node
    chainOfSteps saver =
      (mkGraph saver [hidden "start" "input" "a", step "step_1" "a" "b", step "step_2" "b" "c", step "step_3" "c" "d"] (map intChannel ["input", "a", "b", "c", "d"]) (SelectOne "input") (SelectOne "d"))
        {pregelInterruptAfter = Just AllNodes}
      where
        step name from to = GraphNode name [from] (\_ -> pure [(to, int 1)])
        hidden name from to = (step name from to) {graphNodeTags = ["langsmith:hidden"]}
    -- one node asks two questions; the second resume carries an update of the state
    twoQuestions durability = do
      saver <- newSaver
      let thread = rootConfig (ThreadId "two-questions")
          options = (defaultInvokeOptions thread) {invokeDurability = durability}
          ask n c = interrupt (nodeInterrupt c) (Aeson.object ["value" Aeson..= (n :: Int)])
          textOf v = case v of
            Aeson.String t -> t
            _ -> ""
          body c = do
            a <- ask 1 c
            b <- ask 2 c
            pure [("my_key", Aeson.String (textOf a <> " " <> textOf b))]
          graph =
            mkGraph
              saver
              [GraphNode "ask" ["input"] body]
              [intChannel "input", textChannel "my_key"]
              (SelectMany ["input", "my_key"])
              (SelectMany ["my_key"])
          update = Aeson.object ["my_key" Aeson..= (" foofoo " :: Text)]
          asked r = map interruptValue (invokeInterrupts r)
      first <- invoke graph options (InputValue (Aeson.object ["input" Aeson..= int 0, "my_key" Aeson..= ("DE" :: Text)]))
      asked first `shouldBe` [Aeson.object ["value" Aeson..= int 1]]
      second <- invoke graph options (InputCommand (Command Nothing (Just update) (Just (ResumeOne (Aeson.String "answer 1"))) (GotoNodes [])))
      asked second `shouldBe` [Aeson.object ["value" Aeson..= int 2]]
      final <- invoke graph options (resumeWith (ResumeOne (Aeson.String "answer 2")))
      invokeInterrupts final `shouldSatisfy` null
      invokeValue final `shouldBe` Aeson.object ["my_key" Aeson..= ("DE foofoo answer 1 answer 2" :: Text)]
    -- the failing node is listed first and retried once; its sibling still commits its write
    failedStep durability = do
      saver <- newSaver
      oneCalls <- newIORef (0 :: Int)
      twoAttempts <- newIORef (0 :: Int)
      broken <- newIORef True
      let thread = rootConfig (ThreadId "failed-step")
          options = (defaultInvokeOptions thread) {invokeDurability = durability}
          retrying = defaultRetryPolicy {retryMaxAttempts = 2, retryInitialInterval = 0.001, retryJitter = False, retryOn = const True}
          twoBody _ = do
            modifyIORef twoAttempts (+ 1)
            threadDelay 20000
            stillBroken <- readIORef broken
            if stillBroken then throwIO (ConnectionError "I'm not good") else pure [("value", int 3)]
          two = (GraphNode "two" ["input"] twoBody) {graphNodeRetryPolicies = [retrying]}
          one = GraphNode "one" ["input"] (\_ -> modifyIORef oneCalls (+ 1) >> pure [("value", int 2)])
          graph =
            mkGraph
              saver
              [two, one]
              [intChannel "input", additiveChannel "value"]
              (SelectMany ["input", "value"])
              (SelectMany ["value"])
          fails = do
            outcome <- try (invoke graph options (InputValue (Aeson.object ["input" Aeson..= int 0, "value" Aeson..= int 1]))) :: IO (Either SomeException InvokeResult)
            either (const (pure ())) (const (expectationFailure "the failing node should fail")) outcome
          idsOf live = sortOn fst [(pregelTaskName t, pregelTaskId t) | t <- stateSnapshotTasks live]
      fails
      readIORef twoAttempts >>= (`shouldBe` 2)
      live <- getState graph thread
      stateSnapshotValues live `shouldBe` Aeson.object ["value" Aeson..= int 3]
      stateSnapshotNext live `shouldBe` ["two"]
      -- a resume that fails again plans the same tasks, so the first node keeps its stored write
      stillFailing <- try (invoke graph options NoInput) :: IO (Either SomeException InvokeResult)
      either (const (pure ())) (const (expectationFailure "the node is still broken")) stillFailing
      again <- getState graph thread
      idsOf again `shouldBe` idsOf live
      writeIORef broken False
      done <- invoke graph options NoInput
      invokeValue done `shouldBe` Aeson.object ["value" Aeson..= int 6]
      readIORef oneCalls >>= (`shouldBe` 1)
    textChannel :: Text -> SomeChannel Value
    textChannel name =
      SomeChannel
        ChannelRestoreSpec
          { restoreName = name
          , restoreChannel = newBinaryOperatorAggregate (<>) Nothing :: BinaryOperatorAggregate Text
          , restoreNeedsHistory = False
          , restoreDecodeStored = decodeAny
          , restoreDecodeWrite = fmap ChannelUpdateValue . decodeAny
          }
    newMapCache :: IO (Cache [(Text, Value)])
    newMapCache = do
      store <- newIORef Map.empty
      pure
        Cache
          { cacheGet = \ks -> do
              m <- readIORef store
              pure (Right (Map.restrictKeys m (Set.fromList ks)))
          , cacheSet = \es -> modifyIORef store (Map.union (Map.map fst es)) >> pure (Right ())
          , cacheClear = const (pure (Right ()))
          }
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
    encodeAny sp = encodeInt sp <|> encodeTexts sp <|> encodeText sp <|> encodeJson sp
    encodeText :: SomeChannel Value -> Maybe Value
    encodeText (SomeChannel sp) = do
      stored <- channelStored (restoreChannel sp)
      t <- either (const Nothing) Just (loadsTyped defaultSerdeConfig (dumpsTyped stored))
      Just (Aeson.toJSON (t :: Text))
    encodeJson :: SomeChannel Value -> Maybe Value
    encodeJson (SomeChannel sp) = do
      stored <- channelStored (restoreChannel sp)
      either (const Nothing) Just (loadsTyped defaultSerdeConfig (dumpsTyped stored))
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
