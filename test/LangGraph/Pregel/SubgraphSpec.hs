module LangGraph.Pregel.SubgraphSpec (spec) where

import Control.Exception (ErrorCall (..), SomeException, throwIO, try)
import Control.Monad (when)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types qualified as Aeson
import Data.Map qualified as Map
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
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
import LangGraph.Interrupt (interrupt)
import LangGraph.Pregel.Algo (BreakpointSelector (..))
import LangGraph.Pregel.Graph
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop (LoopInput (..))
import LangGraph.Types
  ( ChannelUpdate (..)
  , Command (..)
  , ConfigValue (..)
  , Goto (..)
  , Interrupt (..)
  , PregelTask (..)
  , ResumeValue (..)
  , RunConfig (..)
  , StateSnapshot (..)
  , StreamMode (..)
  , TaskState (..)
  , Value
  )
import LangGraph.Types.Config (toCheckpointConfig)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | The tests of subgraphs run as nested loops.
spec :: Spec
spec = describe "LangGraph.Pregel.Subgraph" $ do
  describe "subgraphNamespace" $
    it "gives the first call the namespace of the task and each later call a distinct level" $ do
      subgraphNamespace "inner:abc" "inner" 0 `shouldBe` "inner:abc"
      subgraphNamespace "inner:abc" "inner" 1 `shouldBe` "inner:abc|inner:1"
      subgraphNamespace "p|inner:abc" "inner" 2 `shouldBe` "p|inner:abc|inner:2"
  describe "runSubgraph" $
    it "runs a graph node as a nested loop under parent, node and task identifier" $ do
      saver <- newSaver
      seen <- newIORef ([] :: [(Text, Text)])
      let thread = rootConfig (ThreadId "sub")
          namespaceOf c = maybe "" unCheckpointNamespace (configNamespace c)
          leaf =
            GraphNode "leaf" ["input"] $ \context -> do
              config <- nodeSubgraphConfig context
              modifyIORef' seen (<> [("leaf", namespaceOf config)])
              pure [("output", Aeson.toJSON (1 :: Int))]
          child = pipeline saver [leaf]
          outer =
            GraphNode "inner" ["input"] $ \context -> do
              first <- runSubgraph child context (InputValue (Aeson.toJSON (2 :: Int)))
              second <- runSubgraph child context (InputValue (Aeson.toJSON (2 :: Int)))
              probe <- nodeSubgraphConfig context
              modifyIORef' seen (<> [("probe", namespaceOf probe)])
              pure [("output", Aeson.toJSON (child1 first + child1 second))]
          child1 r = fromMaybe 0 (Aeson.parseMaybe Aeson.parseJSON (invokeValue r)) :: Int
          parent = pipeline saver [outer]
      result <- invoke parent (defaultInvokeOptions thread) (InputValue (Aeson.toJSON (2 :: Int)))
      invokeValue result `shouldBe` Aeson.toJSON (2 :: Int)
      recorded <- readIORef seen
      let leaves = [n | ("leaf", n) <- recorded]
          probes = [n | ("probe", n) <- recorded]
      -- the first call runs under `inner:<id>`, a nested node under `inner:<id>|leaf:<id>`
      case leaves of
        [firstLeaf, secondLeaf] -> do
          let (level1, rest1) = Text.breakOn "|" firstLeaf
              (level2, rest2) = Text.breakOn "|" secondLeaf
          level1 `shouldSatisfy` Text.isPrefixOf "inner:"
          rest1 `shouldSatisfy` Text.isPrefixOf "|leaf:"
          -- the repeated call of the same task gets a distinct level
          level2 `shouldSatisfy` Text.isPrefixOf "inner:"
          rest2 `shouldSatisfy` Text.isPrefixOf "|inner:1|leaf:"
          firstLeaf `shouldSatisfy` (/= secondLeaf)
          -- the third namespace of the task shares the task prefix and takes the next index
          case probes of
            [probe] -> probe `shouldSatisfy` Text.isSuffixOf "|inner:2"
            _ -> fail "expected one probe"
          probes `shouldSatisfy` all (Text.isPrefixOf level1)
        _ -> fail "expected two leaf runs"
      -- the checkpoints of the child are saved under its own namespace, not the parent's
      case leaves of
        (firstLeaf : _) -> do
          let childNs = Text.intercalate "|" (init (Text.splitOn "|" firstLeaf))
          found <- saverGetTuple saver (thread {configNamespace = Just (CheckpointNamespace childNs)})
          case found of
            Right (Just _) -> pure ()
            _ -> fail "the child has no checkpoint under its namespace"
          rootFound <- saverGetTuple saver thread
          case rootFound of
            Right (Just _) -> pure ()
            _ -> fail "the parent has no checkpoint under the root namespace"
        [] -> fail "no leaf run"
  describe "an interrupt inside a subgraph" $
    it "is resumed by a Command on the parent and the parent completes with the answer" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "sub-interrupt")
          options = defaultInvokeOptions thread
          ask =
            GraphNode "ask" ["input"] $ \context -> do
              answer <- interrupt (nodeInterrupt context) (Aeson.String "question")
              pure [("output", answer)]
          child = pipeline saver [ask]
          inner =
            GraphNode "inner" ["input"] $ \context -> do
              result <- runSubgraph child context (InputValue (Aeson.toJSON (readInt context "input")))
              pure [("output", invokeValue result)]
          parent = pipeline saver [inner]
          resume v = InputCommand (Command Nothing Nothing (Just (ResumeOne v)) (GotoNodes []))
      first <- invoke parent options (InputValue (Aeson.toJSON (1 :: Int)))
      map interruptValue (invokeInterrupts first) `shouldBe` [Aeson.String "question"]
      done <- invoke parent options (resume (Aeson.toJSON (7 :: Int)))
      invokeInterrupts done `shouldSatisfy` null
      invokeValue done `shouldBe` Aeson.toJSON (7 :: Int)
  describe "the answer of a resume" $
    it "goes to the subgraph that takes it and not to the next question of the parent node" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "sub-answer-once")
          options = defaultInvokeOptions thread
          ask =
            GraphNode "ask" ["input"] $ \context -> do
              answer <- interrupt (nodeInterrupt context) (Aeson.String "q")
              pure [("output", answer)]
          child = pipeline saver [ask]
          inner =
            GraphNode "inner" ["input"] $ \context -> do
              _ <- runSubgraph child context (InputValue (Aeson.toJSON (readInt context "input")))
              confirmed <- interrupt (nodeInterrupt context) (Aeson.String "confirm?")
              pure [("output", confirmed)]
          parent = pipeline saver [inner]
          resume v = InputCommand (Command Nothing Nothing (Just (ResumeOne v)) (GotoNodes []))
      first <- invoke parent options (InputValue (Aeson.toJSON (1 :: Int)))
      map interruptValue (invokeInterrupts first) `shouldBe` [Aeson.String "q"]
      second <- invoke parent options (resume (Aeson.toJSON (7 :: Int)))
      map interruptValue (invokeInterrupts second) `shouldBe` [Aeson.String "confirm?"]
      third <- invoke parent options (resume (Aeson.toJSON (9 :: Int)))
      invokeInterrupts third `shouldSatisfy` null
      invokeValue third `shouldBe` Aeson.toJSON (9 :: Int)
  describe "a breakpoint inside a subgraph" $
    it "pauses the parent, and the resume of the parent runs the child node once" $ do
      saver <- newSaver
      calls <- newIORef (0 :: Int)
      let thread = rootConfig (ThreadId "sub-breakpoint")
          options = defaultInvokeOptions thread
          leaf =
            GraphNode "leaf" ["input"] $ \context -> do
              modifyIORef' calls (+ 1)
              pure [("output", Aeson.toJSON (readInt context "input" + 1))]
          child = (pipeline saver [leaf]) {pregelInterruptBefore = Just (NamedNodes ["leaf"])}
          inner =
            GraphNode "inner" ["input"] $ \context -> do
              result <- runSubgraph child context (InputValue (Aeson.toJSON (readInt context "input")))
              pure [("output", invokeValue result)]
          parent = pipeline saver [inner]
      paused <- invoke parent options (InputValue (Aeson.toJSON (1 :: Int)))
      -- the parent paused: the node did not write the partial output of the child
      readIORef calls >>= (`shouldBe` 0)
      parentState <- getState parent thread
      stateSnapshotNext parentState `shouldBe` ["inner"]
      invokeInterrupts paused `shouldSatisfy` null
      done <- invoke parent options NoInput
      readIORef calls >>= (`shouldBe` 1)
      invokeValue done `shouldBe` Aeson.toJSON (2 :: Int)
      afterState <- getState parent thread
      stateSnapshotNext afterState `shouldBe` []
  describe "a failed step of a subgraph" $
    it "reruns only the unfinished tasks of the child when the parent resumes" $ do
      saver <- newSaver
      siblingCalls <- newIORef (0 :: Int)
      failing <- newIORef True
      let thread = rootConfig (ThreadId "sub-failed-step")
          options = defaultInvokeOptions thread
          sibling =
            GraphNode "sibling" ["input"] $ \_ -> do
              modifyIORef' siblingCalls (+ 1)
              pure [("side", Aeson.toJSON (1 :: Int))]
          flaky =
            GraphNode "flaky" ["input"] $ \_ -> do
              shouldFail <- readIORef failing
              when shouldFail (throwIO (ErrorCall "not good"))
              pure [("output", Aeson.toJSON (5 :: Int))]
          child = graphOn saver ["input", "side", "output"] "input" "output" [sibling, flaky]
          inner =
            GraphNode "inner" ["input"] $ \context -> do
              result <- runSubgraph child context (InputValue (Aeson.toJSON (readInt context "input")))
              pure [("output", invokeValue result)]
          parent = pipeline saver [inner]
      failed <- try (invoke parent options (InputValue (Aeson.toJSON (1 :: Int)))) :: IO (Either SomeException InvokeResult)
      either (const True) (const False) failed `shouldBe` True
      writeIORef failing False
      done <- invoke parent options NoInput
      invokeValue done `shouldBe` Aeson.toJSON (5 :: Int)
      readIORef siblingCalls >>= (`shouldBe` 1)
  describe "a replay of a parent that ran a subgraph" $
    it "reruns the child node each time the same update configuration is invoked" $ do
      saver <- newSaver
      calls <- newIORef (0 :: Int)
      let thread = rootConfig (ThreadId "sub-replay-twice")
          step name from to delta =
            GraphNode name [from] $ \context ->
              pure [(to, Aeson.toJSON (readInt context from + delta))]
          leaf =
            GraphNode "leaf" ["input"] $ \context -> do
              modifyIORef' calls (+ 1)
              pure [("output", Aeson.toJSON (readInt context "input" + 1))]
          child = pipeline saver [leaf]
          inner =
            GraphNode "inner" ["a"] $ \context -> do
              result <- runSubgraph child context (InputValue (Aeson.toJSON (readInt context "a")))
              pure [("b", invokeValue result)]
          parent =
            graphOn saver ["input", "a", "b", "output"] "input" "output" $
              [step "start" "input" "a" 1, inner, step "finish" "b" "output" 1]
      _ <- invoke parent (defaultInvokeOptions thread) (InputValue (Aeson.toJSON (2 :: Int)))
      readIORef calls >>= (`shouldBe` 1)
      history <- getStateHistory parent thread defaultHistoryOptions
      beforeInner <- case [s | s <- history, stateSnapshotNext s == ["inner"]] of
        s : _ -> maybe (fail "no checkpoint configuration") pure (toCheckpointConfig (stateSnapshotConfig s))
        [] -> fail "no checkpoint before inner"
      forked <- updateState parent beforeInner (Just "start") [("a", Aeson.toJSON (10 :: Int))]
      first <- invoke parent (defaultInvokeOptions forked) NoInput
      invokeValue first `shouldBe` Aeson.toJSON (12 :: Int)
      readIORef calls >>= (`shouldBe` 2)
      second <- invoke parent (defaultInvokeOptions forked) NoInput
      invokeValue second `shouldBe` Aeson.toJSON (12 :: Int)
      readIORef calls >>= (`shouldBe` 3)
  describe "streamSubgraphs" $
    it "a subgraph's chunks carry the child namespace" $ do
      saver <- newSaver
      let thread = rootConfig (ThreadId "stream-sub")
          step name from to delta =
            GraphNode name [from] $ \context ->
              pure [(to, Aeson.toJSON (readInt context from + delta))]
          child =
            graphOn saver ["input", "mid", "output"] "input" "output" $
              [step "inner_1" "input" "mid" 1, step "inner_2" "mid" "output" 1]
          inner =
            GraphNode "inner" ["a"] $ \context -> do
              result <- runSubgraph child context (InputValue (Aeson.toJSON (readInt context "a")))
              pure [("b", invokeValue result)]
          parent =
            graphOn saver ["input", "a", "b", "output"] "input" "output" $
              [step "start" "input" "a" 1, inner, step "finish" "b" "output" 1]
          options = StreamOptions (defaultInvokeOptions thread) [StreamUpdates]
          -- the updates chunk reports the writes to the output channel only; a task that wrote
          -- elsewhere is reported with null
          update name value = Aeson.object [(Key.fromText name, maybe Aeson.Null (Aeson.toJSON :: Int -> Value) value)]
      result <- streamSubgraphs parent options (InputValue (Aeson.toJSON (2 :: Int)))
      subgraphChunks result
        `shouldBe` [ ([], StreamUpdates, update "start" Nothing)
                   , (["inner"], StreamUpdates, update "inner_1" Nothing)
                   , (["inner"], StreamUpdates, update "inner_2" (Just 5))
                   , ([], StreamUpdates, update "inner" Nothing)
                   , ([], StreamUpdates, update "finish" (Just 6))
                   ]
      history <- getStateHistory parent thread defaultHistoryOptions
      length history `shouldBe` 4
      -- the task that ran the subgraph carries its configuration, or with subgraphs its snapshot
      let atInner = [s | s <- history, stateSnapshotNext s == ["inner"]]
      checkpointText <- case atInner of
        [s] | Just (ConfigText c) <- Map.lookup "checkpoint_id" (configConfigurable (stateSnapshotConfig s)) -> pure c
        _ -> fail "expected one checkpoint before inner"
      let addressed = thread {configCheckpoint = Just (CheckpointId checkpointText)}
          taskOf snap = case stateSnapshotTasks snap of
            [t] -> pure t
            _ -> fail "expected one task"
          known = Map.fromList [("inner", child)]
      withConfig <- getStateWith parent (StateOptions False known) addressed >>= taskOf
      case pregelTaskState withConfig of
        Just (TaskConfig c) ->
          Map.lookup "checkpoint_ns" (configConfigurable c)
            `shouldSatisfy` \case
              Just (ConfigText n) -> Text.isPrefixOf "inner:" n
              _ -> False
        _ -> fail "expected the subgraph configuration"
      withSnapshot <- getStateWith parent (StateOptions True known) addressed >>= taskOf
      case pregelTaskState withSnapshot of
        Just (TaskSnapshot s) -> stateSnapshotValues s `shouldBe` Aeson.toJSON (5 :: Int)
        _ -> fail "expected the subgraph snapshot"
  where
    readInt :: NodeContext -> Text -> Int
    readInt context name = fromMaybe 0 (nodeRead context name >>= Aeson.parseMaybe Aeson.parseJSON)
    graphOn saver names input output nodes =
      (pipeline saver nodes)
        { pregelChannels = map intChannel names
        , pregelInput = SelectOne input
        , pregelOutput = SelectOne output
        }
    pipeline saver nodes =
      Pregel
        { pregelNodes = nodes
        , pregelChannels = map intChannel ["input", "output"]
        , pregelInput = SelectOne "input"
        , pregelOutput = SelectOne "output"
        , pregelSaver = saver
        , pregelEncode = encodeInt
        , pregelInterruptBefore = Nothing
        , pregelInterruptAfter = Nothing
        , pregelWriters = defaultWriters
        }
    newSaver :: IO (CheckpointSaver Value)
    newSaver =
      withAllowlist (serdeTags (Proxy :: Proxy Value)) . memoryCheckpointSaver
        <$> newMemorySaver checkpointSerdeConfig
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
