{-# LANGUAGE OverloadedStrings #-}

module LangGraph.Pregel.DebugSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as Aeson
import Data.Foldable (toList)
import Data.IORef (newIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Checkpoint.Base
  ( CheckpointMetadata (..)
  , CheckpointSource (..)
  , MetadataValue (..)
  , PendingWrite (..)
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
import LangGraph.Pregel.Algo (PlannedTask (..), PregelTaskWrites (..))
import LangGraph.Pregel.Debug (mapDebugCheckpoint, mapDebugTaskResults, mapDebugTasks)
import LangGraph.Pregel.Graph
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop (LoopInput (..))
import LangGraph.Pregel.Node (NodeResult (..))
import LangGraph.Pregel.Runner (PregelExecutableTask (..))
import LangGraph.Types
  ( ChannelUpdate (..)
  , ConfigValue (..)
  , PregelTask (..)
  , RunConfig (..)
  , StateSnapshot (..)
  , StreamMode (..)
  , Value
  )
import LangGraph.Types.Config (defaultRunConfig)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | A task named @name@ that runs under the given configuration.
mkTask :: Text -> RunConfig -> IO PregelExecutableTask
mkTask name config = do
  writes <- newIORef []
  resuming <- newIORef False
  pure
    PregelExecutableTask
      { execTaskName = name
      , execTaskInput = Aeson.toJSON (2 :: Int)
      , execTaskProc = \input _ -> pure (NodeUpdate input)
      , execTaskWrites = writes
      , execTaskConfig = config
      , execTaskTriggers = ["input"]
      , execTaskRetryPolicies = []
      , execTaskCacheKey = Nothing
      , execTaskId = "id-" <> name
      , execTaskPath = []
      , execTaskWriters = []
      , execTaskSubgraphs = []
      , execTaskScratchpad = Nothing
      , execTaskResuming = resuming
      , execTaskInterruptContext = Nothing
      }

-- | The field of a @task@ event.
field :: Aeson.Key -> Value -> Maybe Value
field key (Aeson.Object o) = KeyMap.lookup key o
field _ _ = Nothing

-- | The tests of the debug events.
spec :: Spec
spec = describe "LangGraph.Pregel.Debug" $ do
  it "a task event carries the identifier, name, input, triggers and cleaned user metadata" $ do
    task <-
      mkTask
        "one"
        defaultRunConfig
          { configMetadata =
              Map.fromList
                [ ("user_key", MetaText "kept")
                , ("langgraph_step", MetaInt 1)
                , ("checkpoint_ns", MetaText "")
                , ("thread_id", MetaText "t")
                ]
          }
    case mapDebugTasks [task] of
      [event] -> do
        field "id" event `shouldBe` Just (Aeson.toJSON ("id-one" :: Text))
        field "name" event `shouldBe` Just (Aeson.toJSON ("one" :: Text))
        field "input" event `shouldBe` Just (Aeson.toJSON (2 :: Int))
        field "triggers" event `shouldBe` Just (Aeson.toJSON ["input" :: Text])
        field "metadata" event `shouldBe` Just (Aeson.object ["user_key" Aeson..= ("kept" :: Text)])
      other -> fail ("expected one event, got " <> show (length other))
  it "a task without user metadata has no metadata key" $ do
    task <- mkTask "one" defaultRunConfig {configMetadata = Map.fromList [("langgraph_node", MetaText "one")]}
    map (field "metadata") (mapDebugTasks [task]) `shouldBe` [Nothing]
  it "a task_result event carries identifier, name, error, output writes and interrupts" $ do
    task <- mkTask "one" defaultRunConfig
    let writes =
          [ ("output", Aeson.toJSON (4 :: Int))
          , ("other", Aeson.toJSON (9 :: Int))
          , ("__error__", Aeson.toJSON ("boom" :: Text))
          , ("__interrupt__", Aeson.toJSON [Aeson.object ["value" Aeson..= ("q" :: Text)]])
          ]
    case mapDebugTaskResults (SelectOne "output") [(task, writes)] of
      [event] -> do
        field "id" event `shouldBe` Just (Aeson.toJSON ("id-one" :: Text))
        field "name" event `shouldBe` Just (Aeson.toJSON ("one" :: Text))
        field "error" event `shouldBe` Just (Aeson.toJSON ("boom" :: Text))
        field "result" event `shouldBe` Just (Aeson.toJSON [("output" :: Text, 4 :: Int)])
        field "interrupts" event `shouldBe` Just (Aeson.toJSON [Aeson.object ["value" Aeson..= ("q" :: Text)]])
      other -> fail ("expected one event, got " <> show (length other))
  it "a task_result event without output writes has null error and result" $ do
    task <- mkTask "one" defaultRunConfig
    case mapDebugTaskResults (SelectMany ["output"]) [(task, [("other", Aeson.toJSON (1 :: Int))])] of
      [event] -> do
        field "error" event `shouldBe` Just Aeson.Null
        field "result" event `shouldBe` Just Aeson.Null
        field "interrupts" event `shouldBe` Just (Aeson.toJSON ([] :: [Int]))
      other -> fail ("expected one event, got " <> show (length other))
  it "a checkpoint event carries values, next, configs, metadata and tasks with their writes" $ do
    let planned tid name = PlannedTask tid "" (PregelTaskWrites [] name [] []) Nothing
        conf cid =
          defaultRunConfig
            { configConfigurable =
                Map.fromList [("thread_id", ConfigText "1"), ("checkpoint_ns", ConfigText ""), ("checkpoint_id", ConfigText cid)]
            }
        meta = CheckpointMetadata (Just SourceLoop) (Just 1) Map.empty Nothing Map.empty Map.empty
        pending = [PendingWrite "a" "value" (Aeson.toJSON (2 :: Int))]
        event =
          mapDebugCheckpoint
            (SelectMany ["value"])
            (conf "c2")
            (Just (conf "c1"))
            (Aeson.object ["value" Aeson..= (1 :: Int)])
            (Just meta)
            pending
            [planned "a" "one", planned "b" "two"]
        cfg cid = Aeson.object ["configurable" Aeson..= Aeson.object ["thread_id" Aeson..= ("1" :: Text), "checkpoint_ns" Aeson..= ("" :: Text), "checkpoint_id" Aeson..= (cid :: Text)]]
    field "values" event `shouldBe` Just (Aeson.object ["value" Aeson..= (1 :: Int)])
    field "next" event `shouldBe` Just (Aeson.toJSON ["two" :: Text])
    field "config" event `shouldBe` Just (cfg "c2")
    field "parent_config" event `shouldBe` Just (cfg "c1")
    (field "metadata" event >>= field "source") `shouldBe` Just (Aeson.toJSON ("loop" :: Text))
    (field "metadata" event >>= field "step") `shouldBe` Just (Aeson.toJSON (1 :: Int))
    case field "tasks" event of
      Just (Aeson.Array ts) -> do
        map (field "name") (foldr (:) [] ts) `shouldBe` map (Just . Aeson.toJSON) ["one", "two" :: Text]
        map (field "result") (foldr (:) [] ts) `shouldBe` [Just (Aeson.object ["value" Aeson..= (2 :: Int)]), Nothing]
      other -> fail ("expected tasks, got " <> show other)
  it "a hidden task produces no event" $ do
    hidden <- mkTask "hidden" defaultRunConfig {configTags = ["langsmith:hidden"]}
    shown <- mkTask "shown" defaultRunConfig
    map (field "name") (mapDebugTasks [hidden, shown]) `shouldBe` [Just (Aeson.toJSON ("shown" :: Text))]
  it "checkpoint events match the history" $ do
    saver <-
      withAllowlist (serdeTags (Proxy :: Proxy Value)) . memoryCheckpointSaver
        <$> newMemorySaver checkpointSerdeConfig
    let thread = rootConfig (ThreadId "debug-sub")
        step name from to =
          GraphNode name [from] $ \context -> pure [(to, Aeson.toJSON (readInt context from + 1))]
        graphOn names input output nodes =
          Pregel
            { pregelNodes = nodes
            , pregelChannels = map intChannel names
            , pregelInput = SelectOne input
            , pregelOutput = SelectOne output
            , pregelSaver = saver
            , pregelEncode = encodeInt
            , pregelInterruptBefore = Nothing
            , pregelInterruptAfter = Nothing
            , pregelWriters = defaultWriters
            }
        child = graphOn ["input", "mid", "output"] "input" "output" [step "inner_1" "input" "mid", step "inner_2" "mid" "output"]
        inner =
          GraphNode "inner" ["a"] $ \context -> do
            result <- runSubgraph child context (InputValue (Aeson.toJSON (readInt context "a")))
            pure [("b", invokeValue result)]
        parent =
          graphOn ["input", "a", "b", "output"] "input" "output" [step "start" "input" "a", inner, step "finish" "b" "output"]
    result <-
      streamSubgraphs parent (StreamOptions (defaultInvokeOptions thread) [StreamDebug]) (InputValue (Aeson.toJSON (2 :: Int)))
    history <- getStateHistory parent thread defaultHistoryOptions
    let payloadsOf kind =
          [ p
          | ([], StreamDebug, chunk) <- subgraphChunks result
          , field "type" chunk == Just (Aeson.toJSON (kind :: Text))
          , Just p <- [field "payload" chunk]
          ]
        events = payloadsOf "checkpoint"
        childEvents = [() | (ns, StreamDebug, _) <- subgraphChunks result, ns == ["inner"]]
    length events `shouldBe` length history
    length history `shouldBe` 4
    childEvents `shouldSatisfy` (not . null)
    length (payloadsOf "task") `shouldBe` 3
    length (payloadsOf "task_result") `shouldBe` 3
    -- events come oldest first, the history newest first
    forM_ (zip events (reverse history)) $ \(event, snap) -> do
      field "values" event `shouldBe` Just (stateSnapshotValues snap)
      field "next" event `shouldBe` Just (Aeson.toJSON (stateSnapshotNext snap))
      field "config" event `shouldBe` Just (configOf (stateSnapshotConfig snap))
      field "parent_config" event `shouldBe` Just (maybe Aeson.Null configOf (stateSnapshotParentConfig snap))
      case field "tasks" event of
        Just (Aeson.Array ts) -> do
          map (field "id") (toList ts) `shouldBe` [Just (Aeson.toJSON (pregelTaskId t)) | t <- stateSnapshotTasks snap]
          map (field "name") (toList ts) `shouldBe` [Just (Aeson.toJSON (pregelTaskName t)) | t <- stateSnapshotTasks snap]
        other -> fail ("expected tasks, got " <> show other)
  where
    readInt :: NodeContext -> Text -> Int
    readInt context name = fromMaybe 0 (nodeRead context name >>= Aeson.parseMaybe Aeson.parseJSON)
    configOf :: RunConfig -> Value
    configOf c =
      Aeson.object
        [ "configurable"
            Aeson..= Aeson.object
              [ Key.fromText k Aeson..= t
              | (k, ConfigText t) <- Map.toList (configConfigurable c)
              , k `elem` ["thread_id", "checkpoint_ns", "checkpoint_id"]
              ]
        ]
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
