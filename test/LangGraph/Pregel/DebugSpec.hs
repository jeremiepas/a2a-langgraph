{-# LANGUAGE OverloadedStrings #-}

module LangGraph.Pregel.DebugSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef (newIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base (MetadataValue (..))
import LangGraph.Pregel.Debug (mapDebugTaskResults, mapDebugTasks)
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Node (NodeResult (..))
import LangGraph.Pregel.Runner (PregelExecutableTask (..))
import LangGraph.Types (RunConfig (..), Value)
import LangGraph.Types.Config (defaultRunConfig)
import Test.Hspec (Spec, describe, it, shouldBe)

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
  it "a hidden task produces no event" $ do
    hidden <- mkTask "hidden" defaultRunConfig {configTags = ["langsmith:hidden"]}
    shown <- mkTask "shown" defaultRunConfig
    map (field "name") (mapDebugTasks [hidden, shown]) `shouldBe` [Just (Aeson.toJSON ("shown" :: Text))]
