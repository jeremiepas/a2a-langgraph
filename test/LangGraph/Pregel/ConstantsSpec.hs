module LangGraph.Pregel.ConstantsSpec (spec) where

import Data.Set qualified as Set
import Data.Text (Text)
import LangGraph.Pregel.Constants
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests that each constant renders its Python value and that the name sets hold the documented members.
spec :: Spec
spec = describe "LangGraph.Pregel.Constants" $ do
  it "renders the Python value of each constant" $
    mapM_
      (\(name, actual, expected) -> (name, actual) `shouldBe` (name, expected))
      pythonValues
  it "renders the push trigger as the push marker alone" $
    pushTrigger `shouldBe` ["__pregel_push"]
  it "holds the documented reserved names" $
    reservedNames
      `shouldBe` Set.fromList
        [ "langsmith:hidden"
        , "__input__"
        , "__interrupt__"
        , "__resume__"
        , "__error__"
        , "__error_source_node__"
        , "__no_writes__"
        , "__snapshot_bumps__"
        , "__pregel_send"
        , "__pregel_read"
        , "__pregel_checkpointer"
        , "__pregel_stream"
        , "checkpoint_map"
        , "__pregel_resuming"
        , "__pregel_replay_state"
        , "__pregel_task_id"
        , "checkpoint_id"
        , "checkpoint_ns"
        , "__pregel_resume_map"
        , "__pregel_strict_resume"
        , "__pregel_push"
        , "__pregel_pull"
        , "|"
        , ":"
        , "configurable"
        ]
  it "holds the documented control writes" $
    controlWrites
      `shouldBe` Set.fromList
        ["__error__", "__error_source_node__", "__interrupt__", "__resume__"]

-- | Each constant with a label and the value the Python source gives it.
pythonValues :: [(String, Text, Text)]
pythonValues =
  [ ("startChannel", startChannel, "__start__")
  , ("endChannel", endChannel, "__end__")
  , ("hiddenTag", hiddenTag, "langsmith:hidden")
  , ("nostreamTag", nostreamTag, "nostream")
  , ("inputChannel", inputChannel, "__input__")
  , ("interruptChannel", interruptChannel, "__interrupt__")
  , ("resumeChannel", resumeChannel, "__resume__")
  , ("errorChannel", errorChannel, "__error__")
  , ("errorSourceNodeChannel", errorSourceNodeChannel, "__error_source_node__")
  , ("noWritesChannel", noWritesChannel, "__no_writes__")
  , ("tasksChannel", tasksChannel, "__pregel_tasks")
  , ("returnChannel", returnChannel, "__return__")
  , ("previousChannel", previousChannel, "__previous__")
  , ("snapshotBumpsChannel", snapshotBumpsChannel, "__snapshot_bumps__")
  , ("pushChannel", pushChannel, "__pregel_push")
  , ("pullChannel", pullChannel, "__pregel_pull")
  , ("rootChannel", rootChannel, "__root__")
  , ("overwriteKey", overwriteKey, "__overwrite__")
  , ("namespaceSeparator", namespaceSeparator, "|")
  , ("namespaceEnd", namespaceEnd, ":")
  , ("nullTaskId", nullTaskId, "00000000-0000-0000-0000-000000000000")
  , ("cacheNamespaceWrites", cacheNamespaceWrites, "__pregel_ns_writes")
  , ("configKeySend", configKeySend, "__pregel_send")
  , ("configKeyRead", configKeyRead, "__pregel_read")
  , ("configKeyReadState", configKeyReadState, "__pregel_read_state")
  , ("configKeyCall", configKeyCall, "__pregel_call")
  , ("configKeyCheckpointer", configKeyCheckpointer, "__pregel_checkpointer")
  , ("configKeyStream", configKeyStream, "__pregel_stream")
  , ("configKeyCache", configKeyCache, "__pregel_cache")
  , ("configKeyRuntime", configKeyRuntime, "__pregel_runtime")
  , ("configKeyResuming", configKeyResuming, "__pregel_resuming")
  , ("configKeyReplayState", configKeyReplayState, "__pregel_replay_state")
  , ("configKeyTaskId", configKeyTaskId, "__pregel_task_id")
  , ("configKeyThreadId", configKeyThreadId, "thread_id")
  , ("configKeyCheckpointMap", configKeyCheckpointMap, "checkpoint_map")
  , ("configKeyCheckpointId", configKeyCheckpointId, "checkpoint_id")
  , ("configKeyCheckpointNs", configKeyCheckpointNs, "checkpoint_ns")
  , ("configKeyScratchpad", configKeyScratchpad, "__pregel_scratchpad")
  , ("configKeyRunnerSubmit", configKeyRunnerSubmit, "__pregel_runner_submit")
  , ("configKeyDurability", configKeyDurability, "__pregel_durability")
  , ("configKeyResumeMap", configKeyResumeMap, "__pregel_resume_map")
  , ("configKeyStrictResume", configKeyStrictResume, "__pregel_strict_resume")
  , ("configKeyNodeError", configKeyNodeError, "__pregel_node_error")
  ]
