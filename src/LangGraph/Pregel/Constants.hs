-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | The reserved names, markers and separators of the Pregel engine.
module LangGraph.Pregel.Constants
  ( startChannel
  , endChannel
  , hiddenTag
  , nostreamTag
  , inputChannel
  , interruptChannel
  , resumeChannel
  , errorChannel
  , errorSourceNodeChannel
  , noWritesChannel
  , tasksChannel
  , returnChannel
  , previousChannel
  , snapshotBumpsChannel
  , pushChannel
  , pullChannel
  , rootChannel
  , overwriteKey
  , namespaceSeparator
  , namespaceEnd
  , nullTaskId
  , cacheNamespaceWrites
  , pushTrigger
  , reservedNames
  , controlWrites
  , configKeySend
  , configKeyRead
  , configKeyReadState
  , configKeyCall
  , configKeyCheckpointer
  , configKeyStream
  , configKeyCache
  , configKeyRuntime
  , configKeyResuming
  , configKeyReplayState
  , configKeyTaskId
  , configKeyThreadId
  , configKeyCheckpointMap
  , configKeyCheckpointId
  , configKeyCheckpointNs
  , configKeyScratchpad
  , configKeyRunnerSubmit
  , configKeyDurability
  , configKeyResumeMap
  , configKeyStrictResume
  , configKeyNodeError
  ) where

import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)

-- | The first (maybe virtual) node of a graph, @__start__@.
startChannel :: Text
startChannel = "__start__"

-- | The last (maybe virtual) node of a graph, @__end__@.
endChannel :: Text
endChannel = "__end__"

-- | The tag that hides a node or edge from tracing and streaming, @langsmith:hidden@.
hiddenTag :: Text
hiddenTag = "langsmith:hidden"

-- | The tag that disables streaming for a chat model, @nostream@.
nostreamTag :: Text
nostreamTag = "nostream"

-- | The reserved write key of values passed as input to the graph.
inputChannel :: Text
inputChannel = "__input__"

-- | The reserved write key of dynamic interrupts raised by nodes.
interruptChannel :: Text
interruptChannel = "__interrupt__"

-- | The reserved write key of values passed to resume a node after an interrupt.
resumeChannel :: Text
resumeChannel = "__resume__"

-- | The reserved write key of errors raised by nodes.
errorChannel :: Text
errorChannel = "__error__"

-- | The reserved write key of the failed source node name of a node-level error handler.
errorSourceNodeChannel :: Text
errorSourceNodeChannel = "__error_source_node__"

-- | The marker that a node did not write anything.
noWritesChannel :: Text
noWritesChannel = "__no_writes__"

-- | The channel of the @Send@ packets returned by nodes and edges.
tasksChannel :: Text
tasksChannel = "__pregel_tasks"

-- | The write key where a task records its return value.
returnChannel :: Text
returnChannel = "__return__"

-- | The implicit branch that handles each node's control values.
previousChannel :: Text
previousChannel = "__previous__"

-- | The @versions_seen@ key of snapshot-only version bumps.
snapshotBumpsChannel :: Text
snapshotBumpsChannel = "__snapshot_bumps__"

-- | The marker of push-style tasks, those created by @Send@.
pushChannel :: Text
pushChannel = "__pregel_push"

-- | The marker of pull-style tasks, those triggered by edges.
pullChannel :: Text
pullChannel = "__pregel_pull"

-- | The single channel of a state graph whose schema has no fields.
rootChannel :: Text
rootChannel = "__root__"

-- | The dictionary key of the overwrite value, used as @{"__overwrite__": value}@.
overwriteKey :: Text
overwriteKey = "__overwrite__"

-- | The separator of the levels of a checkpoint namespace.
namespaceSeparator :: Text
namespaceSeparator = "|"

-- | The separator of the namespace and the task identifier in one level.
namespaceEnd :: Text
namespaceEnd = ":"

-- | The task identifier of the writes that no task owns.
nullTaskId :: Text
nullTaskId = "00000000-0000-0000-0000-000000000000"

-- | The cache namespace of node writes.
cacheNamespaceWrites :: Text
cacheNamespaceWrites = "__pregel_ns_writes"

-- | The triggers of a push task: the push marker alone.
pushTrigger :: [Text]
pushTrigger = [pushChannel]

-- | The reserved names, which a graph cannot use as a channel or node name.
reservedNames :: Set Text
reservedNames =
  Set.fromList
    [ hiddenTag
    , inputChannel
    , interruptChannel
    , resumeChannel
    , errorChannel
    , errorSourceNodeChannel
    , noWritesChannel
    , snapshotBumpsChannel
    , configKeySend
    , configKeyRead
    , configKeyCheckpointer
    , configKeyStream
    , configKeyCheckpointMap
    , configKeyResuming
    , configKeyReplayState
    , configKeyTaskId
    , configKeyCheckpointId
    , configKeyCheckpointNs
    , configKeyResumeMap
    , configKeyStrictResume
    , pushChannel
    , pullChannel
    , namespaceSeparator
    , namespaceEnd
    , "configurable"
    ]

-- | The control writes: error, error source, interrupt and resume.
controlWrites :: Set Text
controlWrites =
  Set.fromList [errorChannel, errorSourceNodeChannel, interruptChannel, resumeChannel]

-- | The configurable key of the write function.
configKeySend :: Text
configKeySend = "__pregel_send"

-- | The configurable key of the read function.
configKeyRead :: Text
configKeyRead = "__pregel_read"

-- | The configurable key of the state as an edge hands it to a node.
configKeyReadState :: Text
configKeyReadState = "__pregel_read_state"

-- | The configurable key of the call function.
configKeyCall :: Text
configKeyCall = "__pregel_call"

-- | The configurable key of the checkpoint saver handed to child graphs.
configKeyCheckpointer :: Text
configKeyCheckpointer = "__pregel_checkpointer"

-- | The configurable key of the stream handed to child graphs.
configKeyStream :: Text
configKeyStream = "__pregel_stream"

-- | The configurable key of the cache made available to subgraphs.
configKeyCache :: Text
configKeyCache = "__pregel_cache"

-- | The configurable key of the runtime.
configKeyRuntime :: Text
configKeyRuntime = "__pregel_runtime"

-- | The configurable key telling subgraphs to resume from a previous checkpoint.
configKeyResuming :: Text
configKeyResuming = "__pregel_resuming"

-- | The configurable key of the replay state.
configKeyReplayState :: Text
configKeyReplayState = "__pregel_replay_state"

-- | The configurable key of the current task identifier.
configKeyTaskId :: Text
configKeyTaskId = "__pregel_task_id"

-- | The configurable key of the thread identifier.
configKeyThreadId :: Text
configKeyThreadId = "thread_id"

-- | The configurable key of the map from checkpoint namespace to checkpoint identifier.
configKeyCheckpointMap :: Text
configKeyCheckpointMap = "checkpoint_map"

-- | The configurable key of the current checkpoint identifier.
configKeyCheckpointId :: Text
configKeyCheckpointId = "checkpoint_id"

-- | The configurable key of the current checkpoint namespace.
configKeyCheckpointNs :: Text
configKeyCheckpointNs = "checkpoint_ns"

-- | The configurable key of the task scratchpad.
configKeyScratchpad :: Text
configKeyScratchpad = "__pregel_scratchpad"

-- | The configurable key of the runner submit function.
configKeyRunnerSubmit :: Text
configKeyRunnerSubmit = "__pregel_runner_submit"

-- | The configurable key of the durability mode.
configKeyDurability :: Text
configKeyDurability = "__pregel_durability"

-- | The configurable key of the map from task namespace to resume value.
configKeyResumeMap :: Text
configKeyResumeMap = "__pregel_resume_map"

-- | The configurable key making the root graph refuse an unmatched resume.
configKeyStrictResume :: Text
configKeyStrictResume = "__pregel_strict_resume"

-- | The configurable key of the node error handed to a node-level error handler.
configKeyNodeError :: Text
configKeyNodeError = "__pregel_node_error"
