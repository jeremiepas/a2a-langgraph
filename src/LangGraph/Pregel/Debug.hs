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
{-# LANGUAGE OverloadedStrings #-}

-- | The debug events that describe the tasks and checkpoints of a step.
module LangGraph.Pregel.Debug
  ( mapDebugTasks
  , mapDebugTaskResults
  , mapDebugCheckpoint
  , debugEvent
  , plannedExecutable
  ) where

import Control.Exception (displayException)
import Data.IORef (newIORef)
import LangGraph.Pregel.Node (NodeResult (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Foldable (toList)
import Data.Maybe (listToMaybe, maybeToList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( CheckpointMetadata (..)
  , CheckpointSource (..)
  , MetadataValue (..)
  , PendingWrite
  , unCheckpointId
  , unCheckpointNamespace
  )
import LangGraph.Pregel.Algo (PlannedTask (..), PregelTaskWrites (..))
import LangGraph.Pregel.TaskStatus (tasksWithWrites)
import LangGraph.Pregel.Constants
  ( configKeyCheckpointId
  , configKeyCheckpointMap
  , configKeyCheckpointNs
  , configKeyThreadId
  , errorChannel
  , hiddenTag
  , interruptChannel
  )
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Runner (PregelExecutableTask (..))
import LangGraph.Types
  ( ConfigValue (..)
  , Interrupt (..)
  , PregelTask (..)
  , RunConfig (..)
  , Value
  )

-- | The chunk a debug event becomes in @stream_mode="debug"@: an object with the @type@ of the event
-- (@task@, @task_result@ or @checkpoint@), the @step@ and the @payload@ a producer built.
debugEvent :: Text -> Int -> Value -> Value
debugEvent kind step payload =
  Aeson.object ["type" Aeson..= kind, "step" Aeson..= step, "payload" Aeson..= payload]

-- | The executable form of a planned task, for the producers of the @task@ and @task_result@
-- events: it carries the identifier, name, path and triggers of the plan, the given input and the
-- given configuration, and the given writes as the writes of the task.
plannedExecutable :: RunConfig -> Value -> [(Text, Value)] -> PlannedTask -> IO PregelExecutableTask
plannedExecutable config input writes planned = do
  ref <- newIORef writes
  resuming <- newIORef False
  pure
    PregelExecutableTask
      { execTaskName = twName (plannedWrites planned)
      , execTaskInput = input
      , execTaskProc = \i _ -> pure (NodeUpdate i)
      , execTaskWrites = ref
      , execTaskConfig = config
      , execTaskTriggers = twTriggers (plannedWrites planned)
      , execTaskRetryPolicies = []
      , execTaskCacheKey = Nothing
      , execTaskId = plannedId planned
      , execTaskPath = twPath (plannedWrites planned)
      , execTaskWriters = []
      , execTaskSubgraphs = []
      , execTaskScratchpad = Nothing
      , execTaskResuming = resuming
      , execTaskInterruptContext = Nothing
      }

-- | The @checkpoint@ event of a step, following @map_debug_checkpoint@. It is
-- an object with the @config@ and the @parent_config@ (the thread, namespace
-- and checkpoint identifier of each, @null@ for a missing parent), the
-- @values@, the @metadata@ (@null@ when there is none), the @next@ names (the
-- tasks that have not finished) and the @tasks@ with their results, errors and
-- interrupts read from the pending writes, so that the event matches the state
-- snapshot of the same checkpoint.
mapDebugCheckpoint
  :: ChannelSelector
  -> RunConfig
  -> Maybe RunConfig
  -> Value
  -> Maybe CheckpointMetadata
  -> [PendingWrite Value]
  -> [PlannedTask]
  -> Value
mapDebugCheckpoint outputs config parent values metadata pending planned =
  Aeson.object
    [ "config" Aeson..= configJson config
    , "parent_config" Aeson..= fmap configJson parent
    , "values" Aeson..= values
    , "metadata" Aeson..= fmap metadataToJson metadata
    , "next" Aeson..= [pregelTaskName t | t <- tasks, Nothing <- [pregelTaskResult t]]
    , "tasks" Aeson..= map taskJson tasks
    ]
  where
    tasks = tasksWithWrites outputs False pending planned

-- | The JSON form of a task of a @checkpoint@ event.
taskJson :: PregelTask -> Value
taskJson t =
  Aeson.object $
    [ "id" Aeson..= pregelTaskId t
    , "name" Aeson..= pregelTaskName t
    , "error" Aeson..= fmap displayException (pregelTaskError t)
    , "interrupts" Aeson..= [Aeson.object ["value" Aeson..= interruptValue i, "id" Aeson..= interruptId i] | i <- pregelTaskInterrupts t]
    ]
      <> ["result" Aeson..= r | r <- maybeToList (pregelTaskResult t)]

-- | The JSON form of a configuration: its @configurable@ checkpoint keys.
configJson :: RunConfig -> Value
configJson config =
  Aeson.object
    [ "configurable"
        Aeson..= Aeson.object
          [ Key.fromText k Aeson..= configScalar v
          | (k, v) <- Map.toList (configConfigurable config)
          , k `elem` [configKeyThreadId, configKeyCheckpointNs, configKeyCheckpointId]
          ]
    ]

-- | The JSON form of a scalar configurable value.
configScalar :: ConfigValue -> Value
configScalar v = case v of
  ConfigText t -> Aeson.toJSON t
  ConfigInt n -> Aeson.toJSON n
  ConfigBool b -> Aeson.toJSON b
  ConfigDouble d -> Aeson.toJSON d
  ConfigOpaque _ -> Aeson.Null

-- | The JSON form of the metadata of a checkpoint: the source, the step, the
-- parents and the extra keys.
metadataToJson :: CheckpointMetadata -> Value
metadataToJson m =
  Aeson.object $
    [ "source" Aeson..= fmap sourceText (metadataSource m)
    , "step" Aeson..= metadataStep m
    , "parents" Aeson..= Map.fromList [(unCheckpointNamespace k, unCheckpointId v) | (k, v) <- Map.toList (metadataParents m)]
    ]
      <> [Key.fromText k Aeson..= metadataJson v | (k, v) <- Map.toList (metadataExtra m)]
  where
    sourceText :: CheckpointSource -> Text
    sourceText s = case s of
      SourceInput -> "input"
      SourceLoop -> "loop"
      SourceUpdate -> "update"
      SourceFork -> "fork"

-- | The @task_result@ events of a step, one per finished task with its writes,
-- following @map_debug_task_results@. Each event is an object with the task
-- @id@ and @name@, the @error@ (the first error write, or @null@), the
-- @result@ (the @[channel, value]@ pairs written to the output channels, or
-- @null@ when there are none) and the @interrupts@ (the values of the
-- interrupt writes, a list write being flattened).
mapDebugTaskResults :: ChannelSelector -> [(PregelExecutableTask, [(Text, Value)])] -> [Value]
mapDebugTaskResults selector results = map resultEvent results
  where
    names = case selector of
      SelectOne n -> [n]
      SelectMany ns -> ns
    resultEvent (task, writes) =
      Aeson.object
        [ "id" Aeson..= execTaskId task
        , "name" Aeson..= execTaskName task
        , "error" Aeson..= listToMaybe [v | (c, v) <- writes, c == errorChannel]
        , "result" Aeson..= case [Aeson.toJSON (c, v) | (c, v) <- writes, c `elem` names] of
            [] -> Nothing
            pairs -> Just pairs
        , "interrupts"
            Aeson..= concat [flatten v | (c, v) <- writes, c == interruptChannel]
        ]
    flatten (Aeson.Array xs) = toList xs
    flatten v = [v]

-- | The @task@ events of a step, one per task that does not carry the hidden
-- tag, following @map_debug_tasks@. Each event is an object with the task
-- @id@, @name@, @input@ and @triggers@, and a @metadata@ object holding the
-- user metadata of the task with the framework keys removed; the @metadata@
-- key is left out when nothing remains.
mapDebugTasks :: [PregelExecutableTask] -> [Value]
mapDebugTasks tasks = [taskEvent task | task <- tasks, hiddenTag `notElem` configTags (execTaskConfig task)]

-- | The @task@ event of one task.
taskEvent :: PregelExecutableTask -> Value
taskEvent task =
  Aeson.object $
    [ "id" Aeson..= execTaskId task
    , "name" Aeson..= execTaskName task
    , "input" Aeson..= execTaskInput task
    , "triggers" Aeson..= execTaskTriggers task
    ]
      <> [ "metadata" Aeson..= Map.map metadataJson user
         | not (Map.null user)
         ]
  where
    user = userMetadata (configMetadata (execTaskConfig task))

-- | The metadata of a task without the framework keys: the checkpoint and
-- thread keys and every key that starts with @langgraph_@.
userMetadata :: Map Text MetadataValue -> Map Text MetadataValue
userMetadata = Map.filterWithKey (\k _ -> k `notElem` frameworkKeys && not ("langgraph_" `Text.isPrefixOf` k))
  where
    frameworkKeys =
      [configKeyCheckpointId, configKeyCheckpointNs, configKeyCheckpointMap, configKeyThreadId]

-- | The JSON form of a metadata value.
metadataJson :: MetadataValue -> Value
metadataJson value = case value of
  MetaText t -> Aeson.toJSON t
  MetaInt n -> Aeson.toJSON n
  MetaBool b -> Aeson.toJSON b
  MetaDouble d -> Aeson.toJSON d
  MetaMap m -> Aeson.toJSON (Map.map metadataJson m)
  MetaList vs -> Aeson.toJSON (map metadataJson vs)
