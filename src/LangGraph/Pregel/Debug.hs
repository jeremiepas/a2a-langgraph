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
  ) where

import Data.Aeson qualified as Aeson
import Data.Foldable (toList)
import Data.Maybe (listToMaybe)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base (MetadataValue (..))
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
import LangGraph.Types (RunConfig (..), Value)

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
