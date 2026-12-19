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
-- | The status of the tasks of a step read from the pending writes, following @_task_status.py@
-- and @tasks_w_writes@ of @debug.py@.
module LangGraph.Pregel.TaskStatus
  ( TaskStatus (..)
  , taskFinished
  , pendingInterrupts
  , readTaskStatuses
  , tasksWithWrites
  ) where

import Control.Exception (ErrorCall (..), toException)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base (PendingWrite (..))
import LangGraph.Pregel.Algo (PlannedTask (..), PregelTaskWrites (..))
import LangGraph.Pregel.Constants (controlWrites, errorChannel, interruptChannel, nullTaskId, returnChannel)
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Types (Interrupt (..), PregelTask (..), Value)

-- | The status of one task, read from the writes recorded for its step.
data TaskStatus = TaskStatus
  { -- | The output writes in recorded order; empty when the task has not finished.
    statusOutput :: [(Text, Value)]
  , -- | The interrupts the task raised, answered or not.
    statusInterrupts :: [Interrupt]
  , -- | The first recorded error, if any.
    statusError :: Maybe Value
  }
  deriving stock (Show)

-- | Whether the task ran to completion: it has an output write.
taskFinished :: TaskStatus -> Bool
taskFinished = not . null . statusOutput

-- | The interrupts waiting for an answer; always empty for a finished task.
pendingInterrupts :: TaskStatus -> [Interrupt]
pendingInterrupts s = if taskFinished s then [] else statusInterrupts s

-- | The status of every task that has recorded writes, keyed by task identifier. The writes of the
-- null task identifier are the input of the step, not task activity, so they are left out.
readTaskStatuses :: [PendingWrite Value] -> Map Text TaskStatus
readTaskStatuses = foldl step Map.empty
  where
    blank = TaskStatus [] [] Nothing
    step acc w
      | pendingTaskId w == nullTaskId = acc
      | otherwise = Map.alter (Just . apply w . fromMaybe blank) (pendingTaskId w) acc
    apply w s
      | c == interruptChannel = s {statusInterrupts = statusInterrupts s <> decodeInterrupts (pendingValue w)}
      | c == errorChannel = s {statusError = Just (fromMaybe (pendingValue w) (statusError s))}
      | c `Set.member` controlWrites = s
      | otherwise = s {statusOutput = statusOutput s <> [(c, pendingValue w)]}
      where
        c = pendingChannel w

-- | The interrupts of an @__interrupt__@ write: an array of entries, or a single one.
decodeInterrupts :: Value -> [Interrupt]
decodeInterrupts (Aeson.Array xs) = map decodeInterrupt (toList xs)
decodeInterrupts v = [decodeInterrupt v]

-- | One interrupt entry: an object with @value@ and @id@, or a bare value.
decodeInterrupt :: Value -> Interrupt
decodeInterrupt (Aeson.Object o) =
  Interrupt
    (fromMaybe Aeson.Null (KeyMap.lookup "value" o))
    (case KeyMap.lookup "id" o of Just (Aeson.String s) -> Just s; _ -> Nothing)
    Nothing
decodeInterrupt v = Interrupt v Nothing Nothing

-- | The tasks of a step with their results, errors and interrupts applied from the pending writes.
-- With @live@ a task reports only the interrupts still waiting for an answer. A task's result is
-- its @return@ write when it has one, otherwise its writes to the output channels; a repeated write
-- to one channel is reported as @{"$writes": [...]}@. A task without an output write reads as
-- unfinished and has no result.
tasksWithWrites :: ChannelSelector -> Bool -> [PendingWrite Value] -> [PlannedTask] -> [PregelTask]
tasksWithWrites outputs live pending = map build
  where
    statuses = readTaskStatuses pending
    none = TaskStatus [] [] Nothing
    build task =
      let status = Map.findWithDefault none (plannedId task) statuses
          writes = plannedWrites task
       in PregelTask
            { pregelTaskId = plannedId task
            , pregelTaskName = twName writes
            , pregelTaskPath = twPath writes
            , pregelTaskError = toException . ErrorCall . errorText <$> statusError status
            , pregelTaskInterrupts = if live then pendingInterrupts status else statusInterrupts status
            , pregelTaskState = Nothing
            , pregelTaskResult = if taskFinished status then Just (resultOf (statusOutput status)) else Nothing
            }
    resultOf output = case lookup returnChannel output of
      Just v -> v
      Nothing -> case outputs of
        SelectOne name -> fromMaybe Aeson.Null (Map.lookup name (grouped [w | w@(c, _) <- output, c == name]))
        SelectMany names -> Aeson.toJSON (grouped [w | w@(c, _) <- output, c `elem` names])
    grouped ws = Map.map collapse (Map.fromListWith (flip (<>)) [(c, [v]) | (c, v) <- ws])
    collapse [v] = v
    collapse vs = Aeson.object ["$writes" Aeson..= vs]
    errorText (Aeson.String s) = Text.unpack s
    errorText v = show v
