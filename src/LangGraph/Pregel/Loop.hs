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
-- | The checkpoint-driven superstep loop of the Pregel engine.
module LangGraph.Pregel.Loop
  ( LoopStatus (..)
  , LoopOptions (..)
  , LoopError (..)
  , PregelLoop
  , withLoop
  , loopStatus
  , loopStep
  , loopTasks
  , loopCheckpointNs
  , loopOutput
  , loopCheckpoint
  , loopCheckpointConfig
  , loopMetadata
  , loopPendingWrites
  ) where

import Control.Exception (Exception, throwIO)
import Data.IORef (IORef, newIORef, readIORef)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import LangGraph.Channels.Checkpoint (emptyCheckpoint)
import LangGraph.Checkpoint.Base
  ( Checkpoint
  , CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointTuple (..)
  , PendingWrite
  , SaverError
  )
import LangGraph.Pregel.Algo (PlannedTask)
import LangGraph.Types (Value)

-- | Where the loop stands, following the @status@ of @PregelLoop@ in @_loop.py@.
data LoopStatus
  = -- | The loop has started and the input is not applied yet.
    StatusInput
  | -- | Tasks are planned or running.
    StatusPending
  | -- | The run finished: no task remains.
    StatusDone
  | -- | The run paused before a node.
    StatusInterruptBefore
  | -- | The run paused after a node.
    StatusInterruptAfter
  | -- | The run reached the recursion limit.
    StatusOutOfSteps
  deriving stock (Eq, Show)

-- | The options of a loop: the saver and the configuration that addresses the thread and its
-- checkpoint namespace.
data LoopOptions = LoopOptions
  { -- | The checkpoint saver of the run.
    loopSaver :: CheckpointSaver Value
  , -- | The checkpoint configuration of the run; without an identifier the latest checkpoint loads.
    loopConfig :: CheckpointConfig
  }

-- | A failure of the saver while the loop starts.
newtype LoopError = LoopSaverFailed SaverError
  deriving stock (Show)

instance Exception LoopError

-- | The state of one run, as the Python @PregelLoop@ holds it.
data PregelLoop = PregelLoop
  { plStatus :: IORef LoopStatus
  , plStep :: IORef Int
  , plTasks :: IORef [PlannedTask]
  , plOutput :: IORef (Maybe Value)
  , plCheckpoint :: IORef (Checkpoint Value)
  , plConfig :: IORef CheckpointConfig
  , plMetadata :: IORef CheckpointMetadata
  , plPending :: IORef [PendingWrite Value]
  , plNamespace :: CheckpointNamespace
  }

-- | Start a loop from the checkpoint of the thread and run the action with it. The latest checkpoint
-- loads when the configuration has no checkpoint identifier, the addressed one when it has one, and an
-- empty checkpoint when the thread has none. The step is the stored step plus one. A saver failure
-- throws 'LoopSaverFailed'.
withLoop :: LoopOptions -> (PregelLoop -> IO a) -> IO a
withLoop options action = do
  found <- saverGetTuple (loopSaver options) (loopConfig options)
  tuple <- either (throwIO . LoopSaverFailed) pure found
  (checkpoint, config, metadata, pending) <- case tuple of
    Just t ->
      pure (tupleCheckpoint t, tupleConfig t, tupleMetadata t, fromMaybe [] (tuplePendingWrites t))
    Nothing -> do
      empty <- emptyCheckpoint
      pure (empty, loopConfig options, emptyMetadata, [])
  let step = fromMaybe (-2) (metadataStep metadata) + 1
      ns = fromMaybe (CheckpointNamespace "") (configNamespace (loopConfig options))
  loop <-
    PregelLoop
      <$> newIORef StatusInput
      <*> newIORef step
      <*> newIORef []
      <*> newIORef Nothing
      <*> newIORef checkpoint
      <*> newIORef config
      <*> newIORef metadata
      <*> newIORef pending
      <*> pure ns
  action loop

-- | The metadata of a thread that has no checkpoint: step @-2@, as @empty_checkpoint@ implies.
emptyMetadata :: CheckpointMetadata
emptyMetadata =
  CheckpointMetadata
    { metadataSource = Nothing
    , metadataStep = Just (-2)
    , metadataParents = Map.empty
    , metadataRunId = Nothing
    , metadataCountersSinceDeltaSnapshot = Map.empty
    , metadataExtra = Map.empty
    }

-- | The status of the loop.
loopStatus :: PregelLoop -> IO LoopStatus
loopStatus = readIORef . plStatus

-- | The current step number of the loop.
loopStep :: PregelLoop -> IO Int
loopStep = readIORef . plStep

-- | The tasks planned for the current step.
loopTasks :: PregelLoop -> IO [PlannedTask]
loopTasks = readIORef . plTasks

-- | The checkpoint namespace of the loop.
loopCheckpointNs :: PregelLoop -> CheckpointNamespace
loopCheckpointNs = plNamespace

-- | The latest output of the run, 'Nothing' before the first output.
loopOutput :: PregelLoop -> IO (Maybe Value)
loopOutput = readIORef . plOutput

-- | The checkpoint the loop holds.
loopCheckpoint :: PregelLoop -> IO (Checkpoint Value)
loopCheckpoint = readIORef . plCheckpoint

-- | The configuration that addresses the checkpoint the loop holds.
loopCheckpointConfig :: PregelLoop -> IO CheckpointConfig
loopCheckpointConfig = readIORef . plConfig

-- | The metadata of the checkpoint the loop holds.
loopMetadata :: PregelLoop -> IO CheckpointMetadata
loopMetadata = readIORef . plMetadata

-- | The pending writes stored with the checkpoint the loop holds.
loopPendingWrites :: PregelLoop -> IO [PendingWrite Value]
loopPendingWrites = readIORef . plPending
