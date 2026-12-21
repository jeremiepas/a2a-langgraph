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
-- | The replay state that picks the checkpoint a subgraph loads in a replayed run.
module LangGraph.Pregel.Replay
  ( ReplayState
  , newReplayState
  , replayCheckpointId
  , replayCheckpoint
  ) where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointId
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointTuple
  , SaverError
  )
import LangGraph.Types (Value)

-- | The state of a replayed run, following @ReplayState@ in @_internal/_replay.py@: the identifier
-- of the checkpoint the replay starts from, and the checkpoint namespaces already visited.
data ReplayState = ReplayState
  { replayId :: CheckpointId
  , replayVisited :: IORef (Set Text)
  }

-- | Start the replay state of a run addressed at the given checkpoint identifier; no namespace is
-- visited yet.
newReplayState :: CheckpointId -> IO ReplayState
newReplayState checkpoint = ReplayState checkpoint <$> newIORef Set.empty

-- | The identifier of the checkpoint the replay starts from.
replayCheckpointId :: ReplayState -> CheckpointId
replayCheckpointId = replayId

-- | The checkpoint a subgraph of a replayed run loads, following @ReplayState.get_checkpoint@. The
-- first visit of a checkpoint namespace loads the latest checkpoint of that namespace before the
-- replayed point, so the subgraph starts as it was then; every later visit loads the latest
-- checkpoint of the namespace, so it continues from what the replay has written since.
replayCheckpoint
  :: ReplayState
  -> CheckpointSaver Value
  -> CheckpointConfig
  -- ^ The configuration of the subgraph: the thread and the checkpoint namespace.
  -> IO (Either SaverError (Maybe (CheckpointTuple Value)))
replayCheckpoint state saver config = do
  let ns = maybe "" unCheckpointNamespace (configNamespace config)
      latest = config {configCheckpoint = Nothing}
  first <- atomicModifyIORef' (replayVisited state) $ \visited ->
    (Set.insert ns visited, not (Set.member ns visited))
  if first
    then do
      found <- saverList saver (Just latest) mempty (Just latest {configCheckpoint = Just (replayId state)}) (Just 1)
      pure (fmap headMay found)
    else saverGetTuple saver latest
  where
    headMay (t : _) = Just t
    headMay [] = Nothing
