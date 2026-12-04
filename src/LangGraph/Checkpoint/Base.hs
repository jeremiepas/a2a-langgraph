-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The checkpoint record, its metadata, the tuple a saver returns and the
-- @CheckpointSaver@ interface of blocking 'IO' operations.
module LangGraph.Checkpoint.Base
  ( CheckpointId (..)
  ) where

import Data.Text (Text)

-- | The identifier of a checkpoint: a UUID version 6 string that sorts by time.
newtype CheckpointId = CheckpointId {unCheckpointId :: Text}
  deriving stock (Eq, Ord, Show)
