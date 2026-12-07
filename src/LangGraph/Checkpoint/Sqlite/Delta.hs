-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | SQLite storage of the deltas that describe how a checkpoint's channels
-- changed between saves.
module LangGraph.Checkpoint.Sqlite.Delta
  ( stage2Sql
  ) where

import Data.Text (Text)
import qualified Data.Text as T

-- | The stage-2 statement: one @UNION ALL@ branch per channel whose ancestor
-- chain is non-empty.
--
-- Each branch takes @thread_id@, @checkpoint_ns@, @channel@ and then the
-- identifiers of that chain, in that order. When the database is a legacy one
-- opened read-only, the @task_path@ column could not be added; 'False' makes
-- every branch select the empty string in its place.
stage2Sql :: [Int] -> Bool -> Text
stage2Sql chainLens hasTaskPath =
  T.intercalate " UNION ALL " (map branch (filter (> 0) chainLens))
  where
    taskPath = if hasTaskPath then "task_path" else "''"
    branch size =
      "SELECT checkpoint_id, channel, task_id, idx, type, value, "
        <> taskPath
        <> " FROM writes "
        <> "WHERE thread_id = ? AND checkpoint_ns = ? AND channel = ? "
        <> "AND checkpoint_id IN ("
        <> T.intercalate "," (replicate size "?")
        <> ")"
