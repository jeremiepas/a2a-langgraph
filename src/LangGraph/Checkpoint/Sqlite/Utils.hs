-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | Shared helpers for the SQLite checkpoint saver.
module LangGraph.Checkpoint.Sqlite.Utils
  ( pendingWritesSql
  ) where

import Database.SQLite.Simple (Query (..))

-- | The select that reads a checkpoint's pending writes, in the column order
-- @(task_id, channel, type, value, task_path, idx)@.
--
-- When the database is a legacy one opened read-only, the @task_path@ column
-- could not be added; 'False' makes the statement select the empty string in
-- its place, so the rows still load and a pathless write still sorts before
-- every write that has a task path.
pendingWritesSql :: Bool -> Query
pendingWritesSql hasTaskPath =
  Query $
    "SELECT task_id, channel, type, value, "
      <> (if hasTaskPath then "task_path" else "''")
      <> ", idx FROM writes "
      <> "WHERE thread_id = ? AND checkpoint_ns = ? AND checkpoint_id = ?"
