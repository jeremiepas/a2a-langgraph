-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | Shared helpers for the SQLite checkpoint saver.
module LangGraph.Checkpoint.Sqlite.Utils
  ( searchWhere
  , pendingWritesSql
  , loadPendingWrites
  ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Int (Int64)
import qualified Data.List as List
import Data.Text (Text)
import qualified Data.Text as T
import Database.SQLite.Simple (Query (..), SQLData (..))
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointNamespace (..)
  , PendingWrite (..)
  , SaverError (..)
  , ThreadId (..)
  , writesSortKey
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeError (..)
  , SerdeType
  , TypeTag (..)
  , TypedValue (..)
  , loadsTyped
  )

-- | The select that lists the checkpoint rows a base configuration addresses,
-- newest first by descending checkpoint identifier.
--
-- A base configuration always filters by thread; its namespace and checkpoint
-- identifier filter the result only when they are present. With no base
-- configuration the select has no predicate, so every thread and namespace is
-- listed. The returned parameters are the bound values of those predicates, in
-- the order the predicates appear, so no caller interpolates a filter value
-- into the statement.
searchWhere :: Maybe CheckpointConfig -> (Query, [SQLData])
searchWhere baseConfig =
  ( Query (selectColumns <> whereClause <> " ORDER BY checkpoint_id DESC")
  , parameters
  )
  where
    conditions =
      case baseConfig of
        Nothing -> []
        Just base ->
          ["thread_id = ?"]
            <> ["checkpoint_ns = ?" | Just _ <- [configNamespace base]]
            <> ["checkpoint_id = ?" | Just _ <- [configCheckpoint base]]
    whereClause =
      case conditions of
        [] -> ""
        _ -> " WHERE " <> T.intercalate " AND " conditions
    parameters =
      case baseConfig of
        Nothing -> []
        Just base ->
          [SQLText (unThreadId (configThreadId base))]
            <> maybe [] (pure . SQLText . unCheckpointNamespace) (configNamespace base)
            <> maybe [] (pure . SQLText . unCheckpointId) (configCheckpoint base)

-- | The checkpoint columns 'searchWhere' selects, in the order the saver reads
-- a checkpoint row.
selectColumns :: Text
selectColumns =
  "SELECT thread_id, checkpoint_ns, checkpoint_id, parent_checkpoint_id, "
    <> "type, checkpoint, metadata FROM checkpoints"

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

-- | One row of 'pendingWritesSql': task identifier, channel, optional type
-- tag, optional payload, task path and index.
type PendingWriteRow = (Text, Text, Maybe Text, Maybe ByteString, Text, Int64)

-- | Sort pending-write rows by task path, then task identifier, then index.
--
-- This is the order a superstep replays them. A write stored without a task
-- path has the empty path and therefore sorts before every write with one, and
-- the task path is compared before the task identifier, so two parallel writes
-- replay in task-path order even when their task identifiers sort the other way.
orderPendingWrites :: [PendingWriteRow] -> [PendingWriteRow]
orderPendingWrites =
  List.sortOn $ \(taskId, _channel, _tag, _value, taskPath, idx) ->
    writesSortKey taskPath taskId (fromIntegral idx)

-- | Decode the rows of 'pendingWritesSql' in the order a superstep replays
-- them: by task path, then task identifier, then index.
--
-- The row columns are @(task_id, channel, type, value, task_path, idx)@. Only
-- the task identifier, channel and decoded value are kept; the task path,
-- index and type tag are not returned.
loadPendingWrites ::
  SerdeType v =>
  SerdeConfig ->
  [PendingWriteRow] ->
  Either SaverError [PendingWrite v]
loadPendingWrites serde rows =
  traverse decodeRow (orderPendingWrites rows)
  where
    decodeRow (taskId, channel, storedType, storedValue, _taskPath, _idx) =
      case (storedType, storedValue) of
        (Just tag, Just payload) -> do
          value <-
            first SaverDecode (loadsTyped serde (TypedValue (TypeTag tag) payload))
          pure
            PendingWrite
              { pendingTaskId = taskId
              , pendingChannel = channel
              , pendingValue = value
              }
        _ ->
          Left
            ( SaverDecode
                (DecodeFailed (TypeTag "pending write") "write row has no type or value")
            )
