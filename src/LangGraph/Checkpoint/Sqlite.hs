-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | A LangGraph checkpoint saver backed by a SQLite database.
--
-- This module provides the saver state ('SqliteSaver'), the builders that open a
-- connection and set up the schema ('newSqliteSaver', 'newSqliteSaverFromConnection',
-- 'withSqliteSaver') and the operation that closes the connection
-- ('closeSqliteSaver').
module LangGraph.Checkpoint.Sqlite
  ( SqliteSaver (..)
  , newSqliteSaver
  , newSqliteSaverFromConnection
  , withSqliteSaver
  , sqliteSetup
  , closeSqliteSaver
  ) where

import Control.Concurrent.MVar (MVar, newMVar, takeMVar)
import Control.Exception (bracket)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Database.SQLite.Simple (Connection, Only (..), Query, close, execute_, open, query_)
import LangGraph.Checkpoint.Serde.Base (SerdeConfig)

-- | The state of the SQLite checkpoint saver: its serializer configuration and
-- the single connection, held behind an 'MVar' so that every operation shares
-- one handle.
data SqliteSaver = SqliteSaver
  { -- | The serializer configuration the stored checkpoints and writes use.
    sqliteSerde :: !SerdeConfig
  , -- | The single database connection, so all operations serialize on it.
    sqliteConnection :: !(MVar Connection)
  }

-- | The statement that creates the table holding every checkpoint.
checkpointsCreateTable :: Query
checkpointsCreateTable =
  "CREATE TABLE IF NOT EXISTS checkpoints ("
    <> "  thread_id TEXT NOT NULL,"
    <> "  checkpoint_ns TEXT NOT NULL DEFAULT '',"
    <> "  checkpoint_id TEXT NOT NULL,"
    <> "  parent_checkpoint_id TEXT,"
    <> "  type TEXT,"
    <> "  checkpoint BLOB,"
    <> "  metadata BLOB,"
    <> "  PRIMARY KEY (thread_id, checkpoint_ns, checkpoint_id)"
    <> ")"

-- | The statement that creates the table holding every pending write.
writesCreateTable :: Query
writesCreateTable =
  "CREATE TABLE IF NOT EXISTS writes ("
    <> "  thread_id TEXT NOT NULL,"
    <> "  checkpoint_ns TEXT NOT NULL DEFAULT '',"
    <> "  checkpoint_id TEXT NOT NULL,"
    <> "  task_id TEXT NOT NULL,"
    <> "  task_path TEXT NOT NULL DEFAULT '',"
    <> "  idx INTEGER NOT NULL,"
    <> "  channel TEXT NOT NULL,"
    <> "  type TEXT,"
    <> "  value BLOB,"
    <> "  PRIMARY KEY (thread_id, checkpoint_ns, checkpoint_id, task_id, idx)"
    <> ")"

-- | The statement that adds the @task_path@ column to a @writes@ table written
-- before that column existed.
writesAddTaskPath :: Query
writesAddTaskPath =
  "ALTER TABLE writes ADD COLUMN task_path TEXT NOT NULL DEFAULT ''"

-- | What set-up observes of a database before it decides what to create: the
-- journal mode, the names of the tables that already exist and the columns of
-- the @writes@ table.
data SchemaState = SchemaState
  { -- | The current journal mode, lowercased.
    schemaJournalMode :: !Text
  , -- | The names of the tables in @sqlite_master@.
    schemaTables :: ![Text]
  , -- | The column names of the @writes@ table, for the @task_path@ migration.
    schemaWritesColumns :: ![Text]
  }

-- | Read the journal mode, the existing table names and the @writes@ columns.
observeSchema :: Connection -> IO SchemaState
observeSchema connection = do
  journalModes <- query_ connection "PRAGMA journal_mode" :: IO [Only Text]
  tables <- query_ connection "SELECT name FROM sqlite_master WHERE type = 'table'" :: IO [Only Text]
  writesColumns <-
    query_ connection "PRAGMA table_info(writes)" ::
      IO [(Int64, Text, Text, Int, Maybe Text, Int64)]
  pure
    SchemaState
      { schemaJournalMode = case journalModes of
          Only mode : _ -> T.toLower mode
          [] -> ""
      , schemaTables = [name | Only name <- tables]
      , schemaWritesColumns = [name | (_cid, name, _type, _notNull, _default, _pk) <- writesColumns]
      }

-- | The statements that bring an observed database to the checkpoint schema.
--
-- Write-ahead logging is enabled only when it is not already active, and each
-- table is created only when it is absent, so a second set-up emits no
-- statement and writes nothing. A @writes@ table written before the
-- @task_path@ column existed gains it through a single @ALTER TABLE@, and a
-- second set-up leaves the column and the table untouched.
schemaPlan :: SchemaState -> [Query]
schemaPlan schema =
  concat
    [ [ "PRAGMA journal_mode = WAL"
      | schemaJournalMode schema /= "wal"
      ]
    , [ checkpointsCreateTable
      | "checkpoints" `notElem` schemaTables schema
      ]
    , [ writesCreateTable
      | "writes" `notElem` schemaTables schema
      ]
    , [ writesAddTaskPath
      | "writes" `elem` schemaTables schema
      , "task_path" `notElem` schemaWritesColumns schema
      ]
    ]

-- | Set up the checkpoint schema on the connection: enable write-ahead logging
-- when it is not already active, create only the 'checkpoints' and 'writes'
-- tables that are missing and add the @task_path@ column to a legacy @writes@
-- table that lacks it.
--
-- Set-up inspects the journal mode, @sqlite_master@ and the @writes@ columns
-- before it executes anything, so running it again on the same database writes
-- nothing. The two tables store, in a persistent file, exactly what the
-- in-memory saver keeps in memory.
sqliteSetup :: Connection -> IO ()
sqliteSetup connection = do
  schema <- observeSchema connection
  mapM_ (execute_ connection) (schemaPlan schema)

-- | Create the SQLite saver over a database file, setting up its schema before
-- the handle is returned.
--
-- The returned saver owns the connection; use 'withSqliteSaver' to open and
-- close it around a single action, or 'closeSqliteSaver' to close a handle
-- created with this function.
newSqliteSaver :: SerdeConfig -> FilePath -> IO SqliteSaver
newSqliteSaver serdeConfig path = do
  connection <- open path
  sqliteSetup connection
  connectionVar <- newMVar connection
  pure
    SqliteSaver
      { sqliteSerde = serdeConfig
      , sqliteConnection = connectionVar
      }

-- | Create the SQLite saver over an existing connection, setting up its schema
-- before the handle is returned.
--
-- The connection stays owned by the returned saver, which is responsible for
-- closing it with 'closeSqliteSaver'.
newSqliteSaverFromConnection :: SerdeConfig -> Connection -> IO SqliteSaver
newSqliteSaverFromConnection serdeConfig connection = do
  sqliteSetup connection
  connectionVar <- newMVar connection
  pure
    SqliteSaver
      { sqliteSerde = serdeConfig
      , sqliteConnection = connectionVar
      }

-- | Open a database file, set up its schema, run an action with the saver and
-- close the connection afterwards, even if the action raises.
--
-- This is the form for a single use; several threads share one handle with
-- 'newSqliteSaver' and 'closeSqliteSaver'.
withSqliteSaver :: SerdeConfig -> FilePath -> (SqliteSaver -> IO a) -> IO a
withSqliteSaver serdeConfig path action =
  bracket (newSqliteSaver serdeConfig path) closeSqliteSaver action

-- | Close the connection backing a SQLite saver.
--
-- After this returns the saver's connection is closed and the variable holding
-- it is emptied, so the saver can no longer be used.
closeSqliteSaver :: SqliteSaver -> IO ()
closeSqliteSaver saver = do
  connection <- takeMVar (sqliteConnection saver)
  close connection
