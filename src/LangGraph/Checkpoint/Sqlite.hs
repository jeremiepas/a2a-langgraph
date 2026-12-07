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
  , sqliteCheckpointSaver
  , closeSqliteSaver
  ) where

import Control.Concurrent.MVar (MVar, newMVar, takeMVar, withMVar)
import Control.Exception (bracket, catch, throwIO, try)
import Data.Aeson (Value, object, toJSON, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as ByteStringLazy
import Data.Int (Int64)
import Data.IORef (IORef, newIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Database.SQLite.Simple
  ( Connection
  , Error (ErrorReadOnly)
  , Only (..)
  , Query
  , SQLError (sqlError)
  , close
  , execute
  , execute_
  , open
  , query_
  )
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , MetadataValue (..)
  , SaverError (..)
  , ThreadId (..)
  , checkpointNamespace
  , getCheckpointMetadata
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeType
  , TypeTag (..)
  , TypedValue (..)
  , dumpsTyped
  , withAllowedTags
  )

-- | The state of the SQLite checkpoint saver: its serializer configuration, the
-- single connection, held behind an 'MVar' so that every operation shares one
-- handle, and the record of whether the @writes@ table carries the
-- @task_path@ column.
data SqliteSaver = SqliteSaver
  { -- | The serializer configuration the stored checkpoints and writes use.
    sqliteSerde :: !SerdeConfig
  , -- | The single database connection, so all operations serialize on it.
    sqliteConnection :: !(MVar Connection)
  , -- | Whether the @writes@ table had a @task_path@ column when set-up ran.
    -- This is 'False' for a legacy database opened read-only, whose
    -- migration cannot run; reads then select the empty string in its place.
    sqliteHasTaskPath :: !(IORef Bool)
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

-- | The statement that stores one checkpoint, replacing the row with the same
-- thread, namespace and identifier when there is one.
checkpointInsert :: Query
checkpointInsert =
  "INSERT OR REPLACE INTO checkpoints "
    <> "(thread_id, checkpoint_ns, checkpoint_id, parent_checkpoint_id, type, checkpoint, metadata) "
    <> "VALUES (?, ?, ?, ?, ?, ?, ?)"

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

-- | Execute the schema plan on the connection and report whether the
-- @task_path@ column is present afterwards.
--
-- A read-only database refuses the @ALTER TABLE@ migration. That refusal is
-- not an error: the returned 'False' records that reads must select the empty
-- string in place of the absent column, so a legacy database can still be
-- read. Every other SQLite error is rethrown.
applySchemaPlan :: Connection -> SchemaState -> IO Bool
applySchemaPlan connection schema = do
  let plan = schemaPlan schema
  runIgnoringReadOnly $
    mapM_ (execute_ connection) (filter (/= writesAddTaskPath) plan)
  if writesAddTaskPath `elem` plan
    then do
      result <- try (execute_ connection writesAddTaskPath) :: IO (Either SQLError ())
      case result of
        Right () -> pure True
        Left err
          | isReadOnlyError err -> pure False
          | otherwise -> throwIO err
    else pure True

-- | Run a statement sequence, swallowing only the read-only refusal that a
-- legacy database without the @task_path@ column can produce.
runIgnoringReadOnly :: IO () -> IO ()
runIgnoringReadOnly action = do
  result <- try action :: IO (Either SQLError ())
  case result of
    Right () -> pure ()
    Left err
      | isReadOnlyError err -> pure ()
      | otherwise -> throwIO err

-- | Whether a SQLite error is the refusal to write a read-only database.
isReadOnlyError :: SQLError -> Bool
isReadOnlyError err = case sqlError err of
  ErrorReadOnly -> True
  _ -> False

-- | Observe the database and apply its schema plan, returning whether the
-- @writes@ table carries the @task_path@ column.
setupSchema :: Connection -> IO Bool
setupSchema connection = observeSchema connection >>= applySchemaPlan connection

-- | Set up the checkpoint schema on the connection: enable write-ahead logging
-- when it is not already active, create only the 'checkpoints' and 'writes'
-- tables that are missing and add the @task_path@ column to a legacy @writes@
-- table that lacks it.
--
-- Set-up inspects the journal mode, @sqlite_master@ and the @writes@ columns
-- before it executes anything, so running it again on the same database writes
-- nothing. On a read-only database the migration is skipped: the column stays
-- absent and reads select the empty string in its place. The two tables store,
-- in a persistent file, exactly what the in-memory saver keeps in memory.
sqliteSetup :: Connection -> IO ()
sqliteSetup connection = do
  _ <- setupSchema connection
  pure ()

-- | Create the SQLite saver over a database file, setting up its schema before
-- the handle is returned.
--
-- The returned saver owns the connection; use 'withSqliteSaver' to open and
-- close it around a single action, or 'closeSqliteSaver' to close a handle
-- created with this function.
newSqliteSaver :: SerdeConfig -> FilePath -> IO SqliteSaver
newSqliteSaver serdeConfig path = do
  connection <- open path
  hasTaskPath <- setupSchema connection
  connectionVar <- newMVar connection
  taskPathVar <- newIORef hasTaskPath
  pure
    SqliteSaver
      { sqliteSerde = serdeConfig
      , sqliteConnection = connectionVar
      , sqliteHasTaskPath = taskPathVar
      }

-- | Create the SQLite saver over an existing connection, setting up its schema
-- before the handle is returned.
--
-- The connection stays owned by the returned saver, which is responsible for
-- closing it with 'closeSqliteSaver'.
newSqliteSaverFromConnection :: SerdeConfig -> Connection -> IO SqliteSaver
newSqliteSaverFromConnection serdeConfig connection = do
  hasTaskPath <- setupSchema connection
  connectionVar <- newMVar connection
  taskPathVar <- newIORef hasTaskPath
  pure
    SqliteSaver
      { sqliteSerde = serdeConfig
      , sqliteConnection = connectionVar
      , sqliteHasTaskPath = taskPathVar
      }

-- | Open a database file, set up its schema, run an action with the saver and
-- close the connection afterwards, even if the action raises.
--
-- This is the form for a single use; several threads share one handle with
-- 'newSqliteSaver' and 'closeSqliteSaver'.
withSqliteSaver :: SerdeConfig -> FilePath -> (SqliteSaver -> IO a) -> IO a
withSqliteSaver serdeConfig path action =
  bracket (newSqliteSaver serdeConfig path) closeSqliteSaver action

-- | Expose a SQLite saver as the blocking 'IO' checkpoint saver record.
--
-- The returned record shares the saver's one connection: every operation takes
-- the 'MVar' around it, so two operations from different threads never
-- interleave. A write is committed by SQLite before the operation returns.
--
-- Only 'saverPut' is implemented so far; the other operations return a
-- 'SaverUnsupported' result until they are added. The three operations the
-- Python saver inherits from its base class stay unsupported for good.
sqliteCheckpointSaver :: forall v. SerdeType v => SqliteSaver -> CheckpointSaver v
sqliteCheckpointSaver saver =
  CheckpointSaver
    { saverSerde = sqliteSerde saver
    , saverWithAllowlist = \extraTags ->
        sqliteCheckpointSaver
          saver {sqliteSerde = withAllowedTags extraTags (sqliteSerde saver)}
    , saverGetTuple = \_ -> pure (notYetImplemented "get_tuple")
    , saverList = \_ _ _ _ -> pure (notYetImplemented "list")
    , saverPut = \config checkpoint metadata _newVersions -> do
        result <- putCheckpoint saver config checkpoint metadata
        pure (storedConfig config checkpoint <$ result)
    , saverPutWrites = \_ _ _ _ -> pure (notYetImplemented "put_writes")
    , saverDeleteThread = \_ -> pure (notYetImplemented "delete_thread")
    , saverDeleteForRuns = \_ -> pure (notYetImplemented "delete_for_runs")
    , saverCopyThread = \_ _ -> pure (notYetImplemented "copy_thread")
    , saverPrune = \_ _ -> pure (notYetImplemented "prune")
    , saverNextVersion = \_ -> pure (notYetImplemented "next_version")
    , saverDeltaHistory = \_ _ -> pure (notYetImplemented "delta_channel_history")
    }

-- | The error an operation that is not implemented yet returns.
notYetImplemented :: Text -> Either SaverError a
notYetImplemented operation =
  Left (SaverUnsupported (operation <> " is not implemented by the SQLite saver yet"))

-- | Store one checkpoint with its merged metadata and its parent link.
--
-- The checkpoint is serialized as its type tag and payload, the merged
-- metadata is encoded as compact UTF-8 JSON, and the parent is the checkpoint
-- identifier carried by the write configuration. A row with the same thread,
-- namespace and identifier is replaced. A SQLite failure becomes a
-- 'SaverBackend' result rather than an exception.
putCheckpoint ::
  SerdeType v =>
  SqliteSaver ->
  CheckpointConfig ->
  Checkpoint v ->
  CheckpointMetadata ->
  IO (Either SaverError ())
putCheckpoint saver config checkpoint metadata =
  withMVar (sqliteConnection saver) $ \connection ->
    catch
      ( do
          let typed = dumpsTyped checkpoint
              merged = checkpointMetadataJson (getCheckpointMetadata config metadata)
          execute
            connection
            checkpointInsert
            ( unThreadId (configThreadId config)
            , unCheckpointNamespace (checkpointNamespace config)
            , unCheckpointId (checkpointId checkpoint)
            , fmap unCheckpointId (configCheckpoint config)
            , unTypeTag (typedTag typed)
            , typedPayload typed
            , merged
            )
          pure (Right ())
      )
      (pure . Left . backendFailure)

-- | Turn a SQLite exception into a saver failure.
backendFailure :: SQLError -> SaverError
backendFailure = SaverBackend . T.pack . show

-- | The configuration that names a stored checkpoint, with the thread, the
-- namespace and the checkpoint's own identifier and no metadata values.
storedConfig :: CheckpointConfig -> Checkpoint v -> CheckpointConfig
storedConfig config checkpoint =
  CheckpointConfig
    { configThreadId = configThreadId config
    , configNamespace = Just (checkpointNamespace config)
    , configCheckpoint = Just (checkpointId checkpoint)
    , configMetadata = Map.empty
    , configExtra = Map.empty
    }

-- | Encode a checkpoint's merged metadata as compact UTF-8 JSON.
--
-- The typed fields keep their Python names (@source@, @step@, @parents@,
-- @run_id@ and @counters_since_delta_snapshot@) and the extra keys are merged
-- next to them. Absent optional fields and empty maps are omitted, so the
-- result has the shape of the dict the Python saver stores.
checkpointMetadataJson :: CheckpointMetadata -> ByteString
checkpointMetadataJson metadata =
  ByteStringLazy.toStrict (Aeson.encode (object fields))
  where
    fields =
      maybe [] (\source -> ["source" .= sourceText source]) (metadataSource metadata)
        <> maybe [] (\step -> ["step" .= step]) (metadataStep metadata)
        <> ["parents" .= parentsJson parents | not (Map.null parents)]
        <> maybe [] (\runId -> ["run_id" .= runId]) (metadataRunId metadata)
        <> [ "counters_since_delta_snapshot" .= countersJson counters
           | not (Map.null counters)
           ]
        <> [ AesonKey.fromText key .= metadataValueJson value
           | (key, value) <- Map.toList (metadataExtra metadata)
           ]
    parents = metadataParents metadata
    counters = metadataCountersSinceDeltaSnapshot metadata

-- | The JSON text of a checkpoint source.
sourceText :: CheckpointSource -> Text
sourceText source =
  case source of
    SourceInput -> "input"
    SourceLoop -> "loop"
    SourceUpdate -> "update"
    SourceFork -> "fork"

-- | Render the parent map as a JSON object keyed by namespace.
parentsJson :: Map CheckpointNamespace CheckpointId -> Value
parentsJson parents =
  object
    [ AesonKey.fromText (unCheckpointNamespace namespace) .= unCheckpointId checkpoint
    | (namespace, checkpoint) <- Map.toList parents
    ]

-- | Render the delta counters as a JSON object of two-element arrays.
countersJson :: Map Text (Int, Int) -> Value
countersJson counters =
  object
    [ AesonKey.fromText channel .= [updates, supersteps]
    | (channel, (updates, supersteps)) <- Map.toList counters
    ]

-- | Render one metadata value as its JSON value.
metadataValueJson :: MetadataValue -> Value
metadataValueJson value =
  case value of
    MetaText text -> toJSON text
    MetaInt number -> toJSON number
    MetaBool boolean -> toJSON boolean
    MetaDouble number -> toJSON number
    MetaMap fields ->
      object
        [ AesonKey.fromText key .= metadataValueJson field
        | (key, field) <- Map.toList fields
        ]
    MetaList values -> toJSON (map metadataValueJson values)

-- | Close the connection backing a SQLite saver.
--
-- After this returns the saver's connection is closed and the variable holding
-- it is emptied, so the saver can no longer be used.
closeSqliteSaver :: SqliteSaver -> IO ()
closeSqliteSaver saver = do
  connection <- takeMVar (sqliteConnection saver)
  close connection
