-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | A LangGraph checkpoint saver backed by a SQLite database.
--
-- This module provides the saver state ('SqliteSaver'), the builders that open a
-- connection ('newSqliteSaver', 'newSqliteSaverFromConnection',
-- 'withSqliteSaver'), the set-up that runs on the connection
-- ('sqliteSetup'), and the operation that closes the connection
-- ('closeSqliteSaver'). The schema is created once on first use of a saver.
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
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as ByteStringLazy
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Database.SQLite.Simple
  ( Connection
  , Error (ErrorReadOnly)
  , Only (..)
  , Query (..)
  , SQLData (..)
  , SQLError (sqlError)
  , bind
  , close
  , execute
  , execute_
  , nextRow
  , open
  , query
  , query_
  , withStatement
  , withTransaction
  )
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , DeltaChannelHistory (..)
  , MetadataValue (..)
  , PruneStrategy
  , SaverError (..)
  , ThreadId (..)
  , checkpointNamespace
  , getCheckpointMetadata
  , writesIdxMap
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeError (..)
  , SerdeType
  , TypeTag (..)
  , TypedValue (..)
  , dumpsTyped
  , loadsTyped
  , withAllowedTags
  )
import LangGraph.Checkpoint.Sqlite.Delta
  ( DeltaWalkState (..)
  , DeltaWriteRow
  , assembleDeltaHistories
  , initialDeltaWalk
  , stage1Sql
  , stage2Sql
  , stepWalkWithRow
  )
import LangGraph.Checkpoint.Sqlite.Utils
  ( loadPendingWrites
  , pendingWritesSql
  , searchWhere
  )

-- | The state of the SQLite checkpoint saver: its serializer configuration, the
-- single connection, held behind an 'MVar' so that every operation shares one
-- handle, the flag recording whether set-up has run, and the record of whether
-- the @writes@ table carries the @task_path@ column.
data SqliteSaver = SqliteSaver
  { -- | The serializer configuration the stored checkpoints and writes use.
    sqliteSerde :: !SerdeConfig
  , -- | The single database connection, so all operations serialize on it.
    sqliteConnection :: !(MVar Connection)
  , -- | Whether the schema set-up has run. The flag is read and set while the
    -- connection lock is held, so several threads that first use a new saver
    -- run set-up exactly once.
    sqliteSetupDone :: !(IORef Bool)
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

-- | The statement that reads one checkpoint by its exact thread, namespace and
-- identifier.
checkpointSelectExact :: Query
checkpointSelectExact =
  "SELECT thread_id, checkpoint_ns, checkpoint_id, parent_checkpoint_id, "
    <> "type, checkpoint, metadata FROM checkpoints "
    <> "WHERE thread_id = ? AND checkpoint_ns = ? AND checkpoint_id = ?"

-- | The statement that reads the checkpoint with the greatest identifier in a
-- thread and namespace.
checkpointSelectLatest :: Query
checkpointSelectLatest =
  "SELECT thread_id, checkpoint_ns, checkpoint_id, parent_checkpoint_id, "
    <> "type, checkpoint, metadata FROM checkpoints "
    <> "WHERE thread_id = ? AND checkpoint_ns = ? "
    <> "ORDER BY checkpoint_id DESC LIMIT 1"

-- | The statement that stores one pending write.
--
-- A call whose channels are all special replaces the row at the same task
-- identifier and index; every other call ignores a second row at an existing
-- key. The caller's task path is stored unchanged.
writesInsertStatement :: Bool -> Query
writesInsertStatement replace =
  ( if replace
      then "INSERT OR REPLACE INTO writes "
      else "INSERT OR IGNORE INTO writes "
  )
    <> "(thread_id, checkpoint_ns, checkpoint_id, task_id, task_path, idx, channel, type, value) "
    <> "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"

-- | The statement that deletes every checkpoint of one thread, across all its
-- namespaces.
deleteCheckpointsByThread :: Query
deleteCheckpointsByThread =
  "DELETE FROM checkpoints WHERE thread_id = ?"

-- | The statement that deletes every pending write of one thread, across all
-- its namespaces.
deleteWritesByThread :: Query
deleteWritesByThread =
  "DELETE FROM writes WHERE thread_id = ?"

-- | The columns of one checkpoint row: its thread, namespace, identifier,
-- optional parent, optional type tag, optional checkpoint payload and optional
-- metadata JSON.
type CheckpointRow =
  (Text, Text, Text, Maybe Text, Maybe Text, Maybe ByteString, Maybe ByteString)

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

-- | Run set-up for a saver once, while its connection lock is held.
--
-- The done flag is read and set under the same 'MVar' that guards the
-- connection, so several threads that first use a new saver at the same time
-- cannot run set-up concurrently: the first thread runs it and records the
-- result, and every later thread sees the flag and does nothing. The flag is
-- set only after set-up succeeds, so a failed attempt is retried by the next
-- operation.
ensureSetup :: SqliteSaver -> Connection -> IO ()
ensureSetup saver connection = do
  done <- readIORef (sqliteSetupDone saver)
  if done
    then pure ()
    else do
      hasTaskPath <- setupSchema connection
      writeIORef (sqliteHasTaskPath saver) hasTaskPath
      writeIORef (sqliteSetupDone saver) True

-- | Run an operation while holding the connection lock for its whole read or
-- transaction, after making sure the schema set-up has run.
--
-- A SQLite failure, including one raised by set-up, becomes a 'SaverBackend'
-- result rather than an exception.
withSaverConnection ::
  SqliteSaver ->
  (Connection -> IO (Either SaverError a)) ->
  IO (Either SaverError a)
withSaverConnection saver action =
  withMVar (sqliteConnection saver) $ \connection ->
    catch
      (ensureSetup saver connection >> action connection)
      (pure . Left . backendFailure)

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

-- | Create the SQLite saver over a database file.
--
-- The schema is set up once, on the first operation that uses the saver,
-- while the connection lock is held. The returned saver owns the connection;
-- use 'withSqliteSaver' to open and close it around a single action, or
-- 'closeSqliteSaver' to close a handle created with this function.
newSqliteSaver :: SerdeConfig -> FilePath -> IO SqliteSaver
newSqliteSaver serdeConfig path = do
  connection <- open path
  connectionVar <- newMVar connection
  setupDoneVar <- newIORef False
  taskPathVar <- newIORef False
  pure
    SqliteSaver
      { sqliteSerde = serdeConfig
      , sqliteConnection = connectionVar
      , sqliteSetupDone = setupDoneVar
      , sqliteHasTaskPath = taskPathVar
      }

-- | Create the SQLite saver over an existing connection.
--
-- The schema is set up once, on the first operation that uses the saver,
-- while the connection lock is held. The connection stays owned by the
-- returned saver, which is responsible for closing it with
-- 'closeSqliteSaver'.
newSqliteSaverFromConnection :: SerdeConfig -> Connection -> IO SqliteSaver
newSqliteSaverFromConnection serdeConfig connection = do
  connectionVar <- newMVar connection
  setupDoneVar <- newIORef False
  taskPathVar <- newIORef False
  pure
    SqliteSaver
      { sqliteSerde = serdeConfig
      , sqliteConnection = connectionVar
      , sqliteSetupDone = setupDoneVar
      , sqliteHasTaskPath = taskPathVar
      }

-- | Open a database file, run an action with the saver and close the
-- connection afterwards, even if the action raises.
--
-- The schema is set up once, on the first operation the action performs. This
-- is the form for a single use; several threads share one handle with
-- 'newSqliteSaver' and 'closeSqliteSaver'.
withSqliteSaver :: SerdeConfig -> FilePath -> (SqliteSaver -> IO a) -> IO a
withSqliteSaver serdeConfig path action =
  bracket (newSqliteSaver serdeConfig path) closeSqliteSaver action

-- | Expose a SQLite saver as the blocking 'IO' checkpoint saver record.
--
-- The returned record shares the saver's one connection: every operation takes
-- the 'MVar' around it, so two operations from different threads never
-- interleave, and the first operation also runs the schema set-up under that
-- lock. A write is committed by SQLite before the operation returns.
--
-- Only 'saverPut', 'saverGetTuple', 'saverPutWrites', 'saverList',
-- 'saverDeleteThread' and 'saverDeltaHistory' are implemented so far; the
-- other operations return a 'SaverUnsupported' result until they are added.
-- The three operations the Python saver inherits from its base class stay
-- unsupported for good.
sqliteCheckpointSaver :: forall v. SerdeType v => SqliteSaver -> CheckpointSaver v
sqliteCheckpointSaver saver =
  CheckpointSaver
    { saverSerde = sqliteSerde saver
    , saverWithAllowlist = \extraTags ->
        sqliteCheckpointSaver
          saver {sqliteSerde = withAllowedTags extraTags (sqliteSerde saver)}
    , saverGetTuple = getCheckpointTuple saver
    , saverList = \config metadataFilter before limit ->
        listCheckpoints saver config metadataFilter before limit
    , saverPut = \config checkpoint metadata _newVersions -> do
        result <- putCheckpoint saver config checkpoint metadata
        pure (storedConfig config checkpoint <$ result)
    , saverPutWrites = \config writes taskId taskPath ->
        putWrites saver config writes taskId taskPath
    , saverDeleteThread = deleteThread saver
    , saverDeleteForRuns = deleteForRuns
    , saverCopyThread = copyThread
    , saverPrune = prune
    , saverNextVersion = \_ -> pure (notYetImplemented "next_version")
    , saverDeltaHistory = deltaChannelHistory saver
    }

-- | The error an operation that is not implemented yet returns.
notYetImplemented :: Text -> Either SaverError a
notYetImplemented operation =
  Left (SaverUnsupported (operation <> " is not implemented by the SQLite saver yet"))

-- | The result of an operation the SQLite saver deliberately does not support.
--
-- The Python saver inherits these operations from its base class, which raises
-- @NotImplementedError@; the Haskell saver reports the same outcome as a
-- 'SaverUnsupported' value. No statement runs, so no row changes.
unsupportedOperation :: Text -> Either SaverError a
unsupportedOperation operation =
  Left (SaverUnsupported (operation <> " is not supported by the SQLite saver"))

-- | Report that deleting the checkpoints of runs is unsupported.
--
-- The SQLite saver does not implement @delete_for_runs@; no row changes.
deleteForRuns :: [Text] -> IO (Either SaverError ())
deleteForRuns _ = pure (unsupportedOperation "delete_for_runs")

-- | Report that copying a thread is unsupported.
--
-- The SQLite saver does not implement @copy_thread@; no row changes.
copyThread :: ThreadId -> ThreadId -> IO (Either SaverError ())
copyThread _ _ = pure (unsupportedOperation "copy_thread")

-- | Report that pruning a thread is unsupported.
--
-- The SQLite saver does not implement @prune@; no row changes.
prune :: [ThreadId] -> PruneStrategy -> IO (Either SaverError ())
prune _ _ = pure (unsupportedOperation "prune")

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
  withSaverConnection saver $ \connection -> do
    let typed = dumpsTyped checkpoint
        merged = checkpointMetadataJson (getCheckpointMetadata config metadata)
    withTransaction connection $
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

-- | Turn a SQLite exception into a saver failure.
backendFailure :: SQLError -> SaverError
backendFailure = SaverBackend . T.pack . show

-- | Whether a channel has a reserved negative write index.
isSpecialChannel :: Text -> Bool
isSpecialChannel channel = Map.member channel writesIdxMap

-- | Store the intermediate writes of one task at a checkpoint.
--
-- Every write keeps the caller's task identifier and task path, the channel and
-- the serialized value. The index is the one 'writesIdxMap' reserves for
-- @__error__@, @__scheduled__@, @__interrupt__@ and @__resume__@, and the
-- position in the call otherwise. A call whose channels are all special may
-- replace a row at the same task identifier and index; every other call ignores
-- a repeated one. A configuration without a checkpoint identifier is an
-- unsupported operation, and a SQLite failure becomes a 'SaverBackend' result.
putWrites ::
  forall v.
  SerdeType v =>
  SqliteSaver ->
  CheckpointConfig ->
  [(Text, v)] ->
  Text ->
  Text ->
  IO (Either SaverError ())
putWrites saver config writes taskId taskPath =
  case configCheckpoint config of
    Nothing ->
      pure (Left (SaverUnsupported "put_writes requires a checkpoint identifier"))
    Just checkpoint ->
      withSaverConnection saver $ \connection -> do
        let statement =
              writesInsertStatement (all (isSpecialChannel . fst) writes)
        withTransaction connection $
          mapM_
            (execute connection statement . writeRow checkpoint)
            (zip [0 ..] writes)
        pure (Right ())
  where
    writeRow checkpoint (position, (channel, value)) =
      let typed = dumpsTyped value
          index = Map.findWithDefault position channel writesIdxMap
       in ( unThreadId (configThreadId config)
          , maybe "" unCheckpointNamespace (configNamespace config)
          , unCheckpointId checkpoint
          , taskId
          , taskPath
          , index
          , channel
          , unTypeTag (typedTag typed)
          , typedPayload typed
          )

-- | Delete every checkpoint and pending write of a thread across all its
-- namespaces in one transaction.
--
-- Other threads keep their checkpoints and writes, and deleting a thread that
-- does not exist is a no-operation that succeeds. A SQLite failure becomes a
-- 'SaverBackend' result rather than an exception.
deleteThread :: SqliteSaver -> ThreadId -> IO (Either SaverError ())
deleteThread saver thread =
  withSaverConnection saver $ \connection -> do
    withTransaction connection $ do
      execute connection deleteCheckpointsByThread (Only (unThreadId thread))
      execute connection deleteWritesByThread (Only (unThreadId thread))
    pure (Right ())

-- | Read the checkpoint tuple addressed by a configuration.
--
-- With a checkpoint identifier the exact row is selected; without one, the row
-- with the greatest identifier in the thread and namespace is selected. A
-- missing thread, namespace or identifier returns no tuple. The tuple carries
-- the configuration of the found checkpoint, the decoded checkpoint and
-- metadata, the parent configuration only when the row names a non-empty
-- parent, and the pending writes ordered by task path, task identifier and
-- index.
getCheckpointTuple ::
  forall v.
  SerdeType v =>
  SqliteSaver ->
  CheckpointConfig ->
  IO (Either SaverError (Maybe (CheckpointTuple v)))
getCheckpointTuple saver config =
  withSaverConnection saver $ \connection -> do
    row <- selectCheckpointRow connection config
    case row of
      Nothing -> pure (Right Nothing)
      Just found -> do
        built <- buildCheckpointTuple saver connection found
        pure (Just <$> built)

-- | List the checkpoint tuples a base configuration, a metadata filter, a
-- @before@ cursor and a limit address, newest first by descending checkpoint
-- identifier.
--
-- A base configuration filters by thread and, when it names them, by namespace
-- and checkpoint identifier; no base configuration lists every thread and
-- namespace. Each metadata filter key adds a predicate on the stored JSON
-- metadata, and an invalid key returns an invalid-filter-key error before any
-- statement runs. A @before@ configuration excludes its checkpoint identifier
-- and every greater one, and a positive limit caps the result; a limit of zero
-- or less returns no tuple and no limit returns every matching tuple. Every
-- returned tuple carries the pending writes of its checkpoint in task-path,
-- task-identifier and index order. A SQLite failure becomes a 'SaverBackend'
-- result rather than an exception.
listCheckpoints ::
  forall v.
  SerdeType v =>
  SqliteSaver ->
  Maybe CheckpointConfig ->
  Map Text MetadataValue ->
  Maybe CheckpointConfig ->
  Maybe Int ->
  IO (Either SaverError [CheckpointTuple v])
listCheckpoints saver baseConfig metadataFilter before limit =
  case searchWhere baseConfig (Map.map Just metadataFilter) before limit of
    Left failure -> pure (Left failure)
    Right (statement, parameters) ->
      withSaverConnection saver $ \connection -> do
        rows <- query connection statement parameters :: IO [CheckpointRow]
        built <- traverse (buildCheckpointTuple saver connection) rows
        pure (sequence built)

-- | Return the delta history of each requested channel for the target
-- checkpoint.
--
-- The walk starts at the target, skips its own seed and writes, and follows
-- @parent_checkpoint_id@ through the stage-1 recursive query, so a parent
-- whose identifier sorts above its child is still reached. Each visited
-- ancestor is added to the chain of every channel that has not found its seed
-- yet and is deserialized once; the walk stops when every channel is seeded or
-- when it meets an identifier it has already visited, which terminates a parent
-- chain made into a loop by a re-put. The stage-2 query then reads the writes
-- of the visited ancestors, and each history carries the nearest stored value
-- as its seed and the writes oldest first. An empty channel list returns an
-- empty map before any query, a configuration without a checkpoint identifier
-- starts from the latest checkpoint, and a missing target returns one empty
-- history per channel. A SQLite failure becomes a 'SaverBackend' result rather
-- than an exception.
deltaChannelHistory ::
  forall v.
  SerdeType v =>
  SqliteSaver ->
  CheckpointConfig ->
  [Text] ->
  IO (Either SaverError (Map Text (DeltaChannelHistory v)))
deltaChannelHistory saver config channels
  | null channels = pure (Right Map.empty)
  | otherwise =
      withSaverConnection saver $ \connection -> do
        target <- resolveDeltaTarget connection config
        case target of
          Nothing -> pure (Right (emptyDeltaHistories channels))
          Just (thread, namespace, targetId) -> do
            walked <-
              streamDeltaWalk
                saver
                connection
                thread
                namespace
                targetId
                channels
            case walked of
              Left failure -> pure (Left failure)
              Right state -> do
                hasTaskPath <- readIORef (sqliteHasTaskPath saver)
                let channelsWithChains =
                      [ (channel, chain)
                      | channel <- channels
                      , let chain =
                              Map.findWithDefault
                                []
                                channel
                                (deltaWalkChains state)
                      , not (List.null chain)
                      ]
                    statement =
                      Query
                        ( stage2Sql
                            (map (length . snd) channelsWithChains)
                            hasTaskPath
                        )
                    parameters =
                      concat
                        [ SQLText thread
                            : SQLText namespace
                            : SQLText channel
                            : map SQLText chain
                        | (channel, chain) <- channelsWithChains
                        ]
                rows <-
                  ( if List.null channelsWithChains
                      then pure []
                      else query connection statement parameters
                  ) :: IO [DeltaWriteRow]
                pure $
                  assembleDeltaHistories
                    (sqliteSerde saver)
                    channels
                    (deltaWalkChains state)
                    (deltaWalkSeeds state)
                    rows

-- | Resolve the checkpoint a delta-history request targets: its exact
-- identifier when the configuration names one, or the greatest identifier in
-- the thread and namespace otherwise.
resolveDeltaTarget ::
  Connection ->
  CheckpointConfig ->
  IO (Maybe (Text, Text, Text))
resolveDeltaTarget connection config =
  case configCheckpoint config >>= nonEmptyCheckpoint of
    Just checkpoint ->
      pure (Just (thread, namespace, unCheckpointId checkpoint))
    Nothing -> do
      rows <-
        query connection checkpointSelectLatest (thread, namespace) ::
          IO [CheckpointRow]
      pure $ case rows of
        (_, _, checkpointText, _, _, _, _) : _ ->
          Just (thread, namespace, checkpointText)
        [] -> Nothing
  where
    thread = unThreadId (configThreadId config)
    namespace = unCheckpointNamespace (checkpointNamespace config)
    nonEmptyCheckpoint (CheckpointId text)
      | T.null text = Nothing
      | otherwise = Just (CheckpointId text)

-- | Stream the stage-1 rows through the merged ancestor walk, stopping as soon
-- as the walk reports that every channel is seeded or that the chain revisits
-- an identifier.
streamDeltaWalk ::
  forall v.
  SerdeType v =>
  SqliteSaver ->
  Connection ->
  Text ->
  Text ->
  Text ->
  [Text] ->
  IO (Either SaverError (DeltaWalkState v))
streamDeltaWalk saver connection thread namespace targetId channels =
  withStatement connection (Query stage1Sql) $ \statement -> do
    bind statement (thread, namespace, targetId, thread, namespace)
    let go state = do
          row <-
            nextRow statement ::
              IO (Maybe (Text, Maybe Text, Maybe ByteString))
          case row of
            Nothing -> pure (Right state)
            Just (checkpointText, storedType, storedCheckpoint) ->
              case
                  stepWalkWithRow
                    (sqliteSerde saver)
                    targetId
                    checkpointText
                    storedType
                    storedCheckpoint
                    state
                of
                  Left failure -> pure (Left failure)
                  Right (advanced, stop)
                    | stop -> pure (Right advanced)
                    | otherwise -> go advanced
    go (initialDeltaWalk channels)

-- | One empty history per requested channel, for a configuration whose target
-- checkpoint does not exist.
emptyDeltaHistories :: [Text] -> Map Text (DeltaChannelHistory v)
emptyDeltaHistories channels =
  Map.fromList
    [ (channel, DeltaChannelHistory [] Nothing)
    | channel <- channels
    ]

-- | Decode one checkpoint row and attach the configuration it names, its
-- pending writes and, when the row carries one, its parent configuration.
buildCheckpointTuple ::
  forall v.
  SerdeType v =>
  SqliteSaver ->
  Connection ->
  CheckpointRow ->
  IO (Either SaverError (CheckpointTuple v))
buildCheckpointTuple saver connection (threadText, namespaceText, checkpointText, parentText, storedType, storedCheckpoint, storedMetadata) =
  case decodeCheckpointRow (sqliteSerde saver) storedType storedCheckpoint storedMetadata of
    Left failure -> pure (Left failure)
    Right (checkpoint, metadata) -> do
      hasTaskPath <- readIORef (sqliteHasTaskPath saver)
      writeRows <-
        query
          connection
          (pendingWritesSql hasTaskPath)
          (threadText, namespaceText, checkpointText) ::
          IO [(Text, Text, Maybe Text, Maybe ByteString, Text, Int64)]
      pure $ do
        pendingWrites <- loadPendingWrites (sqliteSerde saver) writeRows
        Right
          CheckpointTuple
            { tupleConfig =
                namedConfig
                  (ThreadId threadText)
                  (CheckpointNamespace namespaceText)
                  (Just (CheckpointId checkpointText))
            , tupleCheckpoint = checkpoint
            , tupleMetadata = metadata
            , tupleParentConfig =
                parentConfig
                  (ThreadId threadText)
                  (CheckpointNamespace namespaceText)
                  parentText
            , tuplePendingWrites = Just pendingWrites
            }

-- | Select the checkpoint row a configuration addresses, either by its exact
-- identifier or by the greatest identifier in the thread and namespace.
selectCheckpointRow :: Connection -> CheckpointConfig -> IO (Maybe CheckpointRow)
selectCheckpointRow connection config =
  case configCheckpoint config of
    Just checkpoint -> do
      rows <-
        query
          connection
          checkpointSelectExact
          (thread, namespace, unCheckpointId checkpoint) ::
          IO [CheckpointRow]
      pure (firstRow rows)
    Nothing -> do
      rows <-
        query connection checkpointSelectLatest (thread, namespace) ::
          IO [CheckpointRow]
      pure (firstRow rows)
  where
    thread = unThreadId (configThreadId config)
    namespace = unCheckpointNamespace (checkpointNamespace config)
    firstRow rows = case rows of
      row : _ -> Just row
      [] -> Nothing

-- | Decode the checkpoint blob and the metadata JSON of one checkpoint row.
decodeCheckpointRow ::
  forall v.
  SerdeType v =>
  SerdeConfig ->
  Maybe Text ->
  Maybe ByteString ->
  Maybe ByteString ->
  Either SaverError (Checkpoint v, CheckpointMetadata)
decodeCheckpointRow serde storedType storedCheckpoint storedMetadata = do
  checkpoint <-
    case (storedType, storedCheckpoint) of
      (Just tag, Just payload) ->
        let decoded =
              loadsTyped serde (TypedValue (TypeTag tag) payload) ::
                Either SerdeError (Checkpoint v)
         in case decoded of
              Left failure -> Left (SaverDecode failure)
              Right value -> Right value
      _ ->
        Left
          ( SaverDecode
              (DecodeFailed (TypeTag "checkpoint") "checkpoint row has no type or payload")
          )
  metadata <- decodeCheckpointMetadata storedMetadata
  pure (checkpoint, metadata)

-- | The metadata of a checkpoint whose JSON column is absent or holds null.
emptyCheckpointMetadata :: CheckpointMetadata
emptyCheckpointMetadata =
  CheckpointMetadata
    { metadataSource = Nothing
    , metadataStep = Nothing
    , metadataParents = Map.empty
    , metadataRunId = Nothing
    , metadataCountersSinceDeltaSnapshot = Map.empty
    , metadataExtra = Map.empty
    }

-- | The serializer tag used to name a metadata decoding failure.
metadataBlobTag :: TypeTag
metadataBlobTag = TypeTag "LangGraph.Checkpoint.Base.CheckpointMetadata"

-- | Decode the UTF-8 JSON metadata column, treating an absent or null blob as
-- the empty metadata record and restoring the typed fields and extra values.
decodeCheckpointMetadata :: Maybe ByteString -> Either SaverError CheckpointMetadata
decodeCheckpointMetadata Nothing = Right emptyCheckpointMetadata
decodeCheckpointMetadata (Just blob) =
  case Aeson.eitherDecodeStrict' blob of
    Left reason -> Left (SaverDecode (DecodeFailed metadataBlobTag (T.pack reason)))
    Right value -> checkpointMetadataFromJson value

-- | Restore a checkpoint metadata record from the JSON object a put stored.
checkpointMetadataFromJson :: Value -> Either SaverError CheckpointMetadata
checkpointMetadataFromJson Null = Right emptyCheckpointMetadata
checkpointMetadataFromJson (Object fields) =
  Right (List.foldl' addField emptyCheckpointMetadata (KeyMap.toList fields))
  where
    addField metadata (key, value) =
      let name = AesonKey.toText key
       in case (name, value) of
            ("source", String source) ->
              case checkpointSourceFromText source of
                Just found -> metadata {metadataSource = Just found}
                Nothing -> insertExtra metadata key value
            ("step", Number _) ->
              case jsonInt value of
                Just step -> metadata {metadataStep = Just step}
                Nothing -> insertExtra metadata key value
            ("parents", Object parents) ->
              metadata {metadataParents = parentsFromJson parents}
            ("run_id", String runId) ->
              metadata {metadataRunId = Just runId}
            ("counters_since_delta_snapshot", Object counters) ->
              metadata
                { metadataCountersSinceDeltaSnapshot =
                    countersFromJson counters
                }
            (_, Null) -> metadata
            _ -> insertExtra metadata key value
    insertExtra metadata key value =
      metadata
        { metadataExtra =
            Map.insert
              (AesonKey.toText key)
              (jsonMetadataValue value)
              (metadataExtra metadata)
        }
checkpointMetadataFromJson _ =
  Left
    ( SaverDecode
        (DecodeFailed metadataBlobTag "checkpoint metadata must be a JSON object")
    )

-- | Parse a checkpoint source name from its stored text.
checkpointSourceFromText :: Text -> Maybe CheckpointSource
checkpointSourceFromText source =
  case source of
    "input" -> Just SourceInput
    "loop" -> Just SourceLoop
    "update" -> Just SourceUpdate
    "fork" -> Just SourceFork
    _ -> Nothing

-- | Restore the parent map from a JSON object keyed by namespace.
parentsFromJson :: KeyMap.KeyMap Value -> Map CheckpointNamespace CheckpointId
parentsFromJson parents =
  Map.fromList
    [ (CheckpointNamespace (AesonKey.toText key), CheckpointId identifier)
    | (key, String identifier) <- KeyMap.toList parents
    ]

-- | Restore the counters-since-delta-snapshot map from a JSON object whose
-- values are two-element arrays.
countersFromJson :: KeyMap.KeyMap Value -> Map Text (Int, Int)
countersFromJson counters =
  Map.fromList
    [ (AesonKey.toText channel, pair)
    | (channel, Array values) <- KeyMap.toList counters
    , Just pair <- [counterPair (toList values)]
    ]
  where
    counterPair [updates, supersteps] =
      (,) <$> jsonInt updates <*> jsonInt supersteps
    counterPair _ = Nothing

-- | Decode an integral JSON number.
jsonInt :: Value -> Maybe Int
jsonInt value =
  case Aeson.fromJSON value :: Aeson.Result Int of
    Aeson.Success number -> Just number
    Aeson.Error _ -> Nothing

-- | Restore one extra metadata value from its JSON form.
jsonMetadataValue :: Value -> MetadataValue
jsonMetadataValue value =
  case value of
    String text -> MetaText text
    Number _ ->
      case Aeson.fromJSON value :: Aeson.Result Int of
        Aeson.Success number -> MetaInt number
        Aeson.Error _ ->
          case Aeson.fromJSON value :: Aeson.Result Double of
            Aeson.Success number -> MetaDouble number
            Aeson.Error _ -> MetaDouble 0
    Bool boolean -> MetaBool boolean
    Object fields ->
      MetaMap
        ( Map.fromList
            [ (AesonKey.toText key, jsonMetadataValue field)
            | (key, field) <- KeyMap.toList fields
            ]
        )
    Array values -> MetaList (map jsonMetadataValue (toList values))
    Null -> MetaText ""

-- | The configuration that names a thread, namespace and optional checkpoint
-- and carries no metadata values.
namedConfig ::
  ThreadId ->
  CheckpointNamespace ->
  Maybe CheckpointId ->
  CheckpointConfig
namedConfig thread namespace checkpoint =
  CheckpointConfig
    { configThreadId = thread
    , configNamespace = Just namespace
    , configCheckpoint = checkpoint
    , configMetadata = Map.empty
    , configExtra = Map.empty
    }

-- | The parent configuration, present only when the stored parent identifier
-- is non-empty.
parentConfig ::
  ThreadId ->
  CheckpointNamespace ->
  Maybe Text ->
  Maybe CheckpointConfig
parentConfig thread namespace storedParent =
  case storedParent of
    Just parent | not (T.null parent) ->
      Just (namedConfig thread namespace (Just (CheckpointId parent)))
    _ -> Nothing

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
