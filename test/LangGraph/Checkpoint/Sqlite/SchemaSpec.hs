module LangGraph.Checkpoint.Sqlite.SchemaSpec (spec) where

import Control.Concurrent.MVar (isEmptyMVar, withMVar)
import Control.Exception (SomeException, evaluate, try)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.IORef (newIORef, readIORef)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import qualified System.Directory as Directory
import System.FilePath ((</>))
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldSatisfy
  , shouldBe
  )

import Database.SQLite.Simple
  ( Only (..)
  , Query (..)
  , close
  , execute_
  , open
  , query
  , query_
  )
import Database.SQLite.Simple.Internal (Connection (Connection))
import Database.SQLite3 (SQLOpenFlag (SQLOpenReadOnly), SQLVFS (SQLVFSDefault), open2)
import LangGraph.Checkpoint.Base
  ( CheckpointSaver (saverGetTuple)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  )
import LangGraph.Checkpoint.Sqlite
  ( SqliteSaver
      ( sqliteConnection
      , sqliteHasTaskPath
      , sqliteSerde
      , sqliteSetupDone
      )
  , closeSqliteSaver
  , newSqliteSaver
  , newSqliteSaverFromConnection
  , sqliteCheckpointSaver
  , sqliteSetup
  , withSqliteSaver
  )
import LangGraph.Checkpoint.Sqlite.Delta (stage2Sql)
import LangGraph.Checkpoint.Sqlite.Utils (pendingWritesSql)

-- | The sqlite-simple column layout of a single row from @PRAGMA table_info@.
type PragmaRow = (Int64, Text, Text, Int, Maybe Text, Int64)

-- | A column of a table: its name, declared type, not-null flag, default and
-- position in the primary key (@0@ when it is not part of it).
type ColumnDefinition = (Text, Text, Int, Maybe Text, Int64)

-- | The statement that creates the @checkpoints@ table in the missing-table
-- test, matching the schema of the saver.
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

-- | The statement that creates a @writes@ table as it looked before the
-- @task_path@ column existed, for the migration test.
legacyWritesCreateTable :: Query
legacyWritesCreateTable =
  "CREATE TABLE writes ("
    <> "  thread_id TEXT NOT NULL,"
    <> "  checkpoint_ns TEXT NOT NULL DEFAULT '',"
    <> "  checkpoint_id TEXT NOT NULL,"
    <> "  task_id TEXT NOT NULL,"
    <> "  idx INTEGER NOT NULL,"
    <> "  channel TEXT NOT NULL,"
    <> "  type TEXT,"
    <> "  value BLOB,"
    <> "  PRIMARY KEY (thread_id, checkpoint_ns, checkpoint_id, task_id, idx)"
    <> ")"

-- | The complete definition of the @checkpoints@ table.
expectedCheckpointDefinition :: [ColumnDefinition]
expectedCheckpointDefinition =
  [ ("thread_id", "TEXT", 1, Nothing, 1)
  , ("checkpoint_ns", "TEXT", 1, Just "''", 2)
  , ("checkpoint_id", "TEXT", 1, Nothing, 3)
  , ("parent_checkpoint_id", "TEXT", 0, Nothing, 0)
  , ("type", "TEXT", 0, Nothing, 0)
  , ("checkpoint", "BLOB", 0, Nothing, 0)
  , ("metadata", "BLOB", 0, Nothing, 0)
  ]

-- | The complete definition of the @writes@ table.
expectedWritesDefinition :: [ColumnDefinition]
expectedWritesDefinition =
  [ ("thread_id", "TEXT", 1, Nothing, 1)
  , ("checkpoint_ns", "TEXT", 1, Just "''", 2)
  , ("checkpoint_id", "TEXT", 1, Nothing, 3)
  , ("task_id", "TEXT", 1, Nothing, 4)
  , ("task_path", "TEXT", 1, Just "''", 0)
  , ("idx", "INTEGER", 1, Nothing, 5)
  , ("channel", "TEXT", 1, Nothing, 0)
  , ("type", "TEXT", 0, Nothing, 0)
  , ("value", "BLOB", 0, Nothing, 0)
  ]

spec :: Spec
spec = describe "LangGraph.Checkpoint.Sqlite" $ do
  it "withSqliteSaver opens a file, sets up the schema on first use and leaves a readable database" $ do
    path <- tempDbPath
    _ <- withSqliteSaver checkpointSerdeConfig path $ \saver -> runSetupProbe saver
    checkpoints <- tableColumns path "checkpoints"
    writes <- tableColumns path "writes"
    checkpoints `shouldSatisfy` hasCheckpointColumns
    writes `shouldSatisfy` hasWritesColumns

  it "newSqliteSaver sets up the schema on first use and exposes its configuration" $ do
    path <- tempDbPath
    saver <- newSqliteSaver checkpointSerdeConfig path
    sqliteSerde saver `shouldBe` checkpointSerdeConfig
    setupDoneBefore <- readIORef (sqliteSetupDone saver)
    setupDoneBefore `shouldBe` False
    runSetupProbe saver
    setupDoneAfter <- readIORef (sqliteSetupDone saver)
    setupDoneAfter `shouldBe` True
    hasTaskPath <- readIORef (sqliteHasTaskPath saver)
    hasTaskPath `shouldBe` True
    checkpoints <- tableColumns path "checkpoints"
    writes <- tableColumns path "writes"
    checkpoints `shouldSatisfy` hasCheckpointColumns
    writes `shouldSatisfy` hasWritesColumns
    closeSqliteSaver saver
    removeDb path

  it "newSqliteSaverFromConnection wraps an existing connection with the schema" $ do
    path <- tempDbPath
    conn <- open path
    saver <- newSqliteSaverFromConnection checkpointSerdeConfig conn
    runSetupProbe saver
    checkpoints <- tableColumns path "checkpoints"
    writes <- tableColumns path "writes"
    checkpoints `shouldSatisfy` hasCheckpointColumns
    writes `shouldSatisfy` hasWritesColumns
    closeSqliteSaver saver
    removeDb path

  it "closeSqliteSaver empties the connection variable" $ do
    path <- tempDbPath
    saver <- newSqliteSaver checkpointSerdeConfig path
    emptyBefore <- isEmptyMVar (sqliteConnection saver)
    emptyBefore `shouldSatisfy` not
    closeSqliteSaver saver
    emptyAfter <- isEmptyMVar (sqliteConnection saver)
    emptyAfter `shouldSatisfy` id

  it "creates the two tables with the specified columns and keys and runs set-up twice" $ do
    path <- tempDbPath
    first <- open path
    sqliteSetup first
    close first
    second <- open path
    sqliteSetup second
    close second
    checkpoints <- tableDefinition path "checkpoints"
    writes <- tableDefinition path "writes"
    checkpoints `shouldBe` expectedCheckpointDefinition
    writes `shouldBe` expectedWritesDefinition
    removeDb path

  it "enables WAL and creates only the missing tables" $ do
    path <- tempDbPath
    connection <- open path
    execute_ connection checkpointsCreateTable
    execute_
      connection
      "INSERT INTO checkpoints (thread_id, checkpoint_ns, checkpoint_id) VALUES ('t', '', 'c')"
    sqliteSetup connection
    journalMode <- query_ connection "PRAGMA journal_mode" :: IO [Only Text]
    journalMode `shouldBe` [Only "wal"]
    close connection
    writes <- tableDefinition path "writes"
    writes `shouldBe` expectedWritesDefinition
    connection' <- open path
    rows <- query_ connection' "SELECT thread_id FROM checkpoints" :: IO [Only Text]
    rows `shouldBe` [Only "t"]
    close connection'
    removeDb path

  it "leaves a second set-up with no schema change" $ do
    path <- tempDbPath
    connection <- open path
    sqliteSetup connection
    before <- query_ connection "PRAGMA schema_version" :: IO [Only Int64]
    sqliteSetup connection
    after <- query_ connection "PRAGMA schema_version" :: IO [Only Int64]
    after `shouldBe` before
    close connection
    removeDb path

  it "migrates a legacy writes table twice and reads the row with an empty task path" $ do
    path <- tempDbPath
    connection <- open path
    execute_ connection legacyWritesCreateTable
    execute_
      connection
      "INSERT INTO writes VALUES ('t', '', 'c', 'old-task', 0, 'ch', 'null', X'')"
    sqliteSetup connection
    before <- query_ connection "PRAGMA schema_version" :: IO [Only Int64]
    sqliteSetup connection
    after <- query_ connection "PRAGMA schema_version" :: IO [Only Int64]
    after `shouldBe` before
    rows <-
      query_ connection "SELECT task_id, task_path FROM writes WHERE checkpoint_id = 'c'" ::
        IO [(Text, Text)]
    rows `shouldBe` [("old-task", "")]
    columns <- tableColumns path "writes"
    length (filter (== "task_path") (map T.toLower columns)) `shouldBe` 1
    close connection
    removeDb path

  it "reads a read-only legacy database and its delta history with an empty task path" $ do
    path <- tempDbPath
    writable <- open path
    execute_ writable checkpointsCreateTable
    execute_ writable legacyWritesCreateTable
    execute_
      writable
      "INSERT INTO writes VALUES ('t', '', 'c', 'old-task', 0, 'ch', 'null', X'')"
    execute_ writable "PRAGMA journal_mode = WAL"
    close writable

    readOnly <- openReadOnly path
    saver <- newSqliteSaverFromConnection checkpointSerdeConfig readOnly
    runSetupProbe saver
    hasTaskPath <- readIORef (sqliteHasTaskPath saver)
    hasTaskPath `shouldBe` False

    pending <-
      withMVar (sqliteConnection saver) $ \connection ->
        query connection (pendingWritesSql False) (("t", "", "c") :: (Text, Text, Text)) ::
          IO [(Text, Text, Maybe Text, Maybe ByteString, Text, Int64)]
    pending `shouldBe` [("old-task", "ch", Just "null", Just "", "", 0)]

    history <-
      withMVar (sqliteConnection saver) $ \connection ->
        query
          connection
          (Query (stage2Sql [1] False))
          (("t", "", "ch", "c") :: (Text, Text, Text, Text)) ::
          IO [(Text, Text, Text, Int64, Maybe Text, Maybe ByteString, Text)]
    history `shouldBe` [("c", "ch", "old-task", 0, Just "null", Just "", "")]

    closeSqliteSaver saver
    removeDb path

  it "withSqliteSaver closes the connection when the action raises" $ do
    path <- tempDbPath
    result <-
      try
        ( withSqliteSaver checkpointSerdeConfig path $ \saver ->
            runSetupProbe saver >> evaluate (error "boom")
        ) ::
        IO (Either SomeException ())
    result `shouldSatisfy` isLeft
    checkpoints <- tableColumns path "checkpoints"
    writes <- tableColumns path "writes"
    checkpoints `shouldSatisfy` hasCheckpointColumns
    writes `shouldSatisfy` hasWritesColumns
    wal <- Directory.doesFileExist (path <> "-wal")
    wal `shouldBe` False

-- | Trigger the lazy schema set-up by reading a checkpoint that does not exist.
runSetupProbe :: SqliteSaver -> IO ()
runSetupProbe saver = do
  result <-
    saverGetTuple
      (sqliteCheckpointSaver saver :: CheckpointSaver Text)
      (rootConfig (ThreadId "schema-setup-probe"))
  case result of
    Right _ -> pure ()
    Left failure ->
      expectationFailure ("schema set-up probe failed: " <> show failure)
        >> fail "unreachable after expectationFailure"

-- | The column names of a table, from @PRAGMA table_info@; empty when the
-- table does not exist.
tableColumns :: FilePath -> Text -> IO [Text]
tableColumns path table = do
  rows <- tableInfo path table
  pure [ name | (_cid, name, _type, _notNull, _default, _pk) <- rows ]

-- | The full definition of a table, from @PRAGMA table_info@; the empty list
-- when the table does not exist.
tableDefinition :: FilePath -> Text -> IO [ColumnDefinition]
tableDefinition path table = do
  rows <- tableInfo path table
  pure
    [ (name, columnType, notNull, defaultValue, primaryKey)
    | (_cid, name, columnType, notNull, defaultValue, primaryKey) <- rows
    ]

-- | The rows of @PRAGMA table_info@ for a table: cid, name, type, not-null
-- flag, default value and primary-key position.
tableInfo :: FilePath -> Text -> IO [PragmaRow]
tableInfo path table = do
  conn <- open path
  rows <- query_ conn (Query ("PRAGMA table_info(" <> table <> ")")) :: IO [PragmaRow]
  close conn
  pure rows

-- | The checkpoints table exists and has every required column.
hasCheckpointColumns :: [Text] -> Bool
hasCheckpointColumns cols =
  Set.isSubsetOf expectedCheckpoint (Set.fromList (map T.toLower cols))
  where
    expectedCheckpoint =
      Set.fromList
        [ "thread_id"
        , "checkpoint_ns"
        , "checkpoint_id"
        , "parent_checkpoint_id"
        , "type"
        , "checkpoint"
        , "metadata"
        ]

-- | The writes table exists and has every required column.
hasWritesColumns :: [Text] -> Bool
hasWritesColumns cols =
  Set.isSubsetOf expectedWrites (Set.fromList (map T.toLower cols))
  where
    expectedWrites =
      Set.fromList
        [ "thread_id"
        , "checkpoint_ns"
        , "checkpoint_id"
        , "task_id"
        , "task_path"
        , "idx"
        , "channel"
        , "type"
        , "value"
        ]

-- | Open a database file read-only, mirroring the @mode=ro@ URI of the Python
-- legacy test. The internal constructor is used because sqlite-simple only
-- exposes a read-write 'open'.
openReadOnly :: FilePath -> IO Connection
openReadOnly path = do
  database <- open2 (T.pack path) [SQLOpenReadOnly] SQLVFSDefault
  counter <- newIORef 0
  pure (Connection database counter)

-- | A unique database file path in the temporary directory, so tests never
-- collide on the same file.
tempDbPath :: IO FilePath
tempDbPath = do
  now <- getCurrentTime
  dir <- Directory.getTemporaryDirectory
  pure $ dir </> ("a2a-langgraph-checkpoint-sqlite-" <> show now <> ".db")

-- | Remove the database and its write-ahead-logging siblings.
removeDb :: FilePath -> IO ()
removeDb path =
  mapM_ removeIfExists [ path, path <> "-wal", path <> "-shm" ]
  where
    removeIfExists p = do
      exists <- Directory.doesFileExist p
      if exists then Directory.removeFile p else pure ()
