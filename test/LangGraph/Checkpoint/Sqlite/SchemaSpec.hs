module LangGraph.Checkpoint.Sqlite.SchemaSpec (spec) where

import Control.Concurrent.MVar (isEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, evaluate, try)
import Data.Either (isLeft)
import Data.Int (Int64)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import qualified System.Directory as Directory
import System.FilePath ((</>))
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldSatisfy
  , shouldBe
  )

import Database.SQLite.Simple (Query (..), close, open, query_)
import LangGraph.Checkpoint.Base (checkpointSerdeConfig)
import LangGraph.Checkpoint.Sqlite
  ( SqliteSaver (sqliteConnection, sqliteSerde)
  , closeSqliteSaver
  , newSqliteSaver
  , newSqliteSaverFromConnection
  , sqliteSetup
  , withSqliteSaver
  )

-- | The sqlite-simple column layout of a single row from @PRAGMA table_info@.
type PragmaRow = (Int64, Text, Text, Int, Maybe Text, Int64)

spec :: Spec
spec = describe "LangGraph.Checkpoint.Sqlite" $ do
  it "withSqliteSaver opens a file, sets up the schema and leaves a readable database" $ do
    path <- tempDbPath
    _ <- withSqliteSaver checkpointSerdeConfig path $ \_saver -> pure ()
    checkpoints <- tableColumns path "checkpoints"
    writes <- tableColumns path "writes"
    checkpoints `shouldSatisfy` hasCheckpointColumns
    writes `shouldSatisfy` hasWritesColumns

  it "newSqliteSaver sets up the schema and exposes its configuration" $ do
    path <- tempDbPath
    saver <- newSqliteSaver checkpointSerdeConfig path
    sqliteSerde saver `shouldBe` checkpointSerdeConfig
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

  it "runs sqliteSetup twice on one connection without error" $ do
    path <- tempDbPath
    saver <- newSqliteSaver checkpointSerdeConfig path
    connection <- takeMVar (sqliteConnection saver)
    sqliteSetup connection
    sqliteSetup connection
    putMVar (sqliteConnection saver) connection
    checkpoints <- tableColumns path "checkpoints"
    writes <- tableColumns path "writes"
    checkpoints `shouldSatisfy` hasCheckpointColumns
    writes `shouldSatisfy` hasWritesColumns
    closeSqliteSaver saver
    removeDb path

  it "withSqliteSaver closes the connection when the action raises" $ do
    path <- tempDbPath
    result <-
      try (withSqliteSaver checkpointSerdeConfig path $ \_saver -> evaluate (error "boom")) ::
        IO (Either SomeException ())
    result `shouldSatisfy` isLeft
    checkpoints <- tableColumns path "checkpoints"
    writes <- tableColumns path "writes"
    checkpoints `shouldSatisfy` hasCheckpointColumns
    writes `shouldSatisfy` hasWritesColumns
    wal <- Directory.doesFileExist (path <> "-wal")
    wal `shouldBe` False

-- | The column names of a table, from @PRAGMA table_info@; empty when the
-- table does not exist.
tableColumns :: FilePath -> Text -> IO [Text]
tableColumns path table = do
  conn <- open path
  rows <- query_ conn (Query ("PRAGMA table_info(" <> table <> ")")) :: IO [PragmaRow]
  close conn
  pure [ name | (_cid, name, _type, _notnull, _default, _pk) <- rows ]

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
