module LangGraph.Checkpoint.Sqlite.ListSpec (spec) where

import Control.Exception (finally)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), getCurrentTime)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  )

import LangGraph.Checkpoint.Base
  ( ChannelVersion (..)
  , Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  )
import LangGraph.Checkpoint.Sqlite
  ( SqliteSaver
  , sqliteCheckpointSaver
  , withSqliteSaver
  )

-- | The tests of the SQLite saver's list operation and its base-configuration
-- filters.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Sqlite list" $ do
  it "lists the root and inner checkpoints of thread-2" $
    withTempSaver $ \saver -> do
      store saver (rootConfig (ThreadId "thread-1")) (testCheckpoint "thread-1-cp")
      store saver (rootConfig (ThreadId "thread-2")) (testCheckpoint "thread-2-root")
      store
        saver
        ((rootConfig (ThreadId "thread-2")) {configNamespace = Just (CheckpointNamespace "inner")})
        (testCheckpoint "thread-2-inner")
      tuples <- listTuples saver (Just (rootConfig (ThreadId "thread-2")))
      map (configThreadId . tupleConfig) tuples
        `shouldBe` [ThreadId "thread-2", ThreadId "thread-2"]
      map (configNamespace . tupleConfig) tuples
        `shouldBe` [Just (CheckpointNamespace ""), Just (CheckpointNamespace "inner")]

  it "returns an empty list for thread-1 when thread-2 is asked for" $
    withTempSaver $ \saver -> do
      store saver (rootConfig (ThreadId "thread-1")) (testCheckpoint "thread-1-only")
      tuples <- listTuples saver (Just (rootConfig (ThreadId "thread-2")))
      tuples `shouldBe` []

  it "lists every thread and namespace when no base configuration is given" $
    withTempSaver $ \saver -> do
      store saver (rootConfig (ThreadId "thread-1")) (testCheckpoint "cp-1")
      store saver (rootConfig (ThreadId "thread-2")) (testCheckpoint "cp-2")
      store
        saver
        ((rootConfig (ThreadId "thread-2")) {configNamespace = Just (CheckpointNamespace "inner")})
        (testCheckpoint "cp-3")
      tuples <- listTuples saver Nothing
      map (configCheckpoint . tupleConfig) tuples
        `shouldBe` [ Just (CheckpointId "cp-3")
                   , Just (CheckpointId "cp-2")
                   , Just (CheckpointId "cp-1")
                   ]
      map (configThreadId . tupleConfig) tuples
        `shouldBe` [ThreadId "thread-2", ThreadId "thread-2", ThreadId "thread-1"]
      map (configNamespace . tupleConfig) tuples
        `shouldBe` [ Just (CheckpointNamespace "inner")
                   , Just (CheckpointNamespace "")
                   , Just (CheckpointNamespace "")
                   ]

-- | List checkpoint tuples through the saver, failing the test on an error.
listTuples ::
  SqliteSaver ->
  Maybe CheckpointConfig ->
  IO [CheckpointTuple Text]
listTuples saver config =
  expectRight
    =<< saverList
      (sqliteCheckpointSaver saver)
      config
      Map.empty
      Nothing
      Nothing

-- | Store one checkpoint with a loop metadata record and ignore its result.
store :: SqliteSaver -> CheckpointConfig -> Checkpoint Text -> IO ()
store saver config checkpoint = do
  _ <-
    expectRight
      =<< saverPut
        (sqliteCheckpointSaver saver)
        config
        checkpoint
        testMetadata
        (Map.singleton "msg" (VersionInt 1))
  pure ()

-- | A loop metadata record at step one.
testMetadata :: CheckpointMetadata
testMetadata =
  CheckpointMetadata
    { metadataSource = Just SourceLoop
    , metadataStep = Just 1
    , metadataParents = Map.empty
    , metadataRunId = Nothing
    , metadataCountersSinceDeltaSnapshot = Map.empty
    , metadataExtra = Map.empty
    }

-- | A checkpoint holding one text value in the @msg@ channel.
testCheckpoint :: Text -> Checkpoint Text
testCheckpoint identifier =
  Checkpoint
    { checkpointVersion = 1
    , checkpointId = CheckpointId identifier
    , checkpointTimestamp = testTime
    , checkpointValues = Map.singleton "msg" "hello"
    , checkpointChannelVersions = Map.singleton "msg" (VersionInt 1)
    , checkpointVersionsSeen = Map.empty
    , checkpointUpdatedChannels = Nothing
    }

-- | The timestamp every test checkpoint carries.
testTime :: UTCTime
testTime = UTCTime (fromGregorian 2024 1 1) 0

-- | Open a temporary SQLite saver around one action and remove its file after.
withTempSaver :: (SqliteSaver -> IO a) -> IO a
withTempSaver action = do
  path <- tempDbPath
  withSqliteSaver checkpointSerdeConfig path action `finally` removeDb path

-- | A unique database file path in the temporary directory, so tests never
-- collide on the same file.
tempDbPath :: IO FilePath
tempDbPath = do
  now <- getCurrentTime
  dir <- getTemporaryDirectory
  pure $ dir </> ("a2a-langgraph-checkpoint-sqlite-list-" <> show now <> ".db")

-- | Remove the database and its write-ahead-logging siblings.
removeDb :: FilePath -> IO ()
removeDb path =
  mapM_ removeIfExists [path, path <> "-wal", path <> "-shm"]
  where
    removeIfExists file = do
      exists <- doesFileExist file
      if exists then removeFile file else pure ()

-- | Unwrap a successful saver result or fail the test.
expectRight :: Show e => Either e a -> IO a
expectRight result =
  case result of
    Right value -> pure value
    Left failure ->
      expectationFailure ("expected a successful result, got " <> show failure)
        >> fail "unreachable after expectationFailure"
