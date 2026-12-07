-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The tests of the SQLite saver shared by several runner threads.
module LangGraph.Checkpoint.Sqlite.ConcurrencySpec (spec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, replicateM)
import Data.IORef (readIORef)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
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
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , SaverError
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  )
import LangGraph.Checkpoint.Sqlite
  ( SqliteSaver (sqliteSetupDone)
  , closeSqliteSaver
  , newSqliteSaver
  , sqliteCheckpointSaver
  , withSqliteSaver
  )

-- | The tests of the SQLite saver under concurrent use.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Sqlite concurrency" $ do
  it "accepts four concurrent puts on one saver and lists exactly four checkpoints" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          threads = [ThreadId ("thread-" <> T.pack (show number)) | number <- [1 .. 4 :: Int]]
      gate <- newEmptyMVar
      done <- newEmptyMVar
      forM_ threads $ \thread -> do
        _ <- forkIO $ do
          readMVar gate
          outcome <-
            try
              ( saverPut
                  checkpointSaver
                  (rootConfig thread)
                  (testCheckpoint (checkpointIdFor thread) (unThreadId thread))
                  (testMetadata 1)
                  (Map.singleton "msg" (VersionInt 1))
              ) ::
              IO (Either SomeException (Either SaverError CheckpointConfig))
          putMVar done outcome
        pure ()
      putMVar gate ()
      outcomes <- replicateM (length threads) (takeMVar done)
      mapM_ expectPut outcomes
      listed <-
        expectRight
          =<< saverList checkpointSaver Nothing Map.empty Nothing Nothing
      length listed `shouldBe` length threads
      List.sort (map (configThreadId . tupleConfig) listed) `shouldBe` threads
      List.sort (map (configCheckpoint . tupleConfig) listed)
        `shouldBe` map (Just . checkpointIdFor) threads

  it "runs set-up once when eight threads first use a new file" $ do
    path <- tempDbPath
    saver <- newSqliteSaver checkpointSerdeConfig path
    let cleanup = closeSqliteSaver saver >> removeDb path
    (`finally` cleanup) $ do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          threads = [ThreadId ("thread-" <> T.pack (show number)) | number <- [1 .. 8 :: Int]]
      setupBefore <- readIORef (sqliteSetupDone saver)
      setupBefore `shouldBe` False
      gate <- newEmptyMVar
      done <- newEmptyMVar
      forM_ threads $ \thread -> do
        _ <- forkIO $ do
          readMVar gate
          outcome <-
            try
              ( saverPut
                  checkpointSaver
                  (rootConfig thread)
                  (testCheckpoint (checkpointIdFor thread) (unThreadId thread))
                  (testMetadata 1)
                  (Map.singleton "msg" (VersionInt 1))
              ) ::
              IO (Either SomeException (Either SaverError CheckpointConfig))
          putMVar done outcome
        pure ()
      putMVar gate ()
      outcomes <- replicateM (length threads) (takeMVar done)
      mapM_ expectPut outcomes
      setupAfter <- readIORef (sqliteSetupDone saver)
      setupAfter `shouldBe` True
      listed <-
        expectRight
          =<< saverList checkpointSaver Nothing Map.empty Nothing Nothing
      length listed `shouldBe` length threads
      List.sort (map (configThreadId . tupleConfig) listed) `shouldBe` threads

-- | The checkpoint identifier a thread stores.
checkpointIdFor :: ThreadId -> CheckpointId
checkpointIdFor thread = CheckpointId ("cp-" <> unThreadId thread)

-- | Fail the test unless a concurrent put completed successfully.
expectPut ::
  Either SomeException (Either SaverError CheckpointConfig) ->
  IO ()
expectPut outcome =
  case outcome of
    Left exception ->
      expectationFailure ("a concurrent put raised " <> show exception)
        >> fail "unreachable after expectationFailure"
    Right (Left failure) ->
      expectationFailure ("a concurrent put failed with " <> show failure)
        >> fail "unreachable after expectationFailure"
    Right (Right _) -> pure ()

-- | A loop metadata record at the given step.
testMetadata :: Int -> CheckpointMetadata
testMetadata step =
  CheckpointMetadata
    { metadataSource = Just SourceLoop
    , metadataStep = Just step
    , metadataParents = Map.empty
    , metadataRunId = Nothing
    , metadataCountersSinceDeltaSnapshot = Map.empty
    , metadataExtra = Map.empty
    }

-- | A checkpoint holding one text value in the @msg@ channel.
testCheckpoint :: CheckpointId -> Text -> Checkpoint Text
testCheckpoint identifier value =
  Checkpoint
    { checkpointVersion = 1
    , checkpointId = identifier
    , checkpointTimestamp = testTime
    , checkpointValues = Map.singleton "msg" value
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
  pure $ dir </> ("a2a-langgraph-checkpoint-sqlite-concurrency-" <> show now <> ".db")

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
