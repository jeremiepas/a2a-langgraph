-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The tests of the SQLite saver shared by several runner threads.
module LangGraph.Checkpoint.Sqlite.ConcurrencySpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
  ( MVar
  , newEmptyMVar
  , putMVar
  , readMVar
  , takeMVar
  , tryReadMVar
  )
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, replicateM)
import Data.IORef (readIORef)
import qualified Data.List as List
import Data.Map.Strict (Map)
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
  , shouldSatisfy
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
  , PendingWrite (..)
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

  it "never lists a half-inserted batch of writes" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          thread = ThreadId "batch-thread"
          config = rootConfig thread
          expectedBatches =
            Map.fromList
              [ (unCheckpointId (batchCheckpointId number), batchWrites number)
              | number <- [1 .. batchCount]
              ]
      gate <- newEmptyMVar
      writerDone <- newEmptyMVar
      writerFinished <- newEmptyMVar
      readerDone <- newEmptyMVar
      _ <- forkIO $ do
        readMVar gate
        outcome <-
          try (writeBatches checkpointSaver config) ::
            IO (Either SomeException (Either SaverError ()))
        putMVar writerDone outcome
        putMVar writerFinished ()
      _ <- forkIO $ do
        readMVar gate
        listings <- collectListings checkpointSaver thread writerFinished
        putMVar readerDone listings
      putMVar gate ()
      writerOutcome <- takeMVar writerDone
      listings <- takeMVar readerDone
      expectBatchWriter writerOutcome
      unwrapped <- traverse expectRight listings
      mapM_ (checkWholeOrNoBatch expectedBatches) (concat unwrapped)
      let finalTuples = List.last unwrapped
      length finalTuples `shouldBe` batchCount
      mapM_ (checkWholeBatch expectedBatches) finalTuples

-- | How many distinct batches the writer stores.
batchCount :: Int
batchCount = 40

-- | How many writes one batch holds.
batchWriteCount :: Int
batchWriteCount = 4

-- | The checkpoint identifier one batch writes its writes to.
batchCheckpointId :: Int -> CheckpointId
batchCheckpointId number =
  CheckpointId ("batch-cp-" <> T.pack (show number))

-- | The task identifier one batch stores its writes under.
batchTaskId :: Int -> Text
batchTaskId number = "batch-task-" <> T.pack (show number)

-- | The task path one batch stores its writes under.
batchTaskPath :: Int -> Text
batchTaskPath number = "~pull, " <> T.pack (show number)

-- | The name of one channel in a batch.
batchChannel :: Int -> Text
batchChannel index = "batch-ch-" <> T.pack (show index)

-- | The text value one write of a batch holds.
batchValue :: Int -> Int -> Text
batchValue number index =
  "value-" <> T.pack (show number) <> "-" <> T.pack (show index)

-- | The writes one batch stores, in the order a read must replay them: the
-- index within the task rises with the channel number.
batchWrites :: Int -> [PendingWrite Text]
batchWrites number =
  [ PendingWrite
      (batchTaskId number)
      (batchChannel index)
      (batchValue number index)
  | index <- [1 .. batchWriteCount]
  ]

-- | The argument of one put-writes call.
batchInput :: Int -> [(Text, Text)]
batchInput number =
  [ (batchChannel index, batchValue number index)
  | index <- [1 .. batchWriteCount]
  ]

-- | Store every batch of checkpoints and writes, one checkpoint per batch.
writeBatches ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  IO (Either SaverError ())
writeBatches checkpointSaver config = go [1 .. batchCount]
  where
    go [] = pure (Right ())
    go (number : rest) = do
      let identifier = batchCheckpointId number
      putResult <-
        saverPut
          checkpointSaver
          config
          (testCheckpoint identifier ("batch-" <> T.pack (show number)))
          (testMetadata number)
          (Map.singleton "msg" (VersionInt 1))
      case putResult of
        Left failure -> pure (Left failure)
        Right _ -> do
          writesResult <-
            saverPutWrites
              checkpointSaver
              (config {configCheckpoint = Just identifier})
              (batchInput number)
              (batchTaskId number)
              (batchTaskPath number)
          case writesResult of
            Left failure -> pure (Left failure)
            Right () -> go rest

-- | Repeatedly list the thread until the writer signals that it finished, then
-- return every listing, including one after the final batch is committed.
collectListings ::
  CheckpointSaver Text ->
  ThreadId ->
  MVar () ->
  IO [Either SaverError [CheckpointTuple Text]]
collectListings checkpointSaver thread finished = go []
  where
    go listings = do
      listing <-
        saverList
          checkpointSaver
          (Just (rootConfig thread))
          Map.empty
          Nothing
          Nothing
      finishedNow <- tryReadMVar finished
      case finishedNow of
        Just () -> pure (reverse (listing : listings))
        Nothing -> threadDelay 100 >> go (listing : listings)

-- | Fail the test unless the concurrent writer stored every batch.
expectBatchWriter ::
  Either SomeException (Either SaverError ()) ->
  IO ()
expectBatchWriter outcome =
  case outcome of
    Left exception ->
      expectationFailure ("the batch writer raised " <> show exception)
        >> fail "unreachable after expectationFailure"
    Right (Left failure) ->
      expectationFailure ("the batch writer failed with " <> show failure)
        >> fail "unreachable after expectationFailure"
    Right (Right ()) -> pure ()

-- | Check a listed tuple holds either no write or exactly the batch its
-- checkpoint names, never a prefix of it.
checkWholeOrNoBatch ::
  Map Text [PendingWrite Text] ->
  CheckpointTuple Text ->
  IO ()
checkWholeOrNoBatch expectedBatches tuple =
  withListedBatch expectedBatches tuple $ \expectedWrites -> do
    let actualWrites = maybe [] id (tuplePendingWrites tuple)
    actualWrites
      `shouldSatisfy` (\writes -> null writes || writes == expectedWrites)

-- | Check a tuple listed after the writer finished holds its whole batch.
checkWholeBatch ::
  Map Text [PendingWrite Text] ->
  CheckpointTuple Text ->
  IO ()
checkWholeBatch expectedBatches tuple =
  withListedBatch expectedBatches tuple $ \expectedWrites ->
    maybe [] id (tuplePendingWrites tuple) `shouldBe` expectedWrites

-- | Run an action on the complete batch a tuple's checkpoint names, failing the
-- test when the tuple names no known checkpoint.
withListedBatch ::
  Map Text [PendingWrite Text] ->
  CheckpointTuple Text ->
  ([PendingWrite Text] -> IO ()) ->
  IO ()
withListedBatch expectedBatches tuple action =
  case configCheckpoint (tupleConfig tuple) of
    Nothing -> failListing "a listed tuple has no checkpoint identifier"
    Just (CheckpointId identifier) ->
      case Map.lookup identifier expectedBatches of
        Nothing ->
          failListing ("a listed tuple names the unknown checkpoint " <> T.unpack identifier)
        Just expectedWrites -> action expectedWrites
  where
    failListing reason =
      expectationFailure reason
        >> fail "unreachable after expectationFailure"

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
