module LangGraph.Checkpoint.Sqlite.OperationsSpec (spec) where

import Control.Concurrent.MVar (withMVar)
import Control.Exception (finally)
import Data.Aeson (Value (..), decodeStrict)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), getCurrentTime)
import Database.SQLite.Simple (Connection, Only (..), execute, query, query_)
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
  , MetadataValue (..)
  , PendingWrite (..)
  , PruneStrategy (..)
  , SaverError (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError
  , TypeTag (..)
  , TypedValue (..)
  , dumpsTyped
  , loadsTyped
  )
import LangGraph.Checkpoint.Sqlite
  ( SqliteSaver (..)
  , sqliteCheckpointSaver
  , withSqliteSaver
  )
import LangGraph.Checkpoint.Sqlite.Utils (loadPendingWrites)

-- | The tests of the SQLite saver's checkpoint operations.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Sqlite operations" $ do
  it "stores cp1 with msg hello and reads it back through the result configuration" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "t1")
          checkpoint = testCheckpoint (CheckpointId "cp1") "hello"
      stored <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            checkpoint
            (testMetadata 1)
            (Map.singleton "msg" (VersionInt 1))
      configThreadId stored `shouldBe` ThreadId "t1"
      configNamespace stored `shouldBe` Just (CheckpointNamespace "")
      configCheckpoint stored `shouldBe` Just (CheckpointId "cp1")
      (readBack, _metadata) <- readStored saver stored
      checkpointId readBack `shouldBe` CheckpointId "cp1"
      Map.lookup "msg" (checkpointValues readBack) `shouldBe` Just "hello"

  it "merges run_id into metadata and drops __super_private_key" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config =
            (rootConfig (ThreadId "t2"))
              { configMetadata = Map.singleton "run_id" (MetaText "my_run_id")
              , configExtra =
                  Map.singleton "__super_private_key" (MetaText "super_private_value")
              }
          metadata =
            (testMetadata 1)
              { metadataExtra = Map.singleton "writes" (MetaMap Map.empty)
              }
      stored <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            (testCheckpoint (CheckpointId "cp2") "hello")
            metadata
            (Map.singleton "msg" (VersionInt 1))
      (_readBack, storedMetadata) <- readStored saver stored
      let fields =
            case storedMetadata of
              Object objectFields -> objectFields
              other -> error ("expected a metadata object, got " <> show other)
      KeyMap.lookup "source" fields `shouldBe` Just (String "loop")
      KeyMap.lookup "step" fields `shouldBe` Just (Number 1)
      KeyMap.lookup "writes" fields `shouldBe` Just (Object mempty)
      KeyMap.lookup "run_id" fields `shouldBe` Just (String "my_run_id")
      KeyMap.lookup "score" fields `shouldBe` Nothing
      KeyMap.member "__super_private_key" fields `shouldBe` False

  it "replaces an existing checkpoint row on a second put" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "t3")
          identifier = CheckpointId "cp1"
      store
        checkpointSaver
        config
        (testCheckpoint identifier "hello")
      stored <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            (testCheckpoint identifier "goodbye")
            (testMetadata 2)
            (Map.singleton "msg" (VersionInt 2))
      (readBack, _metadata) <- readStored saver stored
      Map.lookup "msg" (checkpointValues readBack) `shouldBe` Just "goodbye"
      rows <-
        withMVar (sqliteConnection saver) $ \connection ->
          query_ connection "SELECT COUNT(*) FROM checkpoints" :: IO [Only Int64]
      rows `shouldBe` [Only 1]

  it "returns the latest checkpoint cp2 and its parent config when no identifier is given" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "get-latest")
      store checkpointSaver config (testCheckpoint (CheckpointId "cp0") "zero")
      store
        checkpointSaver
        (config {configCheckpoint = Just (CheckpointId "cp0")})
        (testCheckpoint (CheckpointId "cp1") "one")
      store
        checkpointSaver
        (config {configCheckpoint = Just (CheckpointId "cp1")})
        (testCheckpoint (CheckpointId "cp2") "two")
      tuple <- expectTuple =<< saverGetTuple checkpointSaver config
      configCheckpoint (tupleConfig tuple) `shouldBe` Just (CheckpointId "cp2")
      configNamespace (tupleConfig tuple) `shouldBe` Just (CheckpointNamespace "")
      (tupleParentConfig tuple >>= configCheckpoint) `shouldBe` Just (CheckpointId "cp1")
      metadataStep (tupleMetadata tuple) `shouldBe` Just 1
      Map.lookup "msg" (checkpointValues (tupleCheckpoint tuple)) `shouldBe` Just "two"

  it "returns the exact checkpoint named by the configuration" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "get-exact")
      store checkpointSaver config (testCheckpoint (CheckpointId "cp1") "exact")
      tuple <-
        expectTuple
          =<< saverGetTuple
            checkpointSaver
            (config {configCheckpoint = Just (CheckpointId "cp1")})
      configCheckpoint (tupleConfig tuple) `shouldBe` Just (CheckpointId "cp1")
      Map.lookup "msg" (checkpointValues (tupleCheckpoint tuple)) `shouldBe` Just "exact"
      (tuplePendingWrites tuple) `shouldBe` Just []

  it "returns no tuple for the missing identifier" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "get-missing")
      store checkpointSaver config (testCheckpoint (CheckpointId "cp1") "hello")
      result <-
        expectRight
          =<< saverGetTuple
            checkpointSaver
            (config {configCheckpoint = Just (CheckpointId "missing")})
      result `shouldBe` Nothing

  it "returns the parent configuration only for the checkpoint with a parent" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "get-parent")
      store checkpointSaver config (testCheckpoint (CheckpointId "cp0") "root")
      store
        checkpointSaver
        (config {configCheckpoint = Just (CheckpointId "cp0")})
        (testCheckpoint (CheckpointId "cp1") "child")
      root <-
        expectTuple
          =<< saverGetTuple
            checkpointSaver
            (config {configCheckpoint = Just (CheckpointId "cp0")})
      child <-
        expectTuple
          =<< saverGetTuple
            checkpointSaver
            (config {configCheckpoint = Just (CheckpointId "cp1")})
      tupleParentConfig root `shouldBe` Nothing
      (tupleParentConfig child >>= configCheckpoint)
        `shouldBe` Just (CheckpointId "cp0")

  it "persists the task path ~__pregel_pull, node" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "put-writes-path")
          checkpointConfig = config {configCheckpoint = Just (CheckpointId "cp1")}
      store checkpointSaver config (testCheckpoint (CheckpointId "cp1") "hello")
      _ <-
        expectRight
          =<< saverPutWrites
            checkpointSaver
            checkpointConfig
            [("ch", "v")]
            "task-1"
            "~__pregel_pull, node"
      rows <-
        withMVar (sqliteConnection saver) $ \connection ->
          query
            connection
            "SELECT task_path FROM writes WHERE task_id = ? AND checkpoint_id = ?"
            ("task-1" :: Text, "cp1" :: Text) ::
            IO [Only Text]
      rows `shouldBe` [Only "~__pregel_pull, node"]

  it "stores a repeated write once at the same task id and index" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "put-writes-idempotent")
          checkpointConfig = config {configCheckpoint = Just (CheckpointId "cp1")}
      store checkpointSaver config (testCheckpoint (CheckpointId "cp1") "hello")
      _ <-
        expectRight
          =<< saverPutWrites
            checkpointSaver
            checkpointConfig
            [("ch", "val")]
            "task1"
            ""
      _ <-
        expectRight
          =<< saverPutWrites
            checkpointSaver
            checkpointConfig
            [("ch", "val")]
            "task1"
            ""
      tuple <- expectTuple =<< saverGetTuple checkpointSaver checkpointConfig
      tuplePendingWrites tuple `shouldBe` Just [PendingWrite "task1" "ch" "val"]

  it "replays a pathless write before parallel writes sorted by task path" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "get-writes")
      store checkpointSaver config (testCheckpoint (CheckpointId "cp1") "hello")
      withMVar (sqliteConnection saver) $ \connection -> do
        insertWrite connection "get-writes" "cp1" "z-task" "~pull, 01" 0 "ch" "first"
        insertWrite connection "get-writes" "cp1" "a-task" "~pull, 02" 0 "ch" "second"
        insertWrite connection "get-writes" "cp1" "m-task" "" 0 "ch" "1"
      tuple <- expectTuple =<< saverGetTuple checkpointSaver config
      let writes = maybe [] id (tuplePendingWrites tuple)
      map pendingValue writes `shouldBe` ["1", "first", "second"]
      map pendingTaskId writes `shouldBe` ["m-task", "z-task", "a-task"]
      map pendingChannel writes `shouldBe` ["ch", "ch", "ch"]

  it "loads only the task id, channel and value in task path, task id and index order" $
    withTempSaver $ \saver -> do
      let rows =
            [ pendingWriteRow "b-task" "ch" "~pull" 0 "b0"
            , pendingWriteRow "a-task" "ch" "~pull" 1 "a1"
            , pendingWriteRow "a-task" "ch" "~pull" 0 "a0"
            , pendingWriteRow "c-task" "ch" "" 0 "c0"
            ]
      writes <-
        expectRight
          ( loadPendingWrites (sqliteSerde saver) rows ::
              Either SaverError [PendingWrite Text]
          )
      writes
        `shouldBe` [ PendingWrite "c-task" "ch" "c0"
                   , PendingWrite "a-task" "ch" "a0"
                   , PendingWrite "a-task" "ch" "a1"
                   , PendingWrite "b-task" "ch" "b0"
                   ]

  it "deletes the root and child:1 checkpoints of t1 and keeps t2" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          t1Config = rootConfig (ThreadId "t1")
          t1ChildConfig =
            t1Config {configNamespace = Just (CheckpointNamespace "child:1")}
          t2Config = rootConfig (ThreadId "t2")
      store checkpointSaver t1Config (testCheckpoint (CheckpointId "cp-root") "root")
      _ <-
        expectRight
          =<< saverPutWrites
            checkpointSaver
            (t1Config {configCheckpoint = Just (CheckpointId "cp-root")})
            [("ch", "write-root")]
            "task-1"
            ""
      store checkpointSaver t1ChildConfig (testCheckpoint (CheckpointId "cp-child") "child")
      store checkpointSaver t2Config (testCheckpoint (CheckpointId "cp-other") "other")

      expectRight =<< saverDeleteThread checkpointSaver (ThreadId "t1")

      rootResult <- expectRight =<< saverGetTuple checkpointSaver t1Config
      childResult <-
        expectRight
          =<< saverGetTuple
            checkpointSaver
            (t1ChildConfig {configCheckpoint = Just (CheckpointId "cp-child")})
      t2Tuple <- expectTuple =<< saverGetTuple checkpointSaver t2Config
      rootResult `shouldBe` Nothing
      childResult `shouldBe` Nothing
      configThreadId (tupleConfig t2Tuple) `shouldBe` ThreadId "t2"
      Map.lookup "msg" (checkpointValues (tupleCheckpoint t2Tuple))
        `shouldBe` Just "other"
      remainingWrites <-
        withMVar (sqliteConnection saver) $ \connection ->
          query
            connection
            "SELECT COUNT(*) FROM writes WHERE thread_id = ?"
            (Only ("t1" :: Text)) ::
            IO [Only Int64]
      remainingWrites `shouldBe` [Only 0]

  it "succeeds without error when the thread does not exist" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
      result <- saverDeleteThread checkpointSaver (ThreadId "unknown-thread")
      result `shouldBe` Right ()

  it "returns SaverUnsupported for delete-for-runs, copy-thread and prune and leaves the rows unchanged" $
    withTempSaver $ \saver -> do
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "unsupported")
          checkpointConfig = config {configCheckpoint = Just (CheckpointId "cp1")}
      store checkpointSaver config (testCheckpoint (CheckpointId "cp1") "hello")
      _ <-
        expectRight
          =<< saverPutWrites
            checkpointSaver
            checkpointConfig
            [("ch", "write")]
            "task-1"
            "~pull, node"
      before <- snapshotRows saver
      expectUnsupported "delete_for_runs"
        =<< saverDeleteForRuns checkpointSaver ["run-1"]
      expectUnsupported "copy_thread"
        =<< saverCopyThread
          checkpointSaver
          (ThreadId "unsupported")
          (ThreadId "copy-target")
      expectUnsupported "prune"
        =<< saverPrune checkpointSaver [ThreadId "unsupported"] KeepLatest
      after <- snapshotRows saver
      after `shouldBe` before
      tuple <- expectTuple =<< saverGetTuple checkpointSaver checkpointConfig
      Map.lookup "msg" (checkpointValues (tupleCheckpoint tuple))
        `shouldBe` Just "hello"
      tuplePendingWrites tuple
        `shouldBe` Just [PendingWrite "task-1" "ch" "write"]
      copied <-
        expectRight
          =<< saverGetTuple checkpointSaver (rootConfig (ThreadId "copy-target"))
      copied `shouldBe` Nothing

-- | One row in the shape 'loadPendingWrites' reads: task identifier, channel,
-- type tag, payload, task path and index.
pendingWriteRow ::
  Text ->
  Text ->
  Text ->
  Int64 ->
  Text ->
  (Text, Text, Maybe Text, Maybe ByteString, Text, Int64)
pendingWriteRow taskId channel taskPath idx value =
  let typed = dumpsTyped value
   in ( taskId
      , channel
      , Just (unTypeTag (typedTag typed))
      , Just (typedPayload typed)
      , taskPath
      , idx
      )

-- | Insert one pending-write row directly, so a read can be tested before the
-- put-writes operation exists.
insertWrite ::
  Connection ->
  Text ->
  Text ->
  Text ->
  Text ->
  Int ->
  Text ->
  Text ->
  IO ()
insertWrite connection thread checkpoint taskId taskPath idx channel value = do
  let typed = dumpsTyped value
  execute
    connection
    ( "INSERT INTO writes "
        <> "(thread_id, checkpoint_ns, checkpoint_id, task_id, task_path, idx, channel, type, value) "
        <> "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
    )
    ( thread
    , "" :: Text
    , checkpoint
    , taskId
    , taskPath
    , idx
    , channel
    , unTypeTag (typedTag typed)
    , typedPayload typed
    )

-- | Store one checkpoint with the given text value and ignore its result.
store ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  Checkpoint Text ->
  IO ()
store checkpointSaver config checkpoint = do
  _ <-
    expectRight
      =<< saverPut
        checkpointSaver
        config
        checkpoint
        (testMetadata 1)
        (Map.singleton "msg" (VersionInt 1))
  pure ()

-- | Read the checkpoint row that a stored configuration names, decoding its
-- blob and returning its metadata JSON.
--
-- The SQL is deliberate: this task adds only put, so the test reads the row it
-- stored directly instead of going through the get operation of a later task.
readStored ::
  SqliteSaver ->
  CheckpointConfig ->
  IO (Checkpoint Text, Value)
readStored saver config = do
  rows <-
    withMVar (sqliteConnection saver) $ \connection ->
      query
        connection
        ( "SELECT type, checkpoint, metadata FROM checkpoints "
            <> "WHERE thread_id = ? AND checkpoint_ns = ? AND checkpoint_id = ?"
        )
        ( unThreadId (configThreadId config)
        , maybe "" unCheckpointNamespace (configNamespace config)
        , maybe "" unCheckpointId (configCheckpoint config)
        ) ::
        IO [(Text, ByteString, ByteString)]
  case rows of
    [(tag, payload, metadataBlob)] -> do
      checkpoint <-
        case loadsTyped (sqliteSerde saver) (TypedValue (TypeTag tag) payload) of
          Right value -> pure value
          Left failure -> failSerde failure
      metadata <-
        case decodeStrict metadataBlob of
          Just value -> pure value
          Nothing -> fail "expected the metadata column to hold UTF-8 JSON"
      pure (checkpoint, metadata)
    other -> fail ("expected exactly one checkpoint row, got " <> show (length other))

-- | Fail a test with a serializer error.
failSerde :: SerdeError -> IO a
failSerde failure =
  expectationFailure ("the stored checkpoint did not decode: " <> show failure)
    >> fail "unreachable after expectationFailure"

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
  pure $ dir </> ("a2a-langgraph-checkpoint-sqlite-operations-" <> show now <> ".db")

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

-- | Unwrap a checkpoint tuple or fail the test when the saver returned none.
expectTuple ::
  Either SaverError (Maybe (CheckpointTuple v)) ->
  IO (CheckpointTuple v)
expectTuple result = do
  maybeTuple <- expectRight result
  case maybeTuple of
    Just tuple -> pure tuple
    Nothing ->
      expectationFailure "expected a checkpoint tuple, got no tuple"
        >> fail "unreachable after expectationFailure"

-- | Fail the test unless an operation reports 'SaverUnsupported' and its message
-- names the operation.
expectUnsupported :: Text -> Either SaverError a -> IO ()
expectUnsupported operation result =
  case result of
    Left (SaverUnsupported message) ->
      T.isInfixOf operation message `shouldBe` True
    Left failure ->
      expectationFailure
        ("expected SaverUnsupported for " <> T.unpack operation <> ", got " <> show failure)
        >> fail "unreachable after expectationFailure"
    Right _ ->
      expectationFailure
        ("expected SaverUnsupported for " <> T.unpack operation <> ", got a successful result")
        >> fail "unreachable after expectationFailure"

-- | The columns of one checkpoint row, in the order 'snapshotRows' reads them.
type CheckpointSnapshot =
  (Text, Text, Text, Maybe Text, Maybe Text, Maybe ByteString, Maybe ByteString)

-- | The columns of one pending-write row, in the order 'snapshotRows' reads
-- them.
type WriteSnapshot =
  ( Text
  , Text
  , Text
  , Text
  , Text
  , Int64
  , Text
  , Maybe Text
  , Maybe ByteString
  )

-- | Read every checkpoint and pending-write row so a test can prove that an
-- unsupported operation changed nothing.
snapshotRows :: SqliteSaver -> IO ([CheckpointSnapshot], [WriteSnapshot])
snapshotRows saver =
  withMVar (sqliteConnection saver) $ \connection -> do
    checkpoints <-
      query_
        connection
        ( "SELECT thread_id, checkpoint_ns, checkpoint_id, "
            <> "parent_checkpoint_id, type, checkpoint, metadata FROM checkpoints "
            <> "ORDER BY thread_id, checkpoint_ns, checkpoint_id"
        ) ::
        IO [CheckpointSnapshot]
    writes <-
      query_
        connection
        ( "SELECT thread_id, checkpoint_ns, checkpoint_id, task_id, task_path, "
            <> "idx, channel, type, value FROM writes "
            <> "ORDER BY thread_id, checkpoint_ns, checkpoint_id, task_id, idx"
        ) ::
        IO [WriteSnapshot]
    pure (checkpoints, writes)
