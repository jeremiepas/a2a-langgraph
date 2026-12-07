-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The tests of the SQLite delta-channel-history ancestor walk.
module LangGraph.Checkpoint.Sqlite.DeltaSpec (spec) where

import Control.Exception (finally)
import Control.Monad (foldM)
import Data.Int (Int64)
import Data.IORef (newIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), getCurrentTime)
import Database.SQLite.Simple
  ( Query (..)
  , close
  , execute
  , execute_
  , open
  )
import Database.SQLite.Simple.Internal (Connection (Connection))
import Database.SQLite3 (SQLOpenFlag (SQLOpenReadOnly), SQLVFS (SQLVFSDefault), open2)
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
  ( ChannelVersion (VersionInt)
  , Checkpoint (..)
  , CheckpointConfig
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointSaver (..)
  , DeltaChannelHistory (..)
  , PendingWrite (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , defaultDeltaChannelHistory
  , rootConfig
  )
import LangGraph.Checkpoint.Serde.Base
  ( TypeTag (..)
  , TypedValue (..)
  , dumpsTyped
  )
import LangGraph.Checkpoint.Sqlite
  ( SqliteSaver
  , closeSqliteSaver
  , newSqliteSaverFromConnection
  , sqliteCheckpointSaver
  , withSqliteSaver
  )
import LangGraph.Checkpoint.Sqlite.Delta (stage1Sql, stage2Sql)

-- | The tests of the SQLite saver's delta channel history.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Sqlite.Delta" $ do
  it "selects task_path when the writes table has the column" $ do
    let sql = stage2Sql [2] True
    sql `shouldSatisfy` T.isInfixOf "type, value, task_path FROM writes"
    sql `shouldSatisfy` T.isInfixOf "checkpoint_id IN (?,?)"

  it "selects the empty string in place of an absent task_path" $ do
    let sql = stage2Sql [1] False
    sql `shouldSatisfy` T.isInfixOf "type, value, '' FROM writes"
    sql `shouldSatisfy` (not . T.isInfixOf "task_path")

  it "emits one branch per non-empty chain with its own IN list and no statement without one" $ do
    let sql = stage2Sql [1, 3] True
    length (T.splitOn "UNION ALL" sql) `shouldBe` 2
    sql `shouldSatisfy` T.isInfixOf "checkpoint_id IN (?)"
    sql `shouldSatisfy` T.isInfixOf "checkpoint_id IN (?,?,?)"
    stage2Sql [] True `shouldBe` ""
    stage2Sql [0] True `shouldBe` ""

  it "follows parent_checkpoint_id by primary key instead of an identifier range" $ do
    stage1Sql `shouldSatisfy` T.isInfixOf "WITH RECURSIVE ancestors"
    stage1Sql
      `shouldSatisfy` T.isInfixOf "CROSS JOIN checkpoints c ON c.checkpoint_id = a.parent_checkpoint_id"
    stage1Sql `shouldSatisfy` (not . T.isInfixOf "checkpoint_id <")

  it "reaches a parent whose identifier sorts above its child and matches the generic walk" $
    withTempSaver $ \saver ->
      assertParentChild saver "z-older" "a-newer"

  it "reaches a parent whose identifier sorts below its child and matches the generic walk" $
    withTempSaver $ \saver ->
      assertParentChild saver "a-older" "z-newer"

  it "skips the target's own writes and seed" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
      root <-
        storeCheckpoint
          checkpointSaver
          (rootConfig (ThreadId "target-skip"))
          (CheckpointId "root")
          (Map.singleton "ch" "seed")
      storeWrite checkpointSaver root "write-root"
      target <-
        storeCheckpoint
          checkpointSaver
          root
          (CheckpointId "target")
          (Map.singleton "ch" "target-seed")
      expectRight
        =<< saverPutWrites
          checkpointSaver
          target
          [("ch", "target-write")]
          "target-task"
          ""
      history <- historyAt checkpointSaver target "ch"
      deltaHistorySeed history `shouldBe` Just "seed"
      map pendingValue (deltaHistoryWrites history) `shouldBe` ["write-root"]

  it "collects the chain's writes oldest first" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
      root <-
        storeCheckpoint
          checkpointSaver
          (rootConfig (ThreadId "oldest-first"))
          (CheckpointId "cp0")
          (Map.singleton "ch" "seed")
      storeWrite checkpointSaver root "write-cp0"
      firstStep <-
        storeCheckpoint checkpointSaver root (CheckpointId "cp1") Map.empty
      storeWrite checkpointSaver firstStep "write-cp1"
      secondStep <-
        storeCheckpoint checkpointSaver firstStep (CheckpointId "cp2") Map.empty
      storeWrite checkpointSaver secondStep "write-cp2"
      target <-
        storeCheckpoint checkpointSaver secondStep (CheckpointId "cp3") Map.empty
      storeWrite checkpointSaver target "write-target"
      history <- historyAt checkpointSaver target "ch"
      deltaHistorySeed history `shouldBe` Just "seed"
      map pendingValue (deltaHistoryWrites history)
        `shouldBe` ["write-cp0", "write-cp1", "write-cp2"]

  it "takes the nearest stored value as seed and returns the later write" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
      root <-
        storeCheckpoint
          checkpointSaver
          (rootConfig (ThreadId "nearest-seed"))
          (CheckpointId "cp0")
          (Map.singleton "ch" "0")
      firstStep <-
        storeCheckpoint checkpointSaver root (CheckpointId "cp1") Map.empty
      storeWrite checkpointSaver firstStep "1"
      secondStep <-
        storeCheckpoint checkpointSaver firstStep (CheckpointId "cp2") Map.empty
      storeWrite checkpointSaver secondStep "2"
      thirdStep <-
        storeCheckpoint
          checkpointSaver
          secondStep
          (CheckpointId "cp3")
          (Map.singleton "ch" "3")
      fourthStep <-
        storeCheckpoint checkpointSaver thirdStep (CheckpointId "cp4") Map.empty
      storeWrite checkpointSaver fourthStep "4"
      target <-
        storeCheckpoint checkpointSaver fourthStep (CheckpointId "cp5") Map.empty
      storeWrite checkpointSaver target "target-write"
      history <- historyAt checkpointSaver target "ch"
      deltaHistorySeed history `shouldBe` Just "3"
      map pendingValue (deltaHistoryWrites history) `shouldBe` ["4"]

  it "returns no seed and no writes at the root" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
      target <-
        storeCheckpoint
          checkpointSaver
          (rootConfig (ThreadId "no-seed"))
          (CheckpointId "root")
          Map.empty
      storeWrite checkpointSaver target "target-write"
      history <- historyAt checkpointSaver target "ch"
      deltaHistorySeed history `shouldBe` Nothing
      deltaHistoryWrites history `shouldBe` []

  it "uses a plain pre-delta value [10,20,30] as the seed" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
      root <-
        storeCheckpoint
          checkpointSaver
          (rootConfig (ThreadId "pre-delta-seed"))
          (CheckpointId "cp0")
          Map.empty
      storeWrite checkpointSaver root "older-than-seed"
      seedStep <-
        storeCheckpoint
          checkpointSaver
          root
          (CheckpointId "cp1")
          (Map.singleton "ch" "[10,20,30]")
      laterStep <-
        storeCheckpoint checkpointSaver seedStep (CheckpointId "cp2") Map.empty
      storeWrite checkpointSaver laterStep "2"
      target <-
        storeCheckpoint checkpointSaver laterStep (CheckpointId "cp3") Map.empty
      storeWrite checkpointSaver target "target-write"
      history <- historyAt checkpointSaver target "ch"
      deltaHistorySeed history `shouldBe` Just "[10,20,30]"
      map pendingValue (deltaHistoryWrites history) `shouldBe` ["2"]

  it "orders parallel writes inside one checkpoint by task path, then task identifier" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
      root <-
        storeCheckpoint
          checkpointSaver
          (rootConfig (ThreadId "parallel-paths"))
          (CheckpointId "cp0")
          (Map.singleton "ch" "seed")
      step <-
        storeCheckpoint checkpointSaver root (CheckpointId "cp1") Map.empty
      storeWriteAs checkpointSaver step "1" "task-pathless" ""
      storeWriteAs checkpointSaver step "second" "task-a" "~pull, 02"
      storeWriteAs checkpointSaver step "first" "task-z" "~pull, 01"
      storeWriteAs checkpointSaver step "y-task" "task-y" "~pull, 03"
      storeWriteAs checkpointSaver step "b-task" "task-b" "~pull, 03"
      target <-
        storeCheckpoint checkpointSaver step (CheckpointId "cp2") Map.empty
      history <- historyAt checkpointSaver target "ch"
      map pendingValue (deltaHistoryWrites history)
        `shouldBe` ["1", "first", "second", "b-task", "y-task"]

  it "reaches the root of a forty-checkpoint descending chain" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
      root <-
        storeCheckpoint
          checkpointSaver
          (rootConfig (ThreadId "descending-chain"))
          (CheckpointId "id-040")
          (Map.singleton "ch" "seed")
      storeWrite checkpointSaver root "write-root"
      target <-
        foldM
          ( \parent step ->
              storeCheckpoint
                checkpointSaver
                parent
                (CheckpointId (checkpointName step))
                Map.empty
          )
          root
          [39, 38 .. 1]
      history <- historyAt checkpointSaver target "ch"
      deltaHistorySeed history `shouldBe` Just "seed"
      map pendingValue (deltaHistoryWrites history) `shouldBe` ["write-root"]

  it "terminates when a re-put makes the parent chain a loop" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
      firstCheckpoint <-
        storeCheckpoint
          checkpointSaver
          (rootConfig (ThreadId "loop"))
          (CheckpointId "cid-a")
          Map.empty
      secondCheckpoint <-
        storeCheckpoint
          checkpointSaver
          firstCheckpoint
          (CheckpointId "cid-b")
          Map.empty
      _ <-
        storeCheckpoint
          checkpointSaver
          secondCheckpoint
          (CheckpointId "cid-a")
          Map.empty
      history <- historyAt checkpointSaver secondCheckpoint "ch"
      history `shouldBe` DeltaChannelHistory [] Nothing

  it "returns an empty map for an empty channel list" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
      target <-
        storeCheckpoint
          checkpointSaver
          (rootConfig (ThreadId "empty-channels"))
          (CheckpointId "cp0")
          (Map.singleton "ch" "seed")
      histories <- saverDeltaHistory checkpointSaver target []
      histories `shouldBe` Right Map.empty

  it "starts from the latest checkpoint when the configuration has no identifier" $
    withTempSaver $ \saver -> do
      let checkpointSaver = sqliteCheckpointSaver saver
          config = rootConfig (ThreadId "latest-target")
      root <-
        storeCheckpoint
          checkpointSaver
          config
          (CheckpointId "cp0")
          (Map.singleton "ch" "seed")
      storeWrite checkpointSaver root "write-cp0"
      firstStep <-
        storeCheckpoint checkpointSaver root (CheckpointId "cp1") Map.empty
      storeWrite checkpointSaver firstStep "write-cp1"
      latest <-
        storeCheckpoint checkpointSaver firstStep (CheckpointId "cp2") Map.empty
      storeWrite checkpointSaver latest "target-write"
      histories <-
        expectRight =<< saverDeltaHistory checkpointSaver config ["ch"]
      let history =
            Map.findWithDefault
              (DeltaChannelHistory [] Nothing)
              "ch"
              histories
      deltaHistorySeed history `shouldBe` Just "seed"
      map pendingValue (deltaHistoryWrites history)
        `shouldBe` ["write-cp0", "write-cp1"]

  it "returns an empty map and resolves the latest on a read-only legacy database" $ do
    path <- tempDbPath
    writable <- open path
    execute_ writable checkpointsCreateTable
    execute_ writable legacyWritesCreateTable
    insertCheckpointRow
      writable
      legacyThread
      (CheckpointId "cp0")
      Nothing
      (Map.singleton "ch" "seed")
    insertCheckpointRow
      writable
      legacyThread
      (CheckpointId "cp1")
      (Just (CheckpointId "cp0"))
      Map.empty
    insertLegacyWrite writable legacyThread "cp0" "old-task" "ch" "write" 0
    execute_ writable "PRAGMA journal_mode = WAL"
    close writable

    readOnly <- openReadOnly path
    saver <- newSqliteSaverFromConnection checkpointSerdeConfig readOnly
    let checkpointSaver :: CheckpointSaver Text
        checkpointSaver = sqliteCheckpointSaver saver
        config = rootConfig (ThreadId legacyThread)
    empty <- saverDeltaHistory checkpointSaver config []
    empty `shouldBe` Right Map.empty
    histories <-
      expectRight =<< saverDeltaHistory checkpointSaver config ["ch"]
    let history =
          Map.findWithDefault
            (DeltaChannelHistory [] Nothing)
            "ch"
            histories
    deltaHistorySeed history `shouldBe` Just "seed"
    map pendingTaskId (deltaHistoryWrites history) `shouldBe` ["old-task"]
    map pendingValue (deltaHistoryWrites history) `shouldBe` ["write"]
    closeSqliteSaver saver
    removeDb path

-- | Store a parent holding @seed@ and @write-root@ for channel @ch@, then a
-- child whose parent identifier sorts either above or below the child, and
-- check that both the fast walk and the generic walk return the same history.
assertParentChild :: SqliteSaver -> Text -> Text -> IO ()
assertParentChild saver rootId childId = do
  let checkpointSaver = sqliteCheckpointSaver saver
      channel = "ch"
  root <-
    storeCheckpoint
      checkpointSaver
      (rootConfig (ThreadId "parent-order"))
      (CheckpointId rootId)
      (Map.singleton channel "seed")
  storeWrite checkpointSaver root "write-root"
  child <-
    storeCheckpoint
      checkpointSaver
      root
      (CheckpointId childId)
      Map.empty
  history <- historyAt checkpointSaver child channel
  deltaHistorySeed history `shouldBe` Just "seed"
  map pendingValue (deltaHistoryWrites history) `shouldBe` ["write-root"]
  reference <-
    expectRight
      =<< defaultDeltaChannelHistory checkpointSaver child [channel]
  Map.lookup channel reference `shouldBe` Just history

-- | Store one checkpoint with the given text values, using the configuration
-- as its parent link.
storeCheckpoint ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  CheckpointId ->
  Map.Map Text Text ->
  IO CheckpointConfig
storeCheckpoint checkpointSaver config identifier values =
  expectRight
    =<< saverPut
      checkpointSaver
      config
      (testCheckpoint identifier values)
      emptyMetadata
      (Map.map (const (VersionInt 1)) values)

-- | Store one pathless write of a text value on channel @ch@.
storeWrite :: CheckpointSaver Text -> CheckpointConfig -> Text -> IO ()
storeWrite checkpointSaver config value =
  storeWriteAs checkpointSaver config value "task" ""

-- | Store one write of a text value on channel @ch@ with the given task
-- identifier and task path.
storeWriteAs ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  Text ->
  Text ->
  Text ->
  IO ()
storeWriteAs checkpointSaver config value taskId taskPath =
  expectRight
    =<< saverPutWrites
      checkpointSaver
      config
      [("ch", value)]
      taskId
      taskPath

-- | Read the history of one channel or fail the test when it is missing.
historyAt ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  Text ->
  IO (DeltaChannelHistory Text)
historyAt checkpointSaver config channel = do
  histories <-
    expectRight =<< saverDeltaHistory checkpointSaver config [channel]
  case Map.lookup channel histories of
    Just history -> pure history
    Nothing ->
      expectationFailure ("expected a history for channel " <> show channel)
        >> fail "unreachable after expectationFailure"

-- | A checkpoint holding the given values in the @ch@-named channels.
testCheckpoint :: CheckpointId -> Map.Map Text Text -> Checkpoint Text
testCheckpoint identifier values =
  Checkpoint
    { checkpointVersion = 1
    , checkpointId = identifier
    , checkpointTimestamp = testTime
    , checkpointValues = values
    , checkpointChannelVersions = Map.map (const (VersionInt 1)) values
    , checkpointVersionsSeen = Map.empty
    , checkpointUpdatedChannels = Nothing
    }

-- | The empty metadata record.
emptyMetadata :: CheckpointMetadata
emptyMetadata =
  CheckpointMetadata
    { metadataSource = Nothing
    , metadataStep = Nothing
    , metadataParents = Map.empty
    , metadataRunId = Nothing
    , metadataCountersSinceDeltaSnapshot = Map.empty
    , metadataExtra = Map.empty
    }

-- | A checkpoint identifier of the descending-chain fixture, zero-padded so
-- @id-001@ sorts above @id-040@.
checkpointName :: Int -> Text
checkpointName step = "id-" <> T.justifyRight 3 '0' (T.pack (show step))

-- | The thread of the read-only legacy fixture.
legacyThread :: Text
legacyThread = "legacy-read-only"

-- | The statement that creates the @checkpoints@ table in the legacy fixture,
-- matching the schema of the saver.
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
-- @task_path@ column existed.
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

-- | Insert one serialized checkpoint row directly, so a legacy database can be
-- built without running a saver that would migrate its @writes@ table.
insertCheckpointRow ::
  Connection ->
  Text ->
  CheckpointId ->
  Maybe CheckpointId ->
  Map.Map Text Text ->
  IO ()
insertCheckpointRow connection thread identifier parent values = do
  let typed = dumpsTyped (testCheckpoint identifier values)
  execute
    connection
    ( "INSERT INTO checkpoints "
        <> "(thread_id, checkpoint_ns, checkpoint_id, parent_checkpoint_id, type, checkpoint, metadata) "
        <> "VALUES (?, '', ?, ?, ?, ?, NULL)"
    )
    ( thread
    , unCheckpointId identifier
    , fmap unCheckpointId parent
    , unTypeTag (typedTag typed)
    , typedPayload typed
    )

-- | Insert one serialized write row into a @writes@ table that predates the
-- @task_path@ column, so the read must select the empty string in its place.
insertLegacyWrite ::
  Connection ->
  Text ->
  Text ->
  Text ->
  Text ->
  Text ->
  Int64 ->
  IO ()
insertLegacyWrite connection thread checkpoint taskId channel value idx = do
  let typed = dumpsTyped value
  execute
    connection
    ( "INSERT INTO writes "
        <> "(thread_id, checkpoint_ns, checkpoint_id, task_id, idx, channel, type, value) "
        <> "VALUES (?, '', ?, ?, ?, ?, ?, ?)"
    )
    ( thread
    , checkpoint
    , taskId
    , idx
    , channel
    , unTypeTag (typedTag typed)
    , typedPayload typed
    )

-- | Open a database file read-only, mirroring the @mode=ro@ URI of the Python
-- legacy test. The internal constructor is used because sqlite-simple only
-- exposes a read-write 'open'.
openReadOnly :: FilePath -> IO Connection
openReadOnly path = do
  database <- open2 (T.pack path) [SQLOpenReadOnly] SQLVFSDefault
  counter <- newIORef 0
  pure (Connection database counter)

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
  pure $ dir </> ("a2a-langgraph-checkpoint-sqlite-delta-" <> show now <> ".db")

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
