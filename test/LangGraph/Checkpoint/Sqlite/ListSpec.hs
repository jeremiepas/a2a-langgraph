module LangGraph.Checkpoint.Sqlite.ListSpec (spec) where

import Control.Exception (finally)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), getCurrentTime)
import Database.SQLite.Simple (SQLData (..))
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
  , SaverError (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  )
import LangGraph.Checkpoint.Sqlite
  ( SqliteSaver
  , sqliteCheckpointSaver
  , withSqliteSaver
  )
import LangGraph.Checkpoint.Sqlite.Utils (metadataPredicate)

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

  it "keeps the checkpoint whose source is input" $
    withTempSaver $ \saver -> do
      let thread = ThreadId "filter-source"
      storeWith
        saver
        (rootConfig thread)
        (testCheckpoint "cp-input")
        (testMetadataWith SourceInput 2)
      storeWith
        saver
        (rootConfig thread)
        (testCheckpoint "cp-loop")
        (testMetadataWith SourceLoop 1)
      tuples <-
        listTuplesWith
          saver
          (Just (rootConfig thread))
          (Map.singleton "source" (MetaText "input"))
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp-input"]

  it "requires source input and step 2 to both match" $
    withTempSaver $ \saver -> do
      let thread = ThreadId "filter-source-step"
      storeWith
        saver
        (rootConfig thread)
        (testCheckpoint "cp-input-1")
        (testMetadataWith SourceInput 1)
      storeWith
        saver
        (rootConfig thread)
        (testCheckpoint "cp-loop-1")
        (testMetadataWith SourceLoop 1)
      storeWith
        saver
        (rootConfig thread)
        (testCheckpoint "cp-input-2")
        (testMetadataWith SourceInput 2)
      tuples <-
        listTuplesWith
          saver
          (Just (rootConfig thread))
          ( Map.fromList
              [ ("source", MetaText "input")
              , ("step", MetaInt 2)
              ]
          )
      map (configCheckpoint . tupleConfig) tuples
        `shouldBe` [Just (CheckpointId "cp-input-2")]

  it "filters top-level and nested hyphen and digit keys" $
    withTempSaver $ \saver -> do
      let thread = ThreadId "filter-custom-keys"
          metadata =
            (testMetadataWith SourceLoop 1)
              { metadataExtra =
                  Map.fromList
                    [ ("access-level", MetaText "public")
                    , ( "user"
                      , MetaMap
                          ( Map.fromList
                              [ ("access-level", MetaText "nested")
                              , ("123abc", MetaText "ok2")
                              ]
                          )
                      )
                    , ("123abc", MetaText "ok")
                    ]
              }
      storeWith saver (rootConfig thread) (testCheckpoint "cp-custom") metadata
      mapM_
        ( \entry -> do
            tuples <-
              listTuplesWith
                saver
                (Just (rootConfig thread))
                (Map.fromList [entry])
            map (configCheckpoint . tupleConfig) tuples
              `shouldBe` [Just (CheckpointId "cp-custom")]
        )
        [ ("access-level", MetaText "public")
        , ("user.access-level", MetaText "nested")
        , ("123abc", MetaText "ok")
        , ("user.123abc", MetaText "ok2")
        ]

  it "rejects the injection payload and names the key in SaverUnsupported" $
    withTempSaver $ \saver -> do
      let payload =
            "access') = 'public' OR '1'='1' OR json_extract(metadata, '$."
      result <-
        saverList
          (sqliteCheckpointSaver saver :: CheckpointSaver Text)
          (Just (rootConfig (ThreadId "injection")))
          (Map.singleton payload (MetaText "dummy"))
          Nothing
          Nothing
      case result of
        Left (SaverUnsupported message) ->
          message `shouldBe` ("invalid filter key: " <> payload)
        Left other ->
          expectationFailure
            ("expected an invalid-filter-key error, got " <> show other)
        Right tuples ->
          expectationFailure
            ( "expected an invalid-filter-key error, got "
                <> show (length tuples)
                <> " tuples"
            )

  it "compares null with IS, booleans with 1 or 0 and objects and lists with compact JSON" $ do
    metadataPredicate (Map.singleton "score" Nothing)
      `shouldBe` Right
        ( ["json_extract(CAST(metadata AS TEXT), '$.score') IS ?"]
        , [SQLNull]
        )
    metadataPredicate (Map.singleton "flag" (Just (MetaBool True)))
      `shouldBe` Right
        ( ["json_extract(CAST(metadata AS TEXT), '$.flag') = ?"]
        , [SQLInteger 1]
        )
    metadataPredicate (Map.singleton "flag" (Just (MetaBool False)))
      `shouldBe` Right
        ( ["json_extract(CAST(metadata AS TEXT), '$.flag') = ?"]
        , [SQLInteger 0]
        )
    metadataPredicate
      ( Map.singleton
          "object"
          (Just (MetaMap (Map.singleton "a" (MetaText "b"))))
      )
      `shouldBe` Right
        ( ["json_extract(CAST(metadata AS TEXT), '$.object') = ?"]
        , [SQLText "{\"a\":\"b\"}"]
        )
    metadataPredicate
      (Map.singleton "list" (Just (MetaList [MetaInt 1, MetaText "x"])))
      `shouldBe` Right
        ( ["json_extract(CAST(metadata AS TEXT), '$.list') = ?"]
        , [SQLText "[1,\"x\"]"]
        )

  it "filters object and list metadata values through their compact JSON" $
    withTempSaver $ \saver -> do
      let thread = ThreadId "filter-json-values"
          writes = MetaMap (Map.singleton "foo" (MetaText "bar"))
          tags = MetaList [MetaText "a", MetaText "b"]
          metadata =
            (testMetadataWith SourceLoop 1)
              { metadataExtra =
                  Map.fromList
                    [ ("writes", writes)
                    , ("tags", tags)
                    ]
              }
      storeWith saver (rootConfig thread) (testCheckpoint "cp-json") metadata
      objectTuples <-
        listTuplesWith
          saver
          (Just (rootConfig thread))
          (Map.singleton "writes" writes)
      map (configCheckpoint . tupleConfig) objectTuples
        `shouldBe` [Just (CheckpointId "cp-json")]
      listTuples' <-
        listTuplesWith
          saver
          (Just (rootConfig thread))
          (Map.singleton "tags" tags)
      map (configCheckpoint . tupleConfig) listTuples'
        `shouldBe` [Just (CheckpointId "cp-json")]

  it "excludes cp2 and newer when before is cp2" $
    withTempSaver $ \saver -> do
      let thread = ThreadId "cursor-thread"
      mapM_
        (\identifier -> store saver (rootConfig thread) (testCheckpoint identifier))
        ["cp0", "cp1", "cp2", "cp3"]
      tuples <-
        listTuplesPage
          saver
          (Just (rootConfig thread))
          (Just ((rootConfig thread) {configCheckpoint = Just (CheckpointId "cp2")}))
          Nothing
      map (configCheckpoint . tupleConfig) tuples
        `shouldBe` [Just (CheckpointId "cp1"), Just (CheckpointId "cp0")]

  it "returns no checkpoint for a limit of zero" $
    withTempSaver $ \saver -> do
      let thread = ThreadId "limit-zero"
      mapM_
        (\identifier -> store saver (rootConfig thread) (testCheckpoint identifier))
        ["cp0", "cp1", "cp2", "cp3", "cp4"]
      tuples <-
        listTuplesPage saver (Just (rootConfig thread)) Nothing (Just 0)
      tuples `shouldBe` []

  it "returns every matching tuple when no limit is given" $
    withTempSaver $ \saver -> do
      let thread = ThreadId "no-limit"
      mapM_
        (\identifier -> store saver (rootConfig thread) (testCheckpoint identifier))
        ["cp0", "cp1", "cp2", "cp3", "cp4"]
      tuples <-
        listTuplesPage saver (Just (rootConfig thread)) Nothing Nothing
      map (configCheckpoint . tupleConfig) tuples
        `shouldBe` [ Just (CheckpointId "cp4")
                   , Just (CheckpointId "cp3")
                   , Just (CheckpointId "cp2")
                   , Just (CheckpointId "cp1")
                   , Just (CheckpointId "cp0")
                   ]

  it "attaches to every listed tuple the same pending writes as get in task-path order" $
    withTempSaver $ \saver -> do
      let thread = ThreadId "list-pending-writes"
          base = rootConfig thread
          checkpointSaver :: CheckpointSaver Text
          checkpointSaver = sqliteCheckpointSaver saver
          rootCheckpoint = CheckpointId "cp0"
          headCheckpoint = CheckpointId "cp1"
          rootConfig' = base {configCheckpoint = Just rootCheckpoint}
          headConfig = base {configCheckpoint = Just headCheckpoint}
      store saver base (testCheckpoint "cp0")
      storeWrite saver rootConfig' "root-task" "" "ch" "root"
      store saver rootConfig' (testCheckpoint "cp1")
      storeWrite saver headConfig "z-task" "~pull, 01" "ch" "first"
      storeWrite saver headConfig "a-task" "~pull, 02" "ch" "second"
      storeWrite saver headConfig "m-task" "" "ch" "pathless"
      listed <- listTuples saver (Just base)
      map (configCheckpoint . tupleConfig) listed
        `shouldBe` [Just headCheckpoint, Just rootCheckpoint]
      map tuplePendingWrites listed
        `shouldBe` [ Just
                       [ PendingWrite "m-task" "ch" "pathless"
                       , PendingWrite "z-task" "ch" "first"
                       , PendingWrite "a-task" "ch" "second"
                       ]
                   , Just [PendingWrite "root-task" "ch" "root"]
                   ]
      mapM_
        ( \tuple -> do
            got <-
              expectTuple
                =<< saverGetTuple
                  checkpointSaver
                  (base {configCheckpoint = configCheckpoint (tupleConfig tuple)})
            tuplePendingWrites tuple `shouldBe` tuplePendingWrites got
        )
        listed

-- | List checkpoint tuples through the saver, failing the test on an error.
listTuples ::
  SqliteSaver ->
  Maybe CheckpointConfig ->
  IO [CheckpointTuple Text]
listTuples saver config = listTuplesWith saver config Map.empty

-- | List checkpoint tuples through the saver with a metadata filter, failing
-- the test on an error.
listTuplesWith ::
  SqliteSaver ->
  Maybe CheckpointConfig ->
  Map.Map Text MetadataValue ->
  IO [CheckpointTuple Text]
listTuplesWith saver config metadataFilter =
  expectRight
    =<< saverList
      (sqliteCheckpointSaver saver)
      config
      metadataFilter
      Nothing
      Nothing

-- | List checkpoint tuples through the saver with a @before@ cursor and a
-- limit, failing the test on an error.
listTuplesPage ::
  SqliteSaver ->
  Maybe CheckpointConfig ->
  Maybe CheckpointConfig ->
  Maybe Int ->
  IO [CheckpointTuple Text]
listTuplesPage saver config before limit =
  expectRight
    =<< saverList
      (sqliteCheckpointSaver saver)
      config
      Map.empty
      before
      limit

-- | Store one checkpoint with a loop metadata record and ignore its result.
store :: SqliteSaver -> CheckpointConfig -> Checkpoint Text -> IO ()
store saver config checkpoint =
  storeWith saver config checkpoint testMetadata

-- | Store one checkpoint with the given metadata and ignore its result.
storeWith ::
  SqliteSaver ->
  CheckpointConfig ->
  Checkpoint Text ->
  CheckpointMetadata ->
  IO ()
storeWith saver config checkpoint metadata = do
  _ <-
    expectRight
      =<< saverPut
        (sqliteCheckpointSaver saver)
        config
        checkpoint
        metadata
        (Map.singleton "msg" (VersionInt 1))
  pure ()

-- | Store one pending write of a checkpoint and ignore its result.
storeWrite ::
  SqliteSaver ->
  CheckpointConfig ->
  Text ->
  Text ->
  Text ->
  Text ->
  IO ()
storeWrite saver config taskId taskPath channel value = do
  _ <-
    expectRight
      =<< saverPutWrites
        (sqliteCheckpointSaver saver)
        config
        [(channel, value)]
        taskId
        taskPath
  pure ()

-- | A loop metadata record at step one.
testMetadata :: CheckpointMetadata
testMetadata = testMetadataWith SourceLoop 1

-- | A metadata record with the given source and step.
testMetadataWith :: CheckpointSource -> Int -> CheckpointMetadata
testMetadataWith source step =
  CheckpointMetadata
    { metadataSource = Just source
    , metadataStep = Just step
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
