module LangGraph.Checkpoint.Conformance.TestUtilsSpec (spec) where

import Control.Monad (forM_)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import LangGraph.Checkpoint.Base
  ( ChannelVersion (VersionInt)
  , Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver
  , CheckpointSource (SourceInput, SourceLoop)
  , CheckpointTuple (..)
  , MetadataValue (MetaInt, MetaText)
  , PendingWrite (..)
  , SaverError
  , ThreadId (..)
  , checkpointNamespace
  , checkpointSerdeConfig
  , saverGetTuple
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( buildDeltaChain
  , compareCheckpoint
  , compareTuple
  , generateCheckpoint
  , generateConfig
  , generateMetadata
  , putTestCheckpoint
  , putTestCheckpoints
  )
import LangGraph.Checkpoint.Conformance.Value (ConformanceValue (valueInt))
import LangGraph.Checkpoint.Memory
  ( memoryCheckpointSaver
  , newMemorySaver
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
  )

-- | The builders and their defaults.
spec :: Spec
spec = describe "test utils" $ do
  describe "generateCheckpoint" $ do
    it "builds a checkpoint with empty maps by default" $ do
      before <- getCurrentTime
      checkpoint <-
        generateCheckpoint Nothing Nothing Nothing Nothing
          :: IO (Checkpoint Text)
      after <- getCurrentTime
      checkpointVersion checkpoint `shouldBe` 1
      checkpointId checkpoint `shouldSatisfy` (/= CheckpointId "")
      checkpointTimestamp checkpoint `shouldSatisfy` (>= before)
      checkpointTimestamp checkpoint `shouldSatisfy` (<= after)
      checkpointValues checkpoint `shouldBe` Map.empty
      checkpointChannelVersions checkpoint `shouldBe` Map.empty
      checkpointVersionsSeen checkpoint `shouldBe` Map.empty
      checkpointUpdatedChannels checkpoint `shouldBe` Nothing

    it "keeps a supplied identifier, values, versions and versions seen" $ do
      let identifier = CheckpointId "cp1"
          values = Map.fromList [("msg", "hello" :: Text)]
          versions = Map.fromList [("msg", VersionInt 1)]
          versionsSeen =
            Map.fromList [("node", Map.fromList [("msg", VersionInt 1)])]
      checkpoint <-
        generateCheckpoint
          (Just identifier)
          (Just values)
          (Just versions)
          (Just versionsSeen)
          :: IO (Checkpoint Text)
      checkpointId checkpoint `shouldBe` identifier
      checkpointValues checkpoint `shouldBe` values
      checkpointChannelVersions checkpoint `shouldBe` versions
      checkpointVersionsSeen checkpoint `shouldBe` versionsSeen

  describe "generateConfig" $ do
    it "generates a config with an empty namespace by default" $ do
      config <- generateConfig Nothing Nothing Nothing
      configThreadId config `shouldSatisfy` (/= ThreadId "")
      checkpointNamespace config `shouldBe` CheckpointNamespace ""
      configCheckpoint config `shouldBe` Nothing
      configMetadata config `shouldBe` Map.empty
      configExtra config `shouldBe` Map.empty

    it "keeps a supplied thread, namespace and checkpoint identifier" $ do
      let thread = ThreadId "thread-1"
          namespace = CheckpointNamespace "child:1"
          identifier = CheckpointId "cp1"
      config <-
        generateConfig (Just thread) (Just namespace) (Just identifier)
      configThreadId config `shouldBe` thread
      configNamespace config `shouldBe` Just namespace
      configCheckpoint config `shouldBe` Just identifier

    it "generates a different thread for each call" $ do
      first <- generateConfig Nothing Nothing Nothing
      second <- generateConfig Nothing Nothing Nothing
      configThreadId first `shouldSatisfy` (/= configThreadId second)

  describe "generateMetadata" $ do
    it "generates metadata with source loop and step zero" $ do
      let metadata = generateMetadata Map.empty
      metadataSource metadata `shouldBe` Just SourceLoop
      metadataStep metadata `shouldBe` Just 0
      metadataParents metadata `shouldBe` Map.empty
      metadataRunId metadata `shouldBe` Nothing
      metadataExtra metadata `shouldBe` Map.empty

    it "keeps supplied extra keys" $ do
      let metadata =
            generateMetadata
              (Map.fromList [("custom", MetaText "value")])
      metadataExtra metadata
        `shouldBe` Map.fromList [("custom", MetaText "value")]

    it "lets an extra key override a default typed field" $ do
      let metadata =
            generateMetadata
              ( Map.fromList
                  [ ("source", MetaText "input")
                  , ("step", MetaInt 3)
                  ]
              )
      metadataSource metadata `shouldBe` Just SourceInput
      metadataStep metadata `shouldBe` Just 3
      metadataExtra metadata `shouldBe` Map.empty

  describe "putTestCheckpoint" $ do
    it "derives version one for supplied channel values" $ do
      saver <- newTestSaver
      stored <-
        expectRight
          =<< putTestCheckpoint
            saver
            (Just (ThreadId "thread-1"))
            Nothing
            Nothing
            (Just (Map.fromList [("a", "x"), ("b", "y")]))
            Nothing
            Nothing
            Nothing
      tuple <- expectTuple =<< saverGetTuple saver stored
      checkpointChannelVersions (tupleCheckpoint tuple)
        `shouldBe` Map.fromList
          [ ("a", VersionInt 1)
          , ("b", VersionInt 1)
          ]
      checkpointValues (tupleCheckpoint tuple)
        `shouldBe` Map.fromList [("a", "x"), ("b", "y")]

    it "keeps supplied versions and metadata" $ do
      saver <- newTestSaver
      let versions = Map.fromList [("a", VersionInt 4)]
          metadata = (generateMetadata Map.empty) {metadataStep = Just 7}
      stored <-
        expectRight
          =<< putTestCheckpoint
            saver
            (Just (ThreadId "thread-1"))
            Nothing
            Nothing
            (Just (Map.fromList [("a", "x")]))
            (Just versions)
            (Just metadata)
            Nothing
      tuple <- expectTuple =<< saverGetTuple saver stored
      checkpointChannelVersions (tupleCheckpoint tuple) `shouldBe` versions
      metadataStep (tupleMetadata tuple) `shouldBe` Just 7

  describe "putTestCheckpoints" $ do
    it "returns four configs and chains each parent" $ do
      saver <- newTestSaver
      stored <- expectRight =<< putTestCheckpoints saver 2 1 2
      length stored `shouldBe` 4
      map configThreadId stored
        `shouldBe` [ ThreadId "thread-0"
                   , ThreadId "thread-0"
                   , ThreadId "thread-1"
                   , ThreadId "thread-1"
                   ]
      map configNamespace stored
        `shouldBe` replicate 4 (Just (CheckpointNamespace ""))

      firstOfThread0 <- expectTuple =<< saverGetTuple saver (stored !! 0)
      secondOfThread0 <- expectTuple =<< saverGetTuple saver (stored !! 1)
      tupleParentConfig firstOfThread0 `shouldBe` Nothing
      (tupleParentConfig secondOfThread0 >>= configCheckpoint)
        `shouldBe` configCheckpoint (stored !! 0)

      firstOfThread1 <- expectTuple =<< saverGetTuple saver (stored !! 2)
      secondOfThread1 <- expectTuple =<< saverGetTuple saver (stored !! 3)
      tupleParentConfig firstOfThread1 `shouldBe` Nothing
      (tupleParentConfig secondOfThread1 >>= configCheckpoint)
        `shouldBe` configCheckpoint (stored !! 2)

  describe "buildDeltaChain" $ do
    it "builds a delta chain with a stored value at step zero and a write at every later step" $ do
      saver <- newTestSaver
      let thread = ThreadId "delta-thread"
      configs <-
        expectRight
          =<< buildDeltaChain saver (Just thread) Nothing "ch" [0] 4
      length configs `shouldBe` 4
      map configThreadId configs `shouldBe` replicate 4 thread
      map configNamespace configs
        `shouldBe` replicate 4 (Just (CheckpointNamespace ""))
      tuples <-
        mapM
          (\config -> expectTuple =<< saverGetTuple saver config)
          configs
      map (metadataStep . tupleMetadata) tuples
        `shouldBe` map Just [0 .. 3]
      forM_ [0 .. 3] $ \step -> do
        let tuple = tuples !! step
            checkpoint = tupleCheckpoint tuple
            expectedValue = valueInt step :: Text
        configCheckpoint (tupleConfig tuple)
          `shouldBe` Just (checkpointId checkpoint)
        if step == 0
          then do
            checkpointValues checkpoint
              `shouldBe` Map.singleton "ch" expectedValue
            tuplePendingWrites tuple `shouldBe` Just []
            tupleParentConfig tuple `shouldBe` Nothing
          else do
            checkpointValues checkpoint `shouldBe` Map.empty
            (map pendingChannel <$> tuplePendingWrites tuple)
              `shouldBe` Just ["ch"]
            (map pendingValue <$> tuplePendingWrites tuple)
              `shouldBe` Just [expectedValue]
            (tupleParentConfig tuple >>= configCheckpoint)
              `shouldBe` configCheckpoint (configs !! (step - 1))

  describe "comparisons" $ do
    it "names channel_values in a comparison failure" $ do
      let identifier = CheckpointId "cp1"
          versions = Map.fromList [("msg", VersionInt 1)]
      expected <-
        generateCheckpoint
          (Just identifier)
          (Just (Map.singleton "msg" "hello"))
          (Just versions)
          Nothing
          :: IO (Checkpoint Text)
      actual <-
        generateCheckpoint
          (Just identifier)
          (Just (Map.singleton "msg" "goodbye"))
          (Just versions)
          Nothing
          :: IO (Checkpoint Text)
      compareCheckpoint True expected actual
        `shouldBe` Just "channel_values"
      compareCheckpoint False expected actual `shouldBe` Nothing

    it "names parent_config when two tuples differ only in the parent" $ do
      checkpoint <-
        generateCheckpoint
          (Just (CheckpointId "cp1"))
          (Just (Map.singleton "msg" "hello"))
          Nothing
          Nothing
          :: IO (Checkpoint Text)
      let expected =
            comparisonTuple
              checkpoint
              (Just parentConfigA)
              (Just [PendingWrite "task-1" "ch" "value"])
          actual =
            comparisonTuple
              checkpoint
              (Just parentConfigB)
              (Just [PendingWrite "task-1" "ch" "value"])
      compareTuple True True ["source", "step", "custom"] expected actual
        `shouldBe` Just "parent_config"
      compareTuple True True ["source", "step", "custom"] expected expected
        `shouldBe` Nothing

    it "names pending_writes when the pending-write counts differ" $ do
      checkpoint <-
        generateCheckpoint
          (Just (CheckpointId "cp1"))
          (Just (Map.singleton "msg" "hello"))
          Nothing
          Nothing
          :: IO (Checkpoint Text)
      let expected =
            comparisonTuple
              checkpoint
              Nothing
              (Just [PendingWrite "task-1" "ch" "value"])
          actual = comparisonTuple checkpoint Nothing (Just [])
      compareTuple True True ["source", "step", "custom"] expected actual
        `shouldBe` Just "pending_writes"
      compareTuple False True ["source", "step", "custom"] expected actual
        `shouldBe` Nothing

-- | The configuration used by the tuple comparison tests.
comparisonConfig :: CheckpointConfig
comparisonConfig =
  CheckpointConfig
    { configThreadId = ThreadId "thread-1"
    , configNamespace = Just (CheckpointNamespace "")
    , configCheckpoint = Just (CheckpointId "cp1")
    , configMetadata = Map.empty
    , configExtra = Map.empty
    }

-- | The parent configuration named by @parent-1@.
parentConfigA :: CheckpointConfig
parentConfigA =
  comparisonConfig {configCheckpoint = Just (CheckpointId "parent-1")}

-- | The other parent configuration, named by @parent-2@.
parentConfigB :: CheckpointConfig
parentConfigB =
  comparisonConfig {configCheckpoint = Just (CheckpointId "parent-2")}

-- | Build a tuple for the comparison tests, varying only the parent and writes.
comparisonTuple ::
  Checkpoint Text ->
  Maybe CheckpointConfig ->
  Maybe [PendingWrite Text] ->
  CheckpointTuple Text
comparisonTuple checkpoint parent writes =
  CheckpointTuple
    { tupleConfig = comparisonConfig
    , tupleCheckpoint = checkpoint
    , tupleMetadata =
        generateMetadata (Map.fromList [("custom", MetaText "value")])
    , tupleParentConfig = parent
    , tuplePendingWrites = writes
    }

-- | The in-memory saver the storing helpers write into.
newTestSaver :: IO (CheckpointSaver Text)
newTestSaver =
  memoryCheckpointSaver <$> newMemorySaver checkpointSerdeConfig

-- | Unwrap a successful result or fail the test.
expectRight :: Show e => Either e a -> IO a
expectRight result =
  case result of
    Right value -> pure value
    Left failure ->
      expectationFailure ("expected a successful result, got " <> show failure)
        >> fail "unreachable after expectationFailure"

-- | Unwrap a successful checkpoint tuple or fail the test.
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
