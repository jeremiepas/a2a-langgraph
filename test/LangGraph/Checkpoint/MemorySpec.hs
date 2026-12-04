module LangGraph.Checkpoint.MemorySpec (spec) where

import Control.Concurrent.STM (readTVarIO)
import qualified Data.Map as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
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
  , PendingWrite
  , SaverError
  , ThreadId (..)
  , rootConfig
  , withCheckpointId
  )
import LangGraph.Checkpoint.Memory
  ( MemorySaver (..)
  , MemoryState (..)
  , memoryCheckpointSaver
  , newMemorySaver
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , defaultSerdeConfig
  , serdeTags
  , withAllowedTags
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  )

spec :: Spec
spec = describe "LangGraph.Checkpoint.Memory" $ do
  it "exposes the record through memoryCheckpointSaver from one TVar" $ do
    saver <- newMemorySaver defaultSerdeConfig
    let checkpointSaver :: CheckpointSaver Text
        checkpointSaver = memoryCheckpointSaver saver
    memorySerde saver `shouldBe` defaultSerdeConfig
    saverSerde checkpointSaver `shouldBe` defaultSerdeConfig
    state <- readTVarIO (memoryState saver)
    stateCheckpoints state `shouldBe` Map.empty
    stateWrites state `shouldBe` Map.empty
    stateBlobs state `shouldBe` Map.empty

  describe "get tuple" $ do
    it "returns the latest checkpoint when no identifier is given" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
      putTestCheckpoint checkpointSaver config (CheckpointId "cp0") 0
      putTestCheckpoint checkpointSaver config (CheckpointId "cp1") 1
      putTestCheckpoint checkpointSaver config (CheckpointId "cp2") 2
      tuple <- expectTuple =<< saverGetTuple checkpointSaver config
      checkpointId (tupleCheckpoint tuple) `shouldBe` CheckpointId "cp2"
      metadataStep (tupleMetadata tuple) `shouldBe` Just 2
      checkpointValues (tupleCheckpoint tuple)
        `shouldBe` Map.singleton "msg" "value-2"
      configThreadId (tupleConfig tuple) `shouldBe` ThreadId "t1"
      configNamespace (tupleConfig tuple)
        `shouldBe` Just (CheckpointNamespace "")
      configCheckpoint (tupleConfig tuple) `shouldBe` Just (CheckpointId "cp2")

    it "returns the exact checkpoint when an identifier is given" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          exactConfig = withCheckpointId (CheckpointId "cp0") config
      putTestCheckpoint checkpointSaver config (CheckpointId "cp0") 0
      putTestCheckpoint checkpointSaver config (CheckpointId "cp1") 1
      putTestCheckpoint checkpointSaver config (CheckpointId "cp2") 2
      tuple <- expectTuple =<< saverGetTuple checkpointSaver exactConfig
      checkpointId (tupleCheckpoint tuple) `shouldBe` CheckpointId "cp0"
      metadataStep (tupleMetadata tuple) `shouldBe` Just 0
      checkpointValues (tupleCheckpoint tuple)
        `shouldBe` Map.singleton "msg" "value-0"
      configCheckpoint (tupleConfig tuple) `shouldBe` Just (CheckpointId "cp0")

    it "returns no tuple for a thread that was never written" $ do
      checkpointSaver <- newTestCheckpointSaver
      saverGetTuple checkpointSaver (rootConfig (ThreadId "missing"))
        `shouldReturn` Right Nothing

    it "defaults a missing namespace to the root" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
      putTestCheckpoint checkpointSaver config (CheckpointId "cp-root") 0
      tuple <- expectTuple =<< saverGetTuple checkpointSaver config
      configNamespace (tupleConfig tuple)
        `shouldBe` Just (CheckpointNamespace "")
      checkpointId (tupleCheckpoint tuple) `shouldBe` CheckpointId "cp-root"

    it "links the second checkpoint to the first parent and leaves the first parentless" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          firstConfig = withCheckpointId (CheckpointId "cp1") config
          secondConfig = withCheckpointId (CheckpointId "cp2") config
      putTestCheckpoint checkpointSaver config (CheckpointId "cp1") 0
      putTestCheckpoint
        checkpointSaver
        (withCheckpointId (CheckpointId "cp1") config)
        (CheckpointId "cp2")
        1
      firstTuple <- expectTuple =<< saverGetTuple checkpointSaver firstConfig
      secondTuple <- expectTuple =<< saverGetTuple checkpointSaver secondConfig
      tupleParentConfig firstTuple `shouldBe` Nothing
      case tupleParentConfig secondTuple of
        Nothing -> expectationFailure "expected the second checkpoint to have a parent"
        Just parent -> do
          configThreadId parent `shouldBe` ThreadId "t1"
          configNamespace parent `shouldBe` Just (CheckpointNamespace "")
          configCheckpoint parent `shouldBe` Just (CheckpointId "cp1")

    it "loads channel values from blobs and omits an empty blob" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          checkpoint =
            (testCheckpoint (CheckpointId "cp-blob") 0)
              { checkpointValues = Map.singleton "msg" "hello"
              , checkpointChannelVersions =
                  Map.fromList
                    [ ("msg", VersionInt 1)
                    , ("messages", VersionText "v1")
                    ]
              }
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            checkpoint
            (testMetadata 0)
            (checkpointChannelVersions checkpoint)
      tuple <-
        expectTuple
          =<< saverGetTuple
            checkpointSaver
            (withCheckpointId (CheckpointId "cp-blob") config)
      checkpointValues (tupleCheckpoint tuple)
        `shouldBe` Map.singleton "msg" "hello"
      Map.member "messages" (checkpointValues (tupleCheckpoint tuple))
        `shouldBe` False

-- | A saver whose serializer accepts the checkpoint types used by the tests.
newTestCheckpointSaver :: IO (CheckpointSaver Text)
newTestCheckpointSaver = do
  saver <- newMemorySaver testSerdeConfig
  pure (memoryCheckpointSaver saver)

-- | The serializer configuration that accepts the checkpoint record, its
-- metadata and the text channel values.
testSerdeConfig :: SerdeConfig
testSerdeConfig =
  withAllowedTags
    ( Set.unions
        [ serdeTags (Proxy @(Checkpoint Text))
        , serdeTags (Proxy @CheckpointMetadata)
        , serdeTags (Proxy @(PendingWrite Text))
        ]
    )
    defaultSerdeConfig

-- | Store one checkpoint at a step, with a distinct channel version per step.
putTestCheckpoint ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  CheckpointId ->
  Int ->
  IO ()
putTestCheckpoint checkpointSaver config identifier step = do
  _ <-
    expectRight
      =<< saverPut
        checkpointSaver
        config
        (testCheckpoint identifier step)
        (testMetadata step)
        (Map.singleton "msg" (VersionInt (step + 1)))
  pure ()

-- | A checkpoint with a text channel value named after its step.
testCheckpoint :: CheckpointId -> Int -> Checkpoint Text
testCheckpoint identifier step =
  Checkpoint
    { checkpointVersion = 1
    , checkpointId = identifier
    , checkpointTimestamp = testTime
    , checkpointValues = Map.singleton "msg" (Text.pack ("value-" <> show step))
    , checkpointChannelVersions = Map.singleton "msg" (VersionInt (step + 1))
    , checkpointVersionsSeen = Map.empty
    , checkpointUpdatedChannels = Nothing
    }

-- | Loop metadata with the given step and no extra keys.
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

-- | The timestamp every test checkpoint carries.
testTime :: UTCTime
testTime = UTCTime (fromGregorian 2024 1 1) 0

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
