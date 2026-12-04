module LangGraph.Checkpoint.PutWritesSpec (spec) where

import Control.Concurrent.STM (readTVarIO)
import qualified Data.Map as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointConfig
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , MetadataValue (..)
  , PendingWrite (..)
  , SaverError
  , ThreadId (..)
  , rootConfig
  , withCheckpointId
  )
import LangGraph.Checkpoint.Memory
  ( MemorySaver (..)
  , MemoryState (..)
  , StoredWrite (..)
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
  , shouldMatchList
  )

-- | The tests of pending writes, their special indices and their order.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Memory.putWrites" $ do
  it "does not duplicate a repeated task write" $ do
    (_, checkpointSaver) <- newTestSaver
    stored <- putTestCheckpoint checkpointSaver (CheckpointId "cp1") 0
    expectRight
      =<< saverPutWrites checkpointSaver stored [("ch", MetaText "val")] "task1" ""
    expectRight
      =<< saverPutWrites checkpointSaver stored [("ch", MetaText "val")] "task1" ""
    tuple <- expectTuple =<< saverGetTuple checkpointSaver stored
    pendingWrites tuple
      `shouldBe` [ PendingWrite
                    { pendingTaskId = "task1"
                    , pendingChannel = "ch"
                    , pendingValue = MetaText "val"
                    }
                 ]

  it "stores the special channels at their negative indices" $ do
    (memory, checkpointSaver) <- newTestSaver
    stored <- putTestCheckpoint checkpointSaver (CheckpointId "cp1") 0
    let errorWrite = ("__error__", MetaText "something went wrong")
        interruptWrite =
          ( "__interrupt__"
          , MetaMap (Map.fromList [("reason", MetaText "human_input")])
          )
    expectRight
      =<< saverPutWrites
        checkpointSaver
        stored
        [errorWrite, interruptWrite]
        "task1"
        ""
    state <- readTVarIO (memoryState memory)
    let key = (ThreadId "t1", CheckpointNamespace "", CheckpointId "cp1")
    case Map.lookup key (stateWrites state) of
      Nothing -> expectationFailure "expected the writes to be stored"
      Just storedWrites -> do
        Map.member ("task1", -1) storedWrites `shouldBe` True
        Map.member ("task1", -3) storedWrites `shouldBe` True
        Map.member ("task1", 0) storedWrites `shouldBe` False
        fmap storedChannel (Map.lookup ("task1", -1) storedWrites)
          `shouldBe` Just "__error__"
        fmap storedChannel (Map.lookup ("task1", -3) storedWrites)
          `shouldBe` Just "__interrupt__"
    tuple <- expectTuple =<< saverGetTuple checkpointSaver stored
    pendingWrites tuple
      `shouldMatchList` [ PendingWrite "task1" "__error__" (MetaText "something went wrong")
                        , PendingWrite
                            "task1"
                            "__interrupt__"
                            (MetaMap (Map.fromList [("reason", MetaText "human_input")]))
                        ]

  it "starts a new checkpoint with no pending writes" $ do
    (_, checkpointSaver) <- newTestSaver
    first <- putTestCheckpoint checkpointSaver (CheckpointId "cp1") 0
    expectRight
      =<< saverPutWrites checkpointSaver first [("ch", MetaText "old")] "task1" ""
    second <-
      expectRight
        =<< saverPut
          checkpointSaver
          (withCheckpointId (CheckpointId "cp1") (rootConfig (ThreadId "t1")))
          (testCheckpoint (CheckpointId "cp2"))
          (testMetadata 1)
          Map.empty
    tuple <- expectTuple =<< saverGetTuple checkpointSaver second
    tuplePendingWrites tuple `shouldBe` Just []

  it "orders pending writes by task path, then task id, then index" $ do
    (_, checkpointSaver) <- newTestSaver
    stored <- putTestCheckpoint checkpointSaver (CheckpointId "cp1") 0
    expectRight
      =<< saverPutWrites checkpointSaver stored [("ch", MetaInt 1)] "task-pathless" ""
    expectRight
      =<< saverPutWrites
        checkpointSaver
        stored
        [("ch", MetaText "second")]
        "task-a"
        "~pull, 02"
    expectRight
      =<< saverPutWrites
        checkpointSaver
        stored
        [("ch", MetaText "first")]
        "task-z"
        "~pull, 01"
    tuple <- expectTuple =<< saverGetTuple checkpointSaver stored
    map pendingValue (pendingWrites tuple)
      `shouldBe` [MetaInt 1, MetaText "first", MetaText "second"]

-- | The pending writes of a tuple, treating an absent list as empty.
pendingWrites :: CheckpointTuple v -> [PendingWrite v]
pendingWrites tuple =
  case tuplePendingWrites tuple of
    Nothing -> []
    Just writes -> writes

-- | A saver whose serializer accepts the checkpoint record, its metadata and
-- the metadata values used as channel values.
newTestSaver :: IO (MemorySaver, CheckpointSaver MetadataValue)
newTestSaver = do
  memory <- newMemorySaver testSerdeConfig
  pure (memory, memoryCheckpointSaver memory)

-- | The serializer configuration that accepts the checkpoint types used by the
-- put-writes tests.
testSerdeConfig :: SerdeConfig
testSerdeConfig =
  withAllowedTags
    ( Set.unions
        [ serdeTags (Proxy @(Checkpoint MetadataValue))
        , serdeTags (Proxy @CheckpointMetadata)
        , serdeTags (Proxy @(PendingWrite MetadataValue))
        , serdeTags (Proxy @MetadataValue)
        ]
    )
    defaultSerdeConfig

-- | Store one checkpoint at a step with no channel versions.
putTestCheckpoint ::
  CheckpointSaver MetadataValue ->
  CheckpointId ->
  Int ->
  IO CheckpointConfig
putTestCheckpoint checkpointSaver identifier step =
  expectRight
    =<< saverPut
      checkpointSaver
      (rootConfig (ThreadId "t1"))
      (testCheckpoint identifier)
      (testMetadata step)
      Map.empty

-- | A checkpoint with no channel values and no channel versions.
testCheckpoint :: CheckpointId -> Checkpoint MetadataValue
testCheckpoint identifier =
  Checkpoint
    { checkpointVersion = 1
    , checkpointId = identifier
    , checkpointTimestamp = testTime
    , checkpointValues = Map.empty
    , checkpointChannelVersions = Map.empty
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
