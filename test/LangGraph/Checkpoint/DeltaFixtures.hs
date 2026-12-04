-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | A fixture that builds a checkpoint chain with delta snapshots at known
-- steps, ported from @_delta_fixtures.py@ in the conformance suite.
module LangGraph.Checkpoint.DeltaFixtures
  ( DeltaChainOptions (..)
  , DeltaFixtureValue (..)
  , buildDeltaChain
  , defaultDeltaChainOptions
  , newDeltaChainSaver
  , spec
  ) where

import Data.ByteString.Char8 qualified as ByteString8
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
  , MetadataValue (..)
  , PendingWrite (..)
  , SaverError
  , ThreadId (..)
  , withCheckpointId
  )
import LangGraph.Checkpoint.Id (newCheckpointId)
import LangGraph.Checkpoint.Memory (memoryCheckpointSaver, newMemorySaver)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeType (..)
  , TypeTag (..)
  , decodeFields
  , defaultSerdeConfig
  , encodeField
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.Types (DeltaSnapshot (..))
import Test.Hspec (Expectation, Spec, describe, it, shouldBe)

-- | The value a delta-chain fixture stores in a channel: either a plain value
-- or a delta snapshot wrapping one.
data DeltaFixtureValue
  = -- | A plain channel value.
    FixturePlain MetadataValue
  | -- | A delta snapshot wrapping a channel value.
    FixtureSnapshot (DeltaSnapshot MetadataValue)
  deriving stock (Eq, Show)

-- | The options that shape a delta-chain fixture.
data DeltaChainOptions v = DeltaChainOptions
  { -- | The thread the chain is stored on, or 'Nothing' for a generated one.
    deltaChainThreadId :: Maybe ThreadId
  , -- | The namespace the chain is stored in.
    deltaChainNamespace :: CheckpointNamespace
  , -- | The channel that carries the snapshots and writes.
    deltaChainChannel :: Text
  , -- | The steps at which a snapshot is stored.
    deltaChainSnapshotsAtSteps :: [Int]
  , -- | The number of checkpoints in the chain.
    deltaChainTotalSteps :: Int
  , -- | The value stored at a snapshot step.
    deltaChainSnapshotValue :: Int -> v
  , -- | The value stored as a pending write at a non-snapshot step.
    deltaChainWriteValue :: Int -> v
  }

-- | The default options: a six-step chain on a generated thread, with a
-- snapshot at step @0@ and the step index as both snapshot and write value.
defaultDeltaChainOptions :: DeltaChainOptions DeltaFixtureValue
defaultDeltaChainOptions =
  DeltaChainOptions
    { deltaChainThreadId = Nothing
    , deltaChainNamespace = CheckpointNamespace ""
    , deltaChainChannel = "messages"
    , deltaChainSnapshotsAtSteps = [0]
    , deltaChainTotalSteps = 6
    , deltaChainSnapshotValue =
        \step -> FixtureSnapshot (DeltaSnapshot (MetaInt step))
    , deltaChainWriteValue = \step -> FixturePlain (MetaInt step)
    }

-- | Build a parent chain of checkpoints, storing a delta snapshot at each
-- requested step and a pending write at every other step.
--
-- The returned configurations are the stored configurations, oldest first.
-- Each configuration names its checkpoint, so a later step can link to the
-- previous one as its parent.
buildDeltaChain ::
  CheckpointSaver v ->
  DeltaChainOptions v ->
  IO [CheckpointConfig]
buildDeltaChain saver options = do
  thread <-
    case deltaChainThreadId options of
      Just thread -> pure thread
      Nothing -> ThreadId . unCheckpointId <$> newCheckpointId Nothing
  let namespace = deltaChainNamespace options
      snapshotSet = Set.fromList (deltaChainSnapshotsAtSteps options)
      baseConfig =
        CheckpointConfig
          { configThreadId = thread
          , configNamespace = Just namespace
          , configCheckpoint = Nothing
          , configMetadata = Map.empty
          , configExtra = Map.empty
          }
  go baseConfig snapshotSet 0 Nothing []
  where
    go baseConfig snapshotSet step previous stored
      | step >= deltaChainTotalSteps options = pure (reverse stored)
      | otherwise = do
          identifier <- newCheckpointId Nothing
          let snapshot = Set.member step snapshotSet
              channel = deltaChainChannel options
              values =
                if snapshot
                  then Map.singleton channel (deltaChainSnapshotValue options step)
                  else Map.empty
              versions =
                if snapshot
                  then Map.singleton channel (VersionInt (step + 1))
                  else Map.empty
              checkpoint =
                Checkpoint
                  { checkpointVersion = 1
                  , checkpointId = identifier
                  , checkpointTimestamp = fixtureTime
                  , checkpointValues = values
                  , checkpointChannelVersions = versions
                  , checkpointVersionsSeen = Map.empty
                  , checkpointUpdatedChannels = Nothing
                  }
              config = parentConfig baseConfig previous
          storedConfig <-
            expectRight
              =<< saverPut
                saver
                config
                checkpoint
                (fixtureMetadata step)
                versions
          if snapshot
            then pure ()
            else
              expectRight
                =<< saverPutWrites
                  saver
                  storedConfig
                  [(channel, deltaChainWriteValue options step)]
                  (fixtureTaskId step)
                  ""
          go baseConfig snapshotSet (step + 1) (Just storedConfig) (storedConfig : stored)

-- | A saver over 'DeltaFixtureValue' whose serializer accepts the checkpoint
-- record, its metadata, its pending writes and the fixture values.
newDeltaChainSaver :: IO (CheckpointSaver DeltaFixtureValue)
newDeltaChainSaver = do
  memory <- newMemorySaver deltaChainSerdeConfig
  pure (memoryCheckpointSaver memory)

-- | The serializer configuration accepted by 'newDeltaChainSaver'.
deltaChainSerdeConfig :: SerdeConfig
deltaChainSerdeConfig =
  withAllowedTags
    ( Set.unions
        [ serdeTags (Proxy @(Checkpoint DeltaFixtureValue))
        , serdeTags (Proxy @CheckpointMetadata)
        , serdeTags (Proxy @(PendingWrite DeltaFixtureValue))
        , serdeTags (Proxy @DeltaFixtureValue)
        ]
    )
    defaultSerdeConfig

-- | A fixture value serializes as a variant name and the wrapped metadata
-- value.
instance SerdeType DeltaFixtureValue where
  serdeTag _ = TypeTag "LangGraph.Checkpoint.DeltaFixtures.DeltaFixtureValue"
  serdeTags _ =
    Set.unions
      [ Set.singleton (serdeTag (Proxy @DeltaFixtureValue))
      , serdeTags (Proxy @MetadataValue)
      , serdeTags (Proxy @(DeltaSnapshot MetadataValue))
      ]
  serdeEncode value =
    case value of
      FixturePlain metadata ->
        encodeField (ByteString8.pack "plain")
          <> encodeField (serdeEncode metadata)
      FixtureSnapshot (DeltaSnapshot metadata) ->
        encodeField (ByteString8.pack "snapshot")
          <> encodeField (serdeEncode metadata)
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [variantField, payloadField] ->
        case ByteString8.unpack variantField of
          "plain" -> FixturePlain <$> serdeDecode payloadField
          "snapshot" ->
            FixtureSnapshot . DeltaSnapshot <$> serdeDecode payloadField
          other -> Left ("unknown delta fixture value: " <> Text.pack other)
      _ -> Left "DeltaFixtureValue payload must contain exactly two fields"

-- | The configuration of the previous step when there is one, so the stored
-- checkpoint links to its parent.
parentConfig :: CheckpointConfig -> Maybe CheckpointConfig -> CheckpointConfig
parentConfig baseConfig previous =
  case previous >>= configCheckpoint of
    Nothing -> baseConfig
    Just parent -> withCheckpointId parent baseConfig

-- | The loop metadata of a fixture checkpoint.
fixtureMetadata :: Int -> CheckpointMetadata
fixtureMetadata step =
  CheckpointMetadata
    { metadataSource = Just SourceLoop
    , metadataStep = Just step
    , metadataParents = Map.empty
    , metadataRunId = Nothing
    , metadataCountersSinceDeltaSnapshot = Map.empty
    , metadataExtra = Map.empty
    }

-- | The task identifier of the write stored at a fixture step.
--
-- A pathless write sorts before the task writes the ordering tests add, and
-- the deterministic identifier makes the fixture reproducible.
fixtureTaskId :: Int -> Text
fixtureTaskId step = "task-" <> Text.pack (show step)

-- | The timestamp every fixture checkpoint carries.
fixtureTime :: UTCTime
fixtureTime = UTCTime (fromGregorian 2024 1 1) 0

-- | Unwrap a successful result or fail the test.
expectRight :: Show e => Either e a -> IO a
expectRight result =
  case result of
    Right value -> pure value
    Left failure -> fail ("expected a successful fixture operation, got " <> show failure)

-- | Unwrap a stored checkpoint tuple or fail the test.
expectTuple ::
  Either SaverError (Maybe (CheckpointTuple DeltaFixtureValue)) ->
  IO (CheckpointTuple DeltaFixtureValue)
expectTuple result = do
  maybeTuple <- expectRight result
  case maybeTuple of
    Just tuple -> pure tuple
    Nothing -> fail "expected a checkpoint tuple, got no tuple"

-- | Verify that the fixture stored the requested checkpoints, the snapshots
-- at the requested steps and one write at every other step.
spec :: Spec
spec = describe "LangGraph.Checkpoint.DeltaFixtures" $ do
  it "stores the requested snapshots and a write at every other step" $ do
    saver <- newDeltaChainSaver
    let snapshotSteps = [0, 2]
        options =
          defaultDeltaChainOptions
            { deltaChainThreadId = Just (ThreadId "delta-thread")
            , deltaChainChannel = "ch"
            , deltaChainSnapshotsAtSteps = snapshotSteps
            , deltaChainTotalSteps = 5
            }
    configs <- buildDeltaChain saver options
    length configs `shouldBe` 5
    mapM_ (verifyStep saver snapshotSteps) (zip [0 ..] configs)

-- | Verify one step of the delta chain.
verifyStep ::
  CheckpointSaver DeltaFixtureValue ->
  [Int] ->
  (Int, CheckpointConfig) ->
  Expectation
verifyStep saver snapshotSteps (step, config) = do
  tuple <- expectTuple =<< saverGetTuple saver config
  let values = checkpointValues (tupleCheckpoint tuple)
      writes =
        case tuplePendingWrites tuple of
          Nothing -> []
          Just stored -> stored
  if step `elem` snapshotSteps
    then do
      Map.lookup "ch" values
        `shouldBe` Just (FixtureSnapshot (DeltaSnapshot (MetaInt step)))
      writes `shouldBe` []
    else do
      Map.member "ch" values `shouldBe` False
      map pendingValue writes `shouldBe` [FixturePlain (MetaInt step)]
  configCheckpoint (tupleConfig tuple)
    `shouldBe` Just (checkpointId (tupleCheckpoint tuple))
