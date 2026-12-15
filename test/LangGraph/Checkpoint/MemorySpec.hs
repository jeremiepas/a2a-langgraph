module LangGraph.Checkpoint.MemorySpec (spec) where

import Control.Concurrent.STM (atomically, readTVar, readTVarIO, writeTVar)
import qualified Data.ByteString as ByteString
import Data.Char (isDigit)
import Data.Map (Map)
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
  , DeltaChannelHistory (..)
  , MetadataValue (..)
  , PendingWrite (..)
  , PruneStrategy (..)
  , SaverError (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  , withAllowlist
  , withCheckpointId
  )
import LangGraph.Checkpoint.Memory
  ( Blob (..)
  , MemorySaver (..)
  , MemoryState (..)
  , memoryCheckpointSaver
  , newMemorySaver
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeError (..)
  , SerdeType (..)
  , TypeTag (..)
  , TypedValue (..)
  , defaultSerdeConfig
  , serdeTags
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.Types (DeltaSnapshot (..), Send (..))
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  )

-- | The tests of the in-memory saver and its state transitions.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Memory" $ do
  it "exposes the record through memoryCheckpointSaver from one TVar" $ do
    saver <- newMemorySaver checkpointSerdeConfig
    let checkpointSaver :: CheckpointSaver Text
        checkpointSaver = memoryCheckpointSaver saver
        config = rootConfig (ThreadId "t1")
        identifier = CheckpointId "cp-default"
    memorySerde saver `shouldBe` checkpointSerdeConfig
    saverSerde checkpointSaver `shouldBe` checkpointSerdeConfig
    state <- readTVarIO (memoryState saver)
    stateCheckpoints state `shouldBe` Map.empty
    stateWrites state `shouldBe` Map.empty
    stateBlobs state `shouldBe` Map.empty
    _ <-
      expectRight
        =<< saverPut
          checkpointSaver
          config
          (testCheckpoint identifier 0)
          (testMetadata 0)
          (Map.singleton "msg" (VersionInt 1))
    tuple <-
      expectTuple
        =<< saverGetTuple checkpointSaver (withCheckpointId identifier config)
    checkpointId (tupleCheckpoint tuple) `shouldBe` identifier

  describe "next version" $ do
    it "In-memory version has a fixed-width integer part" $ do
      checkpointSaver <- newTestCheckpointSaver
      first <- expectRight =<< saverNextVersion checkpointSaver Nothing
      first `shouldSatisfy` isFixedWidthVersion "1"
      second <- expectRight =<< saverNextVersion checkpointSaver (Just first)
      second `shouldSatisfy` isFixedWidthVersion "2"
      second `shouldSatisfy` (> first)

    it "increments an integer current version in the fixed-width form" $ do
      checkpointSaver <- newTestCheckpointSaver
      next <- expectRight =<< saverNextVersion checkpointSaver (Just (VersionInt 41))
      next `shouldSatisfy` isFixedWidthVersion "42"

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

    it "A known identifier returns its checkpoint" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          secondConfig = withCheckpointId (CheckpointId "cp2") config
      putTestCheckpoint checkpointSaver config (CheckpointId "cp1") 0
      putTestCheckpoint checkpointSaver config (CheckpointId "cp2") 1
      tuple <- expectTuple =<< saverGetTuple checkpointSaver secondConfig
      configThreadId (tupleConfig tuple) `shouldBe` ThreadId "t1"
      configNamespace (tupleConfig tuple)
        `shouldBe` Just (CheckpointNamespace "")
      configCheckpoint (tupleConfig tuple) `shouldBe` Just (CheckpointId "cp2")
      checkpointId (tupleCheckpoint tuple) `shouldBe` CheckpointId "cp2"

    it "Missing checkpoint is a normal result; an unknown thread returns no tuple" $ do
      checkpointSaver <- newTestCheckpointSaver
      saverGetTuple checkpointSaver (rootConfig (ThreadId "missing"))
        `shouldReturn` Right Nothing

    it "A serializer failure is an error value" $ do
      memory <- newMemorySaver testSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
          config = rootConfig (ThreadId "t1")
          identifier = CheckpointId "cp-corrupt"
          checkpoint =
            (testCheckpoint identifier 0)
              { checkpointValues = Map.singleton "msg" "hello"
              , checkpointChannelVersions = Map.singleton "msg" (VersionInt 1)
              }
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            checkpoint
            (testMetadata 0)
            (Map.singleton "msg" (VersionInt 1))
      atomically $ do
        state <- readTVar (memoryState memory)
        let blobKey =
              (ThreadId "t1", CheckpointNamespace "", "msg", VersionInt 1)
            corrupt = TypedValue (TypeTag "str") (ByteString.pack [0xff])
        writeTVar
          (memoryState memory)
          state
            { stateBlobs =
                Map.insert blobKey (BlobValue corrupt) (stateBlobs state)
            }
      result <- saverGetTuple checkpointSaver (withCheckpointId identifier config)
      result
        `shouldSatisfy` \case
          Left (SaverDecode (DecodeFailed (TypeTag "str") _)) -> True
          _ -> False

    it "Missing namespace defaults to the root" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
      putTestCheckpoint checkpointSaver config (CheckpointId "cp-root") 0
      tuple <- expectTuple =<< saverGetTuple checkpointSaver config
      configNamespace (tupleConfig tuple)
        `shouldBe` Just (CheckpointNamespace "")
      checkpointId (tupleCheckpoint tuple) `shouldBe` CheckpointId "cp-root"

    it "First checkpoint has no parent and the second names the first" $ do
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

    it "An empty blob is omitted from channel values" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          identifier = CheckpointId "cp-empty"
          checkpoint =
            (testCheckpoint identifier 0)
              { checkpointValues = Map.empty
              , checkpointChannelVersions =
                  Map.singleton "messages" (VersionText "v1")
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
            (withCheckpointId identifier config)
      Map.member "messages" (checkpointValues (tupleCheckpoint tuple))
        `shouldBe` False

    it "A value blob is loaded" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          identifier = CheckpointId "cp-value"
          checkpoint =
            (testCheckpoint identifier 0)
              { checkpointValues = Map.singleton "msg" "hello"
              , checkpointChannelVersions = Map.singleton "msg" (VersionInt 1)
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
            (withCheckpointId identifier config)
      Map.lookup "msg" (checkpointValues (tupleCheckpoint tuple))
        `shouldBe` Just "hello"

  describe "list" $ do
    it "Filter by metadata source" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
      putTestCheckpointWithSource checkpointSaver config (CheckpointId "cp0") 0 SourceInput
      putTestCheckpointWithSource checkpointSaver config (CheckpointId "cp1") 1 SourceLoop
      putTestCheckpointWithSource checkpointSaver config (CheckpointId "cp2") 2 SourceInput
      putTestCheckpointWithSource checkpointSaver config (CheckpointId "cp3") 3 SourceLoop
      tuples <-
        expectRight
          =<< saverList
            checkpointSaver
            (Just config)
            (Map.singleton "source" (MetaText "input"))
            Nothing
            Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp2", CheckpointId "cp0"]
      map (metadataSource . tupleMetadata) tuples
        `shouldBe` [Just SourceInput, Just SourceInput]

    it "Cursor excludes the named checkpoint and newer ones" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          before = withCheckpointId (CheckpointId "cp2") config
      putFourCheckpoints checkpointSaver config
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty (Just before) Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp1", CheckpointId "cp0"]
      map (metadataStep . tupleMetadata) tuples
        `shouldBe` [Just 1, Just 0]

    it "Limit and newest-first order" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
      putFourCheckpoints checkpointSaver config
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing (Just 2)
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp3", CheckpointId "cp2"]
      length tuples `shouldBe` 2
      emptyTuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing (Just 0)
      emptyTuples `shouldBe` []
      nonPositiveTuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing (Just (-1))
      nonPositiveTuples `shouldBe` []

    it "lists checkpoints newest first by descending identifier" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
      putFourCheckpoints checkpointSaver config
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp3", CheckpointId "cp2", CheckpointId "cp1", CheckpointId "cp0"]
      map (metadataStep . tupleMetadata) tuples
        `shouldBe` [Just 3, Just 2, Just 1, Just 0]

    it "lists only the checkpoint identifier named by the base configuration" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          exactConfig = withCheckpointId (CheckpointId "cp2") config
      putFourCheckpoints checkpointSaver config
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just exactConfig) Map.empty Nothing Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp2"]

    it "A configuration without a namespace lists every namespace" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t2")
          innerConfig = config {configNamespace = Just (CheckpointNamespace "inner")}
      putTestCheckpoint checkpointSaver config (CheckpointId "cp-root") 0
      putTestCheckpoint checkpointSaver innerConfig (CheckpointId "cp-inner") 1
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing Nothing
      length tuples `shouldBe` 2
      Set.fromList (map (configNamespace . tupleConfig) tuples)
        `shouldBe` Set.fromList
          [ Just (CheckpointNamespace "")
          , Just (CheckpointNamespace "inner")
          ]

    it "lists every thread and namespace when no base configuration is given" $ do
      checkpointSaver <- newTestCheckpointSaver
      let first = rootConfig (ThreadId "t1")
          second = rootConfig (ThreadId "t2")
          inner = second {configNamespace = Just (CheckpointNamespace "inner")}
      putTestCheckpoint checkpointSaver first (CheckpointId "cp1") 0
      putTestCheckpoint checkpointSaver second (CheckpointId "cp2") 1
      putTestCheckpoint checkpointSaver inner (CheckpointId "cp3") 2
      tuples <-
        expectRight
          =<< saverList checkpointSaver Nothing Map.empty Nothing Nothing
      length tuples `shouldBe` 3
      Set.fromList (map (checkpointId . tupleCheckpoint) tuples)
        `shouldBe` Set.fromList
          [ CheckpointId "cp1"
          , CheckpointId "cp2"
          , CheckpointId "cp3"
          ]

  describe "put" $ do
    it "Put returns a configuration for the stored checkpoint" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          identifier = CheckpointId "cp1"
          checkpoint =
            (testCheckpoint identifier 0)
              { checkpointValues = Map.singleton "k" "v"
              , checkpointChannelVersions = Map.singleton "k" (VersionInt 1)
              }
      stored <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            checkpoint
            (testMetadata 0)
            (Map.singleton "k" (VersionInt 1))
      configThreadId stored `shouldBe` ThreadId "t1"
      configNamespace stored `shouldBe` Just (CheckpointNamespace "")
      configCheckpoint stored `shouldBe` Just identifier
      tuple <-
        expectTuple
          =<< saverGetTuple
            checkpointSaver
            (withCheckpointId identifier config)
      Map.lookup "k" (checkpointValues (tupleCheckpoint tuple))
        `shouldBe` Just "v"
      Map.lookup "k" (checkpointChannelVersions (tupleCheckpoint tuple))
        `shouldBe` Just (VersionInt 1)
      configCheckpoint (tupleConfig tuple) `shouldBe` Just identifier

    it "All checkpoint fields round-trip" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          identifier = CheckpointId "cp-full"
          versionsSeen =
            Map.fromList [("node1", Map.singleton "ch" (VersionInt 1))]
          checkpoint =
            Checkpoint
              { checkpointVersion = 1
              , checkpointId = identifier
              , checkpointTimestamp = testTime
              , checkpointValues = Map.singleton "msg" "hello"
              , checkpointChannelVersions = Map.singleton "msg" (VersionInt 1)
              , checkpointVersionsSeen = versionsSeen
              , checkpointUpdatedChannels = Just ["msg"]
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
            (withCheckpointId identifier config)
      let stored = tupleCheckpoint tuple
      checkpointId stored `shouldBe` identifier
      checkpointTimestamp stored `shouldBe` testTime
      checkpointVersion stored `shouldBe` 1
      checkpointValues stored `shouldBe` Map.singleton "msg" "hello"
      checkpointChannelVersions stored
        `shouldBe` Map.singleton "msg" (VersionInt 1)
      checkpointVersionsSeen stored `shouldBe` versionsSeen
      checkpointUpdatedChannels stored `shouldBe` Just ["msg"]

    it "Configuration metadata is merged" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config =
            (rootConfig (ThreadId "t1"))
              { configMetadata =
                  Map.fromList
                    [ ("run_id", MetaText "my_run_id")
                    , ("thread_id", MetaText "ignored")
                    ]
              , configExtra =
                  Map.fromList
                    [ ("__super_private_key", MetaText "super_private_value")
                    , ("extra", MetaText "kept")
                    ]
              }
          identifier = CheckpointId "cp-meta"
          metadata =
            (testMetadata 1)
              { metadataExtra =
                  Map.fromList
                    [ ("writes", MetaMap Map.empty)
                    , ("score", MetaInt 1)
                    ]
              }
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            (testCheckpoint identifier 1)
            metadata
            (Map.singleton "msg" (VersionInt 2))
      tuple <-
        expectTuple
          =<< saverGetTuple
            checkpointSaver
            (withCheckpointId identifier config)
      metadataSource (tupleMetadata tuple) `shouldBe` Just SourceLoop
      metadataStep (tupleMetadata tuple) `shouldBe` Just 1
      metadataRunId (tupleMetadata tuple) `shouldBe` Just "my_run_id"
      Map.lookup "score" (metadataExtra (tupleMetadata tuple))
        `shouldBe` Just (MetaInt 1)
      Map.lookup "writes" (metadataExtra (tupleMetadata tuple))
        `shouldBe` Just (MetaMap Map.empty)
      Map.lookup "extra" (metadataExtra (tupleMetadata tuple))
        `shouldBe` Just (MetaText "kept")
      Map.member "__super_private_key" (metadataExtra (tupleMetadata tuple))
        `shouldBe` False
      Map.member "thread_id" (metadataExtra (tupleMetadata tuple))
        `shouldBe` False

    it "records the parent and returns the stored checkpoint's own identifier" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          firstConfig = withCheckpointId (CheckpointId "cp1") config
          secondConfig = withCheckpointId (CheckpointId "cp2") config
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            (testCheckpoint (CheckpointId "cp1") 0)
            (testMetadata 0)
            (Map.singleton "msg" (VersionInt 1))
      secondStored <-
        expectRight
          =<< saverPut
            checkpointSaver
            firstConfig
            (testCheckpoint (CheckpointId "cp2") 1)
            (testMetadata 1)
            (Map.singleton "msg" (VersionInt 2))
      configThreadId secondStored `shouldBe` ThreadId "t1"
      configNamespace secondStored `shouldBe` Just (CheckpointNamespace "")
      configCheckpoint secondStored `shouldBe` Just (CheckpointId "cp2")
      secondTuple <- expectTuple =<< saverGetTuple checkpointSaver secondConfig
      case tupleParentConfig secondTuple of
        Nothing -> expectationFailure "expected the second checkpoint to have a parent"
        Just parent -> do
          configThreadId parent `shouldBe` ThreadId "t1"
          configNamespace parent `shouldBe` Just (CheckpointNamespace "")
          configCheckpoint parent `shouldBe` Just (CheckpointId "cp1")

  describe "delta and send channel values" $ do
    it "A delta snapshot round-trips as a channel value" $ do
      checkpointSaver <- newDeltaTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          identifier = CheckpointId "cp-delta"
          value = DeltaSnapshot "3"
          checkpoint =
            Checkpoint
              { checkpointVersion = 1
              , checkpointId = identifier
              , checkpointTimestamp = testTime
              , checkpointValues = Map.singleton "messages" value
              , checkpointChannelVersions = Map.singleton "messages" (VersionInt 1)
              , checkpointVersionsSeen = Map.empty
              , checkpointUpdatedChannels = Nothing
              }
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            checkpoint
            (testMetadata 0)
            (Map.singleton "messages" (VersionInt 1))
      tuple <-
        expectTuple
          =<< saverGetTuple checkpointSaver (withCheckpointId identifier config)
      Map.lookup "messages" (checkpointValues (tupleCheckpoint tuple))
        `shouldBe` Just value

    it "A send value round-trips" $ do
      checkpointSaver <- newSendTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          identifier = CheckpointId "cp-send"
          value = Send "agent" (42 :: Int) Nothing
          checkpoint =
            Checkpoint
              { checkpointVersion = 1
              , checkpointId = identifier
              , checkpointTimestamp = testTime
              , checkpointValues = Map.singleton "msg" value
              , checkpointChannelVersions = Map.singleton "msg" (VersionInt 1)
              , checkpointVersionsSeen = Map.empty
              , checkpointUpdatedChannels = Nothing
              }
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            checkpoint
            (testMetadata 0)
            (Map.singleton "msg" (VersionInt 1))
      tuple <-
        expectTuple
          =<< saverGetTuple checkpointSaver (withCheckpointId identifier config)
      Map.lookup "msg" (checkpointValues (tupleCheckpoint tuple))
        `shouldBe` Just value

  describe "allowlist" $ do
    it "A derived saver reads a type the original blocks" $ do
      let sampleTag = serdeTag (Proxy @Sample)
          blockedConfig =
            withAllowedTags
              ( Set.fromList
                  [ serdeTag (Proxy @(Checkpoint Sample))
                  , serdeTag (Proxy @CheckpointMetadata)
                  , serdeTag (Proxy @(PendingWrite Sample))
                  ]
              )
              defaultSerdeConfig
      memory <- newMemorySaver blockedConfig
      let blockedSaver :: CheckpointSaver Sample
          blockedSaver = memoryCheckpointSaver memory
          config = rootConfig (ThreadId "t1")
          identifier = CheckpointId "cp-sample"
          checkpoint =
            Checkpoint
              { checkpointVersion = 1
              , checkpointId = identifier
              , checkpointTimestamp = testTime
              , checkpointValues = Map.singleton "msg" (Sample "sample-value")
              , checkpointChannelVersions = Map.singleton "msg" (VersionInt 1)
              , checkpointVersionsSeen = Map.empty
              , checkpointUpdatedChannels = Nothing
              }
      _ <-
        expectRight
          =<< saverPut
            blockedSaver
            config
            checkpoint
            (testMetadata 0)
            (Map.singleton "msg" (VersionInt 1))
      blockedResult <-
        saverGetTuple blockedSaver (withCheckpointId identifier config)
      blockedResult
        `shouldSatisfy` \case
          Left (SaverDecode (BlockedType tag)) -> tag == sampleTag
          _ -> False
      let derived =
            withAllowlist (Set.singleton sampleTag) blockedSaver
      tuple <-
        expectTuple
          =<< saverGetTuple derived (withCheckpointId identifier config)
      Map.lookup "msg" (checkpointValues (tupleCheckpoint tuple))
        `shouldBe` Just (Sample "sample-value")
      stillBlocked <-
        saverGetTuple blockedSaver (withCheckpointId identifier config)
      stillBlocked
        `shouldSatisfy` \case
          Left (SaverDecode (BlockedType tag)) -> tag == sampleTag
          _ -> False

  describe "delete for runs" $ do
    it "Only the named run is removed" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
      putTestCheckpointForRun checkpointSaver config (CheckpointId "cp-run1") 0 "run1"
      putTestCheckpointForRun checkpointSaver config (CheckpointId "cp-run2") 1 "run2"
      expectRight =<< saverDeleteForRuns checkpointSaver ["run1"]
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp-run2"]
      map (metadataRunId . tupleMetadata) tuples `shouldBe` [Just "run2"]
      saverGetTuple
        checkpointSaver
        (withCheckpointId (CheckpointId "cp-run1") config)
        `shouldReturn` Right Nothing

    it "deletes a run across every namespace and leaves other runs" $ do
      checkpointSaver <- newTestCheckpointSaver
      let root = rootConfig (ThreadId "t1")
          child = root {configNamespace = Just (CheckpointNamespace "child:1")}
      putTestCheckpointForRun checkpointSaver root (CheckpointId "cp-root") 0 "run1"
      putTestCheckpointForRun checkpointSaver child (CheckpointId "cp-child") 1 "run1"
      putTestCheckpointForRun checkpointSaver root (CheckpointId "cp-other") 2 "run2"
      expectRight =<< saverDeleteForRuns checkpointSaver ["run1"]
      saverGetTuple
        checkpointSaver
        (withCheckpointId (CheckpointId "cp-root") root)
        `shouldReturn` Right Nothing
      saverGetTuple
        checkpointSaver
        (withCheckpointId (CheckpointId "cp-child") child)
        `shouldReturn` Right Nothing
      remaining <-
        expectTuple
          =<< saverGetTuple
            checkpointSaver
            (withCheckpointId (CheckpointId "cp-other") root)
      metadataRunId (tupleMetadata remaining) `shouldBe` Just "run2"

    it "Deleting a run removes its pending writes" $ do
      memory <- newMemorySaver testSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
          config = rootConfig (ThreadId "t1")
          runConfig = withCheckpointId (CheckpointId "cp-run1") config
      stored <-
        storeTestCheckpointForRun
          checkpointSaver
          config
          (CheckpointId "cp-run1")
          0
          "run1"
      expectRight
        =<< saverPutWrites
          checkpointSaver
          stored
          [("msg", "pending-write")]
          "task1"
          ""
      preTuple <- expectTuple =<< saverGetTuple checkpointSaver runConfig
      maybe 0 length (tuplePendingWrites preTuple) `shouldBe` 1
      expectRight =<< saverDeleteForRuns checkpointSaver ["run1"]
      saverGetTuple checkpointSaver runConfig `shouldReturn` Right Nothing
      state <- readTVarIO (memoryState memory)
      Map.null (stateWrites state) `shouldBe` True

    it "treats an empty or unknown run list as a no-op" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
      putTestCheckpointForRun checkpointSaver config (CheckpointId "cp-run1") 0 "run1"
      expectRight =<< saverDeleteForRuns checkpointSaver []
      expectRight =<< saverDeleteForRuns checkpointSaver ["unknown"]
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp-run1"]

  describe "delete thread" $ do
    it "Deleting a thread removes both namespaces" $ do
      memory <- newMemorySaver testSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
          root = rootConfig (ThreadId "t1")
          child = root {configNamespace = Just (CheckpointNamespace "child:1")}
          other = rootConfig (ThreadId "t2")
      rootStored <-
        storeTestCheckpoint checkpointSaver root (CheckpointId "cp-root") 0
      childStored <-
        storeTestCheckpoint checkpointSaver child (CheckpointId "cp-child") 1
      otherStored <-
        storeTestCheckpoint checkpointSaver other (CheckpointId "cp-other") 2
      expectRight
        =<< saverPutWrites
          checkpointSaver
          rootStored
          [("msg", "root-write")]
          "task-root"
          ""
      expectRight
        =<< saverPutWrites
          checkpointSaver
          childStored
          [("msg", "child-write")]
          "task-child"
          ""
      expectRight
        =<< saverPutWrites
          checkpointSaver
          otherStored
          [("msg", "other-write")]
          "task-other"
          ""
      expectRight =<< saverDeleteThread checkpointSaver (ThreadId "t1")
      saverGetTuple checkpointSaver root `shouldReturn` Right Nothing
      saverGetTuple checkpointSaver child `shouldReturn` Right Nothing
      otherTuple <- expectTuple =<< saverGetTuple checkpointSaver other
      checkpointId (tupleCheckpoint otherTuple) `shouldBe` CheckpointId "cp-other"
      state <- readTVarIO (memoryState memory)
      Map.member (ThreadId "t1") (stateCheckpoints state) `shouldBe` False
      let t1Writes =
            Map.filterWithKey
              (\(thread, _, _) _ -> thread == ThreadId "t1")
              (stateWrites state)
          t1Blobs =
            Map.filterWithKey
              (\(thread, _, _, _) _ -> thread == ThreadId "t1")
              (stateBlobs state)
      Map.null t1Writes `shouldBe` True
      Map.null t1Blobs `shouldBe` True
      Map.member
        (ThreadId "t2", CheckpointNamespace "", CheckpointId "cp-other")
        (stateWrites state)
        `shouldBe` True
      Map.member
        (ThreadId "t2", CheckpointNamespace "", "msg", VersionInt 3)
        (stateBlobs state)
        `shouldBe` True

    it "succeeds when the thread does not exist" $ do
      memory <- newMemorySaver testSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
      saverDeleteThread checkpointSaver (ThreadId "missing")
        `shouldReturn` Right ()
      state <- readTVarIO (memoryState memory)
      stateCheckpoints state `shouldBe` Map.empty
      stateWrites state `shouldBe` Map.empty
      stateBlobs state `shouldBe` Map.empty

  describe "copy thread" $ do
    it "Three checkpoints are copied with their identifiers" $ do
      memory <- newMemorySaver testSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
          source = rootConfig (ThreadId "t1")
          target = rootConfig (ThreadId "t2")
          cp0 = CheckpointId "cp0"
          cp1 = CheckpointId "cp1"
          cp2 = CheckpointId "cp2"
      _ <- storeTestCheckpoint checkpointSaver source cp0 0
      _ <- storeTestCheckpoint checkpointSaver (withCheckpointId cp0 source) cp1 1
      stored2 <- storeTestCheckpoint checkpointSaver (withCheckpointId cp1 source) cp2 2
      expectRight
        =<< saverPutWrites
          checkpointSaver
          stored2
          [("msg", "pending-write")]
          "task-copy"
          ""
      expectRight =<< saverCopyThread checkpointSaver (ThreadId "t1") (ThreadId "t2")
      sourceTuples <-
        expectRight
          =<< saverList checkpointSaver (Just source) Map.empty Nothing Nothing
      targetTuples <-
        expectRight
          =<< saverList checkpointSaver (Just target) Map.empty Nothing Nothing
      length sourceTuples `shouldBe` 3
      length targetTuples `shouldBe` 3
      map (checkpointId . tupleCheckpoint) targetTuples
        `shouldBe` [cp2, cp1, cp0]
      map (checkpointValues . tupleCheckpoint) targetTuples
        `shouldBe` map (checkpointValues . tupleCheckpoint) sourceTuples
      map (metadataStep . tupleMetadata) targetTuples
        `shouldBe` [Just 2, Just 1, Just 0]
      map tupleMetadata targetTuples
        `shouldBe` map tupleMetadata sourceTuples
      target1 <- expectTuple =<< saverGetTuple checkpointSaver (withCheckpointId cp1 target)
      target2 <- expectTuple =<< saverGetTuple checkpointSaver (withCheckpointId cp2 target)
      case tupleParentConfig target1 of
        Nothing -> expectationFailure "expected cp1 to keep its parent link"
        Just parent ->
          configCheckpoint parent `shouldBe` Just cp0
      maybe [] (map pendingChannel) (tuplePendingWrites target2)
        `shouldBe` ["msg"]
      source2 <- expectTuple =<< saverGetTuple checkpointSaver (withCheckpointId cp2 source)
      maybe [] (map pendingChannel) (tuplePendingWrites source2)
        `shouldBe` ["msg"]

    it "Namespaces are copied" $ do
      memory <- newMemorySaver testSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
          root = rootConfig (ThreadId "t1")
          child = root {configNamespace = Just (CheckpointNamespace "child:1")}
          target = rootConfig (ThreadId "t2")
      _ <- storeTestCheckpoint checkpointSaver root (CheckpointId "cp-root") 0
      _ <- storeTestCheckpoint checkpointSaver child (CheckpointId "cp-child") 1
      expectRight =<< saverCopyThread checkpointSaver (ThreadId "t1") (ThreadId "t2")
      sourceTuples <-
        expectRight
          =<< saverList checkpointSaver (Just root) Map.empty Nothing Nothing
      targetTuples <-
        expectRight
          =<< saverList checkpointSaver (Just target) Map.empty Nothing Nothing
      length sourceTuples `shouldBe` 2
      length targetTuples `shouldBe` 2
      Set.fromList (map (configNamespace . tupleConfig) targetTuples)
        `shouldBe` Set.fromList
          [ Just (CheckpointNamespace "")
          , Just (CheckpointNamespace "child:1")
          ]
      Set.fromList (map (checkpointId . tupleCheckpoint) targetTuples)
        `shouldBe` Set.fromList [CheckpointId "cp-root", CheckpointId "cp-child"]
      Map.fromList
        [ (checkpointId (tupleCheckpoint tuple), checkpointValues (tupleCheckpoint tuple))
        | tuple <- targetTuples
        ]
        `shouldBe` Map.fromList
          [ (checkpointId (tupleCheckpoint tuple), checkpointValues (tupleCheckpoint tuple))
          | tuple <- sourceTuples
          ]

  describe "prune" $ do
    it "Keep the latest checkpoint and its write" $ do
      memory <- newMemorySaver testSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
          config = rootConfig (ThreadId "t1")
          latestConfig = withCheckpointId (CheckpointId "cp3") config
      putFourCheckpoints checkpointSaver config
      expectRight
        =<< saverPutWrites
          checkpointSaver
          latestConfig
          [("msg", "latest-write")]
          "task-latest"
          ""
      expectRight =<< saverPrune checkpointSaver [ThreadId "t1"] KeepLatest
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp3"]
      latest <- expectTuple =<< saverGetTuple checkpointSaver latestConfig
      maybe [] (map pendingValue) (tuplePendingWrites latest)
        `shouldBe` ["latest-write"]
      state <- readTVarIO (memoryState memory)
      Map.keys (stateWrites state)
        `shouldBe` [(ThreadId "t1", CheckpointNamespace "", CheckpointId "cp3")]

    it "keeps the snapshot ancestor of a delta chain's surviving head" $ do
      checkpointSaver <- newDeltaTestCheckpointSaver
      let config = rootConfig (ThreadId "delta")
      cp0 <-
        storeDeltaCheckpoint
          checkpointSaver
          config
          (CheckpointId "cp0")
          Nothing
          0
          (Map.singleton "messages" (DeltaSnapshot "snapshot-0"))
          (Map.singleton "messages" (VersionInt 1))
      _cp1 <-
        storeDeltaCheckpoint
          checkpointSaver
          config
          (CheckpointId "cp1")
          (Just (CheckpointId "cp0"))
          1
          Map.empty
          Map.empty
      cp2 <-
        storeDeltaCheckpoint
          checkpointSaver
          config
          (CheckpointId "cp2")
          (Just (CheckpointId "cp1"))
          2
          (Map.singleton "messages" (DeltaSnapshot "snapshot-2"))
          (Map.singleton "messages" (VersionInt 3))
      cp3 <-
        storeDeltaCheckpoint
          checkpointSaver
          config
          (CheckpointId "cp3")
          (Just (CheckpointId "cp2"))
          3
          Map.empty
          Map.empty
      expectRight
        =<< saverPutWrites
          checkpointSaver
          cp2
          [("messages", DeltaSnapshot "write-at-snapshot")]
          "task-2"
          ""
      expectRight
        =<< saverPutWrites
          checkpointSaver
          cp3
          [("messages", DeltaSnapshot "write-at-head")]
          "task-3"
          ""
      expectRight =<< saverPrune checkpointSaver [ThreadId "delta"] KeepLatest
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp3", CheckpointId "cp2"]
      saverGetTuple checkpointSaver cp0 `shouldReturn` Right Nothing
      headTuple <- expectTuple =<< saverGetTuple checkpointSaver cp3
      maybe [] (map pendingValue) (tuplePendingWrites headTuple)
        `shouldBe` [DeltaSnapshot "write-at-head"]
      history <-
        expectRight
          =<< saverDeltaHistory checkpointSaver cp3 ["messages"]
      case Map.lookup "messages" history of
        Nothing -> expectationFailure "expected a messages history"
        Just entry -> do
          deltaHistorySeed entry
            `shouldBe` Just (DeltaSnapshot "snapshot-2")
          map pendingValue (deltaHistoryWrites entry)
            `shouldBe` [DeltaSnapshot "write-at-snapshot"]

    it "keeps the whole chain when a delta channel has no snapshot" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
          deltaMetadata step =
            (testMetadata step)
              { metadataCountersSinceDeltaSnapshot = Map.singleton "messages" (0, 0)
              }
          store identifier parent step =
            expectRight
              =<< saverPut
                checkpointSaver
                (maybe config (\parentId -> withCheckpointId parentId config) parent)
                (testCheckpoint identifier step)
                (deltaMetadata step)
                (Map.singleton "messages" (VersionInt (step + 1)))
      _ <- store (CheckpointId "cp0") Nothing 0
      _ <- store (CheckpointId "cp1") (Just (CheckpointId "cp0")) 1
      _ <- store (CheckpointId "cp2") (Just (CheckpointId "cp1")) 2
      expectRight =<< saverPrune checkpointSaver [ThreadId "t1"] KeepLatest
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp2", CheckpointId "cp1", CheckpointId "cp0"]

    it "Delete strategy empties the thread" $ do
      memory <- newMemorySaver testSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
          config = rootConfig (ThreadId "t1")
      putThreeCheckpoints checkpointSaver config
      expectRight
        =<< saverPutWrites
          checkpointSaver
          (withCheckpointId (CheckpointId "cp2") config)
          [("msg", "pending-write")]
          "task-prune"
          ""
      expectRight =<< saverPrune checkpointSaver [ThreadId "t1"] DeleteAll
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing Nothing
      tuples `shouldBe` []
      saverGetTuple checkpointSaver config `shouldReturn` Right Nothing
      state <- readTVarIO (memoryState memory)
      Map.null (stateWrites state) `shouldBe` True

    it "Other threads are untouched" $ do
      checkpointSaver <- newTestCheckpointSaver
      let first = rootConfig (ThreadId "t1")
          second = rootConfig (ThreadId "t2")
      putThreeCheckpoints checkpointSaver first
      putTestCheckpoint checkpointSaver second (CheckpointId "cp0") 0
      putTestCheckpoint checkpointSaver second (CheckpointId "cp1") 1
      before <-
        expectRight
          =<< saverList checkpointSaver (Just second) Map.empty Nothing Nothing
      expectRight =<< saverPrune checkpointSaver [ThreadId "t1"] KeepLatest
      after <-
        expectRight
          =<< saverList checkpointSaver (Just second) Map.empty Nothing Nothing
      map (checkpointId . tupleCheckpoint) after
        `shouldBe` [CheckpointId "cp1", CheckpointId "cp0"]
      map (checkpointId . tupleCheckpoint) after
        `shouldBe` map (checkpointId . tupleCheckpoint) before

    it "treats an empty thread list and an unknown thread as no-ops" $ do
      checkpointSaver <- newTestCheckpointSaver
      let config = rootConfig (ThreadId "t1")
      putThreeCheckpoints checkpointSaver config
      expectRight =<< saverPrune checkpointSaver [] KeepLatest
      expectRight =<< saverPrune checkpointSaver [ThreadId "missing"] KeepLatest
      tuples <-
        expectRight
          =<< saverList checkpointSaver (Just config) Map.empty Nothing Nothing
      map (checkpointId . tupleCheckpoint) tuples
        `shouldBe` [CheckpointId "cp2", CheckpointId "cp1", CheckpointId "cp0"]

-- | Store four checkpoints at steps 0 to 3 on one thread.
putFourCheckpoints :: CheckpointSaver Text -> CheckpointConfig -> IO ()
putFourCheckpoints checkpointSaver config =
  mapM_
    (\(identifier, step) -> putTestCheckpoint checkpointSaver config identifier step)
    [ (CheckpointId "cp0", 0)
    , (CheckpointId "cp1", 1)
    , (CheckpointId "cp2", 2)
    , (CheckpointId "cp3", 3)
    ]

-- | Store three checkpoints at steps 0 to 2 on one thread.
putThreeCheckpoints :: CheckpointSaver Text -> CheckpointConfig -> IO ()
putThreeCheckpoints checkpointSaver config =
  mapM_
    (\(identifier, step) -> putTestCheckpoint checkpointSaver config identifier step)
    [ (CheckpointId "cp0", 0)
    , (CheckpointId "cp1", 1)
    , (CheckpointId "cp2", 2)
    ]

-- | A saver whose serializer accepts the checkpoint types used by the tests.
newTestCheckpointSaver :: IO (CheckpointSaver Text)
newTestCheckpointSaver = do
  saver <- newMemorySaver testSerdeConfig
  pure (memoryCheckpointSaver saver)

-- | The serializer configuration that accepts the checkpoint record, its
-- metadata and the text channel values.
testSerdeConfig :: SerdeConfig
testSerdeConfig = checkpointSerdeConfig

-- | A saver whose serializer accepts delta snapshots as channel values.
newDeltaTestCheckpointSaver :: IO (CheckpointSaver (DeltaSnapshot Text))
newDeltaTestCheckpointSaver = do
  saver <- newMemorySaver deltaTestSerdeConfig
  pure (memoryCheckpointSaver saver)

-- | The serializer configuration that accepts the checkpoint record, its
-- metadata and delta snapshot values.
deltaTestSerdeConfig :: SerdeConfig
deltaTestSerdeConfig =
  withAllowedTags
    ( Set.unions
        [ serdeTags (Proxy @(Checkpoint (DeltaSnapshot Text)))
        , serdeTags (Proxy @CheckpointMetadata)
        , serdeTags (Proxy @(PendingWrite (DeltaSnapshot Text)))
        ]
    )
    defaultSerdeConfig

-- | A saver whose serializer accepts Send values as channel values.
newSendTestCheckpointSaver :: IO (CheckpointSaver (Send Int))
newSendTestCheckpointSaver = do
  saver <- newMemorySaver sendTestSerdeConfig
  pure (memoryCheckpointSaver saver)

-- | The serializer configuration that accepts the checkpoint record, its
-- metadata and Send values.
sendTestSerdeConfig :: SerdeConfig
sendTestSerdeConfig =
  withAllowedTags
    ( Set.unions
        [ serdeTags (Proxy @(Checkpoint (Send Int)))
        , serdeTags (Proxy @CheckpointMetadata)
        , serdeTags (Proxy @(PendingWrite (Send Int)))
        , serdeTags (Proxy @(Send Int))
        ]
    )
    defaultSerdeConfig

-- | Store one delta-chain checkpoint with the given values and versions,
-- linking it to the parent identifier when there is one.
storeDeltaCheckpoint ::
  CheckpointSaver (DeltaSnapshot Text) ->
  CheckpointConfig ->
  CheckpointId ->
  Maybe CheckpointId ->
  Int ->
  Map Text (DeltaSnapshot Text) ->
  Map Text ChannelVersion ->
  IO CheckpointConfig
storeDeltaCheckpoint checkpointSaver config identifier parent step values versions =
  expectRight
    =<< saverPut
      checkpointSaver
      parentConfig
      Checkpoint
        { checkpointVersion = 1
        , checkpointId = identifier
        , checkpointTimestamp = testTime
        , checkpointValues = values
        , checkpointChannelVersions = versions
        , checkpointVersionsSeen = Map.empty
        , checkpointUpdatedChannels = Nothing
        }
      (testMetadata step)
      versions
  where
    parentConfig =
      case parent of
        Nothing -> config
        Just parentId -> withCheckpointId parentId config

-- | Store one checkpoint at a step, with a distinct channel version per step.
putTestCheckpoint ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  CheckpointId ->
  Int ->
  IO ()
putTestCheckpoint checkpointSaver config identifier step = do
  _ <- storeTestCheckpoint checkpointSaver config identifier step
  pure ()

-- | Store one checkpoint at a step and return the configuration that addresses
-- it.
storeTestCheckpoint ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  CheckpointId ->
  Int ->
  IO CheckpointConfig
storeTestCheckpoint checkpointSaver config identifier step =
  expectRight
    =<< saverPut
      checkpointSaver
      config
      (testCheckpoint identifier step)
      (testMetadata step)
      (Map.singleton "msg" (VersionInt (step + 1)))

-- | Store one checkpoint at a step with the given run identifier in its
-- metadata.
putTestCheckpointForRun ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  CheckpointId ->
  Int ->
  Text ->
  IO ()
putTestCheckpointForRun checkpointSaver config identifier step runId = do
  _ <- storeTestCheckpointForRun checkpointSaver config identifier step runId
  pure ()

-- | Store one checkpoint at a step with the given run identifier in its
-- metadata and return the configuration that addresses it.
storeTestCheckpointForRun ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  CheckpointId ->
  Int ->
  Text ->
  IO CheckpointConfig
storeTestCheckpointForRun checkpointSaver config identifier step runId =
  expectRight
    =<< saverPut
      checkpointSaver
      config
      (testCheckpoint identifier step)
      ((testMetadata step) {metadataRunId = Just runId})
      (Map.singleton "msg" (VersionInt (step + 1)))

-- | Store one checkpoint at a step with the given metadata source.
putTestCheckpointWithSource ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  CheckpointId ->
  Int ->
  CheckpointSource ->
  IO ()
putTestCheckpointWithSource checkpointSaver config identifier step source = do
  _ <-
    expectRight
      =<< saverPut
        checkpointSaver
        config
        (testCheckpoint identifier step)
        ((testMetadata step) {metadataSource = Just source})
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

-- | A type that the default serializer allowlist blocks, used to show that a
-- derived saver can read it while the original still cannot.
newtype Sample = Sample Text
  deriving stock (Eq, Show)

-- | A sample serializes as the text it wraps.
instance SerdeType Sample where
  serdeTag _ = TypeTag "LangGraph.Checkpoint.MemorySpec.Sample"
  serdeEncode (Sample text) = serdeEncode text
  serdeDecode bytes = Sample <$> serdeDecode bytes

-- | Whether a channel version is a 49-character in-memory version whose
-- 32-digit integer part is the given text and whose 16-digit fraction is
-- numeric.
isFixedWidthVersion :: Text -> ChannelVersion -> Bool
isFixedWidthVersion integerPart (VersionText text) =
  Text.length text == 49
    && Text.take 33 text == Text.justifyRight 32 '0' integerPart <> "."
    && Text.length (Text.drop 33 text) == 16
    && Text.all isDigit (Text.drop 33 text)
isFixedWidthVersion _ _ = False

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
