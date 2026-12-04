module LangGraph.Checkpoint.BaseSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import LangGraph.Checkpoint.Base
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig (..)
  , SerdeType
  , TypeTag (..)
  , TypedValue (..)
  , defaultSerdeConfig
  , dumpsTyped
  , loadsTyped
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.Types
  ( DeltaSnapshot (..)
  , Send (..)
  , errorChannel
  , interruptChannel
  , reservedChannels
  , resumeChannel
  , scheduledChannel
  , tasksChannel
  )
import Test.Hspec
  ( Expectation
  , Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  )

-- | The tests of the checkpoint record, its helpers and its serializer
-- instances.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Base" $ do
  describe "Checkpoint" $ do
    it "constructs every field and keeps the untouched fields after a record update" $ do
      let original = sampleCheckpoint
          updated =
            original
              { checkpointValues = Map.insert "msg" "goodbye" (checkpointValues original)
              }
      checkpointVersion original `shouldBe` 1
      checkpointId original `shouldBe` CheckpointId sampleCheckpointId
      checkpointTimestamp original `shouldBe` sampleTime
      checkpointValues original `shouldBe` Map.fromList [("msg", "hello")]
      checkpointChannelVersions original `shouldBe` sampleChannelVersions
      checkpointVersionsSeen original
        `shouldBe` Map.fromList [("node1", sampleChannelVersions)]
      checkpointUpdatedChannels original `shouldBe` Just ["msg"]
      updated
        `shouldBe` ( original
                       { checkpointValues = Map.fromList [("msg", "goodbye")]
                       }
                   )
      checkpointValues original `shouldBe` Map.fromList [("msg", "hello")]

    it "updates only the named field and leaves the other fields in place" $ do
      let original = sampleCheckpoint
          updated = original {checkpointUpdatedChannels = Just ["msg", "other"]}
      checkpointUpdatedChannels updated `shouldBe` Just ["msg", "other"]
      checkpointVersion updated `shouldBe` checkpointVersion original
      checkpointId updated `shouldBe` checkpointId original
      checkpointTimestamp updated `shouldBe` checkpointTimestamp original
      checkpointValues updated `shouldBe` checkpointValues original
      checkpointChannelVersions updated `shouldBe` checkpointChannelVersions original
      checkpointVersionsSeen updated `shouldBe` checkpointVersionsSeen original

  describe "CheckpointMetadata" $ do
    it "constructs every field and keeps them after a source and step update" $ do
      let original = sampleMetadata
          updated = original {metadataSource = Just SourceLoop, metadataStep = Just 0}
      metadataSource original `shouldBe` Just SourceInput
      metadataStep original `shouldBe` Just (-1)
      metadataParents original
        `shouldBe` Map.fromList [(CheckpointNamespace "parent", CheckpointId sampleCheckpointId)]
      metadataRunId original `shouldBe` Just "my_run_id"
      metadataCountersSinceDeltaSnapshot original
        `shouldBe` Map.fromList [("messages", (2, 3))]
      metadataExtra original
        `shouldBe` Map.fromList
          [ ("score", MetaInt 1)
          , ("writes", MetaMap Map.empty)
          , ("tags", MetaList [MetaText "a", MetaBool True])
          ]
      metadataSource updated `shouldBe` Just SourceLoop
      metadataStep updated `shouldBe` Just 0
      metadataParents updated `shouldBe` metadataParents original
      metadataRunId updated `shouldBe` metadataRunId original
      metadataCountersSinceDeltaSnapshot updated
        `shouldBe` metadataCountersSinceDeltaSnapshot original
      metadataExtra updated `shouldBe` metadataExtra original

  describe "CheckpointConfig and CheckpointTuple" $ do
    it "constructs the configuration, pending write and tuple around a checkpoint" $ do
      let config = sampleConfig
          write =
            PendingWrite
              { pendingTaskId = "task1"
              , pendingChannel = "msg"
              , pendingValue = "hello"
              }
          tuple =
            CheckpointTuple
              { tupleConfig = config
              , tupleCheckpoint = sampleCheckpoint
              , tupleMetadata = sampleMetadata
              , tupleParentConfig = Just config
              , tuplePendingWrites = Just [write]
              }
      configThreadId config `shouldBe` ThreadId "t1"
      configNamespace config `shouldBe` Nothing
      configCheckpoint config `shouldBe` Just (CheckpointId sampleCheckpointId)
      configMetadata config `shouldBe` Map.fromList [("run_id", MetaText "my_run_id")]
      configExtra config `shouldBe` Map.empty
      pendingTaskId write `shouldBe` "task1"
      pendingChannel write `shouldBe` "msg"
      pendingValue write `shouldBe` "hello"
      tupleConfig tuple `shouldBe` config
      tupleCheckpoint tuple `shouldBe` sampleCheckpoint
      tupleMetadata tuple `shouldBe` sampleMetadata
      tupleParentConfig tuple `shouldBe` Just config
      tuplePendingWrites tuple `shouldBe` Just [write]
      tupleParentConfig (tuple {tupleParentConfig = Nothing}) `shouldBe` Nothing

  describe "CheckpointSaver" $ do
    it "builds a small saver from the record and runs every operation" $ do
      let saver = sampleSaver
      saverGetTuple saver sampleConfig `shouldReturn` Right Nothing
      saverList saver Nothing Map.empty Nothing Nothing `shouldReturn` Right []
      saverPut saver sampleConfig sampleCheckpoint sampleMetadata sampleChannelVersions
        `shouldReturn` Right (rootConfig (ThreadId "t1"))
      saverPutWrites saver sampleConfig [("msg", "hello")] "task1" "~pull, 01"
        `shouldReturn` Right ()
      saverDeleteThread saver (ThreadId "t1") `shouldReturn` Right ()
      saverDeleteForRuns saver ["run1"] `shouldReturn` Right ()
      saverCopyThread saver (ThreadId "t1") (ThreadId "t2") `shouldReturn` Right ()
      saverPrune saver [ThreadId "t1"] KeepLatest `shouldReturn` Right ()
      saverNextVersion saver Nothing `shouldReturn` Right (VersionInt 1)
      saverDeltaHistory saver sampleConfig ["msg"] `shouldReturn` Right Map.empty
      saverSerde saver `shouldBe` defaultSerdeConfig

    it "keeps the two pruning strategies distinct" $
      KeepLatest `shouldSatisfy` (/= DeleteAll)

    it "widens the clone's allowlist and keeps the original's allowlist" $ do
      let sampleTag = TypeTag "LangGraph.Checkpoint.BaseSpec.Sample"
          clone = withAllowlist (Set.singleton sampleTag) sampleSaver
      saverSerde sampleSaver `shouldBe` defaultSerdeConfig
      serdeAllowedTags (saverSerde sampleSaver)
        `shouldSatisfy` Set.notMember sampleTag
      serdeAllowedTags (saverSerde clone)
        `shouldSatisfy` Set.member sampleTag
      serdeAllowedTags (saverSerde clone)
        `shouldBe` Set.union (Set.singleton sampleTag) (serdeAllowedTags defaultSerdeConfig)
      saverGetTuple clone sampleConfig `shouldReturn` Right Nothing
      saverGetTuple sampleSaver sampleConfig `shouldReturn` Right Nothing

  describe "Checkpoint configuration helpers" $ do
    it "builds a root configuration and gets and sets its checkpoint identifier" $ do
      let config = rootConfig (ThreadId "t1")
          named = withCheckpointId (CheckpointId sampleCheckpointId) config
      configThreadId config `shouldBe` ThreadId "t1"
      configNamespace config `shouldBe` Nothing
      configCheckpoint config `shouldBe` Nothing
      configMetadata config `shouldBe` Map.empty
      configExtra config `shouldBe` Map.empty
      checkpointNamespace config `shouldBe` CheckpointNamespace ""
      getCheckpointId config `shouldBe` Nothing
      getCheckpointId named `shouldBe` Just (CheckpointId sampleCheckpointId)
      configThreadId named `shouldBe` ThreadId "t1"
      configNamespace named `shouldBe` Nothing
      checkpointNamespace named `shouldBe` CheckpointNamespace ""
      configMetadata named `shouldBe` Map.empty
      configExtra named `shouldBe` Map.empty

  describe "getCheckpointMetadata" $ do
    it "merges run_id from the configuration and skips __super_private_key" $ do
      let config =
            (rootConfig (ThreadId "t1"))
              { configMetadata = Map.fromList [("run_id", MetaText "my_run_id")]
              , configExtra =
                  Map.fromList
                    [("__super_private_key", MetaText "super_private_value")]
              }
          metadata =
            CheckpointMetadata
              { metadataSource = Just SourceLoop
              , metadataStep = Just 1
              , metadataParents = Map.empty
              , metadataRunId = Nothing
              , metadataCountersSinceDeltaSnapshot = Map.empty
              , metadataExtra =
                  Map.fromList
                    [ ("writes", MetaMap Map.empty)
                    , ("score", MetaInt 1)
                    ]
              }
          merged = getCheckpointMetadata config metadata
      metadataSource merged `shouldBe` Just SourceLoop
      metadataStep merged `shouldBe` Just 1
      metadataRunId merged `shouldBe` Just "my_run_id"
      metadataExtra merged
        `shouldBe` Map.fromList
          [ ("writes", MetaMap Map.empty)
          , ("score", MetaInt 1)
          ]
      metadataExtra merged
        `shouldSatisfy` Map.notMember "__super_private_key"

    it "keeps source input and step -1 through the metadata merge" $ do
      let merged = getCheckpointMetadata (rootConfig (ThreadId "t1")) sampleMetadata
      metadataSource merged `shouldBe` Just SourceInput
      metadataStep merged `shouldBe` Just (-1)
      metadataRunId merged `shouldBe` Just "my_run_id"
      metadataExtra merged `shouldBe` metadataExtra sampleMetadata

    it "keeps existing keys, removes NUL from text and skips reserved keys" $ do
      let config =
            (rootConfig (ThreadId "t1"))
              { configMetadata =
                  Map.fromList
                    [ ("score", MetaInt 99)
                    , ("thread_id", MetaText "ignored")
                    , ("label", MetaText "a\0b")
                    ]
              , configExtra =
                  Map.fromList
                    [ ("extra", MetaBool True)
                    , ("label", MetaText "overridden")
                    ]
              }
          metadata =
            CheckpointMetadata
              { metadataSource = Nothing
              , metadataStep = Nothing
              , metadataParents = Map.empty
              , metadataRunId = Nothing
              , metadataCountersSinceDeltaSnapshot = Map.empty
              , metadataExtra =
                  Map.fromList
                    [ ("score", MetaInt 1)
                    , ("text", MetaText "x\0y")
                    ]
              }
          merged = getCheckpointMetadata config metadata
      Map.lookup "score" (metadataExtra merged) `shouldBe` Just (MetaInt 1)
      Map.lookup "text" (metadataExtra merged) `shouldBe` Just (MetaText "xy")
      Map.lookup "label" (metadataExtra merged) `shouldBe` Just (MetaText "ab")
      Map.lookup "extra" (metadataExtra merged) `shouldBe` Just (MetaBool True)
      Map.member "thread_id" (metadataExtra merged) `shouldBe` False

  describe "writesIdxMap" $ do
    it "maps the four special channels to -1..-4" $ do
      Map.lookup "__error__" writesIdxMap `shouldBe` Just (-1)
      Map.lookup "__scheduled__" writesIdxMap `shouldBe` Just (-2)
      Map.lookup "__interrupt__" writesIdxMap `shouldBe` Just (-3)
      Map.lookup "__resume__" writesIdxMap `shouldBe` Just (-4)
      Map.lookup "__pregel_tasks" writesIdxMap `shouldBe` Nothing
      Map.lookup "ch" writesIdxMap `shouldBe` Nothing

  describe "writesSortKey" $ do
    it "sorts a pathless write before a task write and an earlier task path first" $ do
      let pathless = writesSortKey "" "task1" 0
          early = writesSortKey "~pull, 01" "task-z" 0
          late = writesSortKey "~pull, 02" "task-a" 0
      sort [late, pathless, early] `shouldBe` [pathless, early, late]
      pathless `shouldSatisfy` (< early)
      early `shouldSatisfy` (< late)
      writesSortKey "" "task1" 0 `shouldSatisfy` (< writesSortKey "" "task2" 0)
      writesSortKey "" "task1" 0 `shouldSatisfy` (< writesSortKey "" "task1" 1)

  describe "defaultNextVersion" $ do
    it "returns 1 for no current version and increments an integer version" $ do
      defaultNextVersion Nothing `shouldBe` Right (VersionInt 1)
      defaultNextVersion (Just (VersionInt 1)) `shouldBe` Right (VersionInt 2)

    it "increments a floating-point version" $
      defaultNextVersion (Just (VersionFloat 1.5))
        `shouldBe` Right (VersionFloat 2.5)

    it "returns SaverUnsupported for a text version" $
      defaultNextVersion (Just (VersionText "x"))
        `shouldSatisfy` \case
          Left (SaverUnsupported _) -> True
          _ -> False

  describe "defaultDeltaChannelHistory" $ do
    it "walks the parent chain once for all requested channels" $ do
      visited <- newIORef []
      let thread = ThreadId "t1"
          targetId = CheckpointId "cp-target"
          firstParentId = CheckpointId "cp-parent-1"
          secondParentId = CheckpointId "cp-parent-2"
          targetConfig = withCheckpointId targetId (rootConfig thread)
          firstParentConfig = withCheckpointId firstParentId (rootConfig thread)
          secondParentConfig = withCheckpointId secondParentId (rootConfig thread)
          chain =
            Map.fromList
              [ ( Just targetId
                , chainTuple
                    targetConfig
                    targetId
                    (Just firstParentConfig)
                    Map.empty
                    [ PendingWrite "target" "a" "target-a"
                    , PendingWrite "target" "b" "target-b"
                    ]
                )
              , ( Just firstParentId
                , chainTuple
                    firstParentConfig
                    firstParentId
                    (Just secondParentConfig)
                    (Map.singleton "a" "first-seed")
                    [ PendingWrite "first" "a" "first-a"
                    , PendingWrite "first" "b" "first-b"
                    ]
                )
              , ( Just secondParentId
                , chainTuple
                    secondParentConfig
                    secondParentId
                    Nothing
                    (Map.fromList [("a", "second-seed-a"), ("b", "second-seed")])
                    [ PendingWrite "second" "a" "second-a"
                    , PendingWrite "second" "b" "second-b"
                    ]
                )
              ]
          saver =
            sampleSaver
              { saverGetTuple = \cursor -> do
                  modifyIORef' visited (configCheckpoint cursor :)
                  pure (Right (Map.lookup (configCheckpoint cursor) chain))
              }
      result <- defaultDeltaChannelHistory saver targetConfig ["a", "b"]
      reverse <$> readIORef visited
        `shouldReturn` [Just targetId, Just firstParentId, Just secondParentId]
      case result of
        Left failure -> expectationFailure ("expected histories, got " <> show failure)
        Right histories -> do
          fmap deltaHistoryWrites (Map.lookup "a" histories)
            `shouldBe` Just [PendingWrite "first" "a" "first-a"]
          fmap deltaHistorySeed (Map.lookup "a" histories)
            `shouldBe` Just (Just "first-seed")
          fmap deltaHistoryWrites (Map.lookup "b" histories)
            `shouldBe` Just
              [ PendingWrite "second" "b" "second-b"
              , PendingWrite "first" "b" "first-b"
              ]
          fmap deltaHistorySeed (Map.lookup "b" histories)
            `shouldBe` Just (Just "second-seed")

    it "returns an empty map without reading a tuple when no channel is requested" $ do
      calls <- newIORef (0 :: Int)
      let saver =
            sampleSaver
              { saverGetTuple = \_ -> modifyIORef' calls (+ 1) >> pure (Right Nothing)
              }
      defaultDeltaChannelHistory saver sampleConfig []
        `shouldReturn` Right Map.empty
      readIORef calls `shouldReturn` 0

  describe "DeltaChannelHistory" $ do
    it "constructs the writes and the optional seed and updates the seed" $ do
      let write :: PendingWrite Text
          write =
            PendingWrite
              { pendingTaskId = "task1"
              , pendingChannel = "msg"
              , pendingValue = "hello"
              }
          history :: DeltaChannelHistory Text
          history =
            DeltaChannelHistory
              { deltaHistoryWrites = [write]
              , deltaHistorySeed = Just "seed"
              }
          seedless = history {deltaHistorySeed = Nothing}
      deltaHistoryWrites history `shouldBe` [write]
      deltaHistorySeed history `shouldBe` Just "seed"
      deltaHistoryWrites seedless `shouldBe` [write]
      deltaHistorySeed seedless `shouldBe` Nothing

  describe "SerdeType instances" $ do
    it "round-trips a checkpoint at the same type" $
      roundTripThroughSerde sampleCheckpoint

    it "round-trips checkpoint metadata at the same type" $
      roundTripThroughSerde sampleMetadata

    it "round-trips every metadata value constructor at the same type" $
      mapM_
        roundTripThroughSerde
        [ MetaText "a\0b"
        , MetaInt 1
        , MetaBool True
        , MetaDouble 1.5
        , MetaMap (Map.fromList [("nested", MetaText "value")])
        , MetaList [MetaInt 1, MetaText "two"]
        ]

    it "round-trips every channel version constructor at the same type" $
      mapM_
        roundTripThroughSerde
        [ VersionInt 1
        , VersionFloat 1.5
        , VersionText "v1"
        ]

    it "round-trips a pending write at the same type" $
      roundTripThroughSerde
        PendingWrite
          { pendingTaskId = "task1"
          , pendingChannel = "msg"
          , pendingValue = "hello" :: Text
          }

    it "round-trips a delta snapshot at the same type" $
      roundTripThroughSerde (DeltaSnapshot (3 :: Int))

    it "round-trips a send value at the same type" $
      roundTripThroughSerde (Send "agent" (42 :: Int))

  describe "Delta channel values" $ do
    it "round-trips DeltaSnapshot 3 through the serializer at the same type" $ do
      let typed = dumpsTyped (DeltaSnapshot (3 :: Int))
      typedTag typed
        `shouldBe` TypeTag "LangGraph.Checkpoint.Serde.Types.DeltaSnapshot"
      loadsTyped defaultSerdeConfig typed
        `shouldBe` Right (DeltaSnapshot (3 :: Int))

    it "round-trips Send \"agent\" 42 through the serializer" $ do
      let typed = dumpsTyped (Send "agent" (42 :: Int))
      typedTag typed
        `shouldBe` TypeTag "LangGraph.Checkpoint.Serde.Types.Send"
      loadsTyped defaultSerdeConfig typed
        `shouldBe` Right (Send "agent" (42 :: Int))

    it "exposes the five reserved channel names" $ do
      reservedChannels
        `shouldBe`
          [ "__error__"
          , "__scheduled__"
          , "__interrupt__"
          , "__resume__"
          , "__pregel_tasks"
          ]
      errorChannel `shouldBe` "__error__"
      scheduledChannel `shouldBe` "__scheduled__"
      interruptChannel `shouldBe` "__interrupt__"
      resumeChannel `shouldBe` "__resume__"
      tasksChannel `shouldBe` "__pregel_tasks"

  describe "CheckpointSource and ChannelVersion" $ do
    it "keeps the four sources distinct and orders channel versions" $ do
      SourceInput `shouldSatisfy` (/= SourceLoop)
      SourceLoop `shouldSatisfy` (/= SourceUpdate)
      SourceUpdate `shouldSatisfy` (/= SourceFork)
      VersionInt 1 `shouldSatisfy` (< VersionInt 2)
      VersionFloat 1.5 `shouldSatisfy` (< VersionFloat 2.5)
      VersionText "a" `shouldSatisfy` (< VersionText "b")

-- | Write a value and read it back at the same type, widening the serializer
-- allowlist to the value's tag.
roundTripThroughSerde :: (Eq a, Show a, SerdeType a) => a -> Expectation
roundTripThroughSerde value =
  let typed = dumpsTyped value
      config = withAllowedTags (Set.singleton (typedTag typed)) defaultSerdeConfig
   in loadsTyped config typed `shouldBe` Right value

-- | A checkpoint with every field set, used by the record tests.
sampleCheckpoint :: Checkpoint Text
sampleCheckpoint =
  Checkpoint
    { checkpointVersion = 1
    , checkpointId = CheckpointId sampleCheckpointId
    , checkpointTimestamp = sampleTime
    , checkpointValues = Map.fromList [("msg", "hello")]
    , checkpointChannelVersions = sampleChannelVersions
    , checkpointVersionsSeen = Map.fromList [("node1", sampleChannelVersions)]
    , checkpointUpdatedChannels = Just ["msg"]
    }

-- | The identifier of the sample checkpoint.
sampleCheckpointId :: Text
sampleCheckpointId = "00000000-0000-6000-8000-000000000000"

-- | The timestamp of the sample checkpoint.
sampleTime :: UTCTime
sampleTime = UTCTime (fromGregorian 2024 1 2) 3

-- | The channel versions of the sample checkpoint.
sampleChannelVersions :: ChannelVersions
sampleChannelVersions = Map.fromList [("msg", VersionInt 1)]

-- | Metadata with every field set, used by the metadata tests.
sampleMetadata :: CheckpointMetadata
sampleMetadata =
  CheckpointMetadata
    { metadataSource = Just SourceInput
    , metadataStep = Just (-1)
    , metadataParents =
        Map.fromList [(CheckpointNamespace "parent", CheckpointId sampleCheckpointId)]
    , metadataRunId = Just "my_run_id"
    , metadataCountersSinceDeltaSnapshot = Map.fromList [("messages", (2, 3))]
    , metadataExtra =
        Map.fromList
          [ ("score", MetaInt 1)
          , ("writes", MetaMap Map.empty)
          , ("tags", MetaList [MetaText "a", MetaBool True])
          ]
    }

-- | A configuration with every field set, used by the tuple tests.
sampleConfig :: CheckpointConfig
sampleConfig =
  CheckpointConfig
    { configThreadId = ThreadId "t1"
    , configNamespace = Nothing
    , configCheckpoint = Just (CheckpointId sampleCheckpointId)
    , configMetadata = Map.fromList [("run_id", MetaText "my_run_id")]
    , configExtra = Map.empty
    }

-- | A tuple for the default delta-history walk: the configuration, identifier,
-- parent, channel values and pending writes around an otherwise empty
-- checkpoint.
chainTuple ::
  CheckpointConfig ->
  CheckpointId ->
  Maybe CheckpointConfig ->
  Map.Map Text Text ->
  [PendingWrite Text] ->
  CheckpointTuple Text
chainTuple config identifier parent values writes =
  CheckpointTuple
    { tupleConfig = config
    , tupleCheckpoint =
        Checkpoint
          { checkpointVersion = 1
          , checkpointId = identifier
          , checkpointTimestamp = sampleTime
          , checkpointValues = values
          , checkpointChannelVersions = Map.empty
          , checkpointVersionsSeen = Map.empty
          , checkpointUpdatedChannels = Nothing
          }
    , tupleMetadata = sampleMetadata
    , tupleParentConfig = parent
    , tuplePendingWrites = Just writes
    }

-- | A small saver built from the record, proving that a caller can implement
-- the interface by filling every field.
sampleSaver :: CheckpointSaver Text
sampleSaver =
  CheckpointSaver
    { saverSerde = defaultSerdeConfig
    , saverWithAllowlist = \extraTags ->
        sampleSaver {saverSerde = withAllowedTags extraTags (saverSerde sampleSaver)}
    , saverGetTuple = \_ -> pure (Right Nothing)
    , saverList = \_ _ _ _ -> pure (Right [])
    , saverPut = \_ _ _ _ -> pure (Right (rootConfig (ThreadId "t1")))
    , saverPutWrites = \_ _ _ _ -> pure (Right ())
    , saverDeleteThread = \_ -> pure (Right ())
    , saverDeleteForRuns = \_ -> pure (Right ())
    , saverCopyThread = \_ _ -> pure (Right ())
    , saverPrune = \_ _ -> pure (Right ())
    , saverNextVersion = \_ -> pure (Right (VersionInt 1))
    , saverDeltaHistory = \_ _ -> pure (Right Map.empty)
    }
