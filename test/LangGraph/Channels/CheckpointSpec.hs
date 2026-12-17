{-# LANGUAGE LambdaCase #-}
module LangGraph.Channels.CheckpointSpec (spec) where

import Data.Text (Text)
import Data.Aeson (toJSON)
import Data.UUID (fromString)
import Data.Maybe (isJust)
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef)
import LangGraph.Channels.BinaryOperatorAggregate (newBinaryOperatorAggregate)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import LangGraph.Channels.Base
  ( Channel
  , channelAvailable
  , channelRead
  , channelRestore
  , channelStored
  , channelUpdate
  )
import LangGraph.Channels.Checkpoint
  ( bumpAdvancedKey
  , bumpReadKey
  , markBumpsSeen
  , versionsSeenWithoutBumps
  , typedValueTag
  , emptyCheckpoint
  , copyCheckpoint
  , checkpointSuperseded
  , exitDeltaTaskId
  , exitDeltaLateTaskId
  , ChannelEntry (..)
  , CreateCheckpointOptions (..)
  , createCheckpoint
  , deltaMaxSuperstepsSinceSnapshot
  , deltaChannelsToSnapshot
  , deltaChannelsWithPendingWrites
  , deltaChannelsOverwritten
  , createCheckpointPlanForUpdateStateApi
  , fetchDeltaHistories
  , replayFromHistory
  , ChannelRestoreSpec (..)
  , SomeChannel (..)
  , channelsFromCheckpoint
  )
import LangGraph.Channels.Declare
  ( StateSpec
  , assembleState
  , availableNames
  , checkpointMap
  , mkField
  , mkStateSpec
  , restoreChans
  )
import LangGraph.Channels.Delta (newDeltaChannel, deltaFrequency)
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Channels.Topic (Topic, newTopic)
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointId (..)
  , CheckpointNamespace (..)
  , CheckpointSource (..)
  , CheckpointMetadata (..)
  , CheckpointSaver (..)
  , CheckpointTuple (..)
  , ChannelVersion (..)
  , DeltaChannelHistory (..)
  , PendingWrite (..)
  , SaverError (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  , withCheckpointId
  )
import LangGraph.Checkpoint.Memory
  ( memoryCheckpointSaver
  , newMemorySaver
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError (..)
  , SerdeType (..)
  , TypeTag (..)
  , TypedValue (..)
  , defaultSerdeConfig
  , dumpsTyped
  , loadsTyped
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types (DeltaSnapshot (..))
import LangGraph.Errors (LangGraphError (ChannelRestoreFailed, DeltaHistoryMissing))
import qualified LangGraph.Types as Types
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

-- | The reducer that appends the writes of a step to the current value.
appendReducer :: [Text] -> [[Text]] -> [Text]
appendReducer acc batch = acc ++ concat batch

-- | Decode a replayed write of text: a leading @!@ marks an overwrite.
decodeWrite :: Monad m => Text -> m (Types.ChannelUpdate [Text])
decodeWrite write = pure $ case Text.stripPrefix "!" write of
  Just rest -> Types.ChannelUpdateOverwrite [rest]
  Nothing -> Types.ChannelUpdateValue [write]

-- | The stored form of a channel, already encoded, or absent.
storedOf :: Channel c => c -> Maybe TypedValue
storedOf channel = fmap dumpsTyped (channelStored channel)

-- | The tests of the @TypedValue@ serializer declared by the checkpoint
-- module.
spec :: Spec
spec = describe "LangGraph.Channels.Checkpoint" $ do
  describe "a TypedValue" $ do
    it "survives dumpsTyped then loadsTyped with the same tag and payload" $ do
      let value = TypedValue (TypeTag "int") (serdeEncode (42 :: Int))
          config = withAllowedTags (Set.singleton typedValueTag) defaultSerdeConfig
          typed = dumpsTyped value
      typedTag typed `shouldBe` typedValueTag
      (loadsTyped config typed :: Either SerdeError TypedValue) `shouldBe` Right value
  describe "an empty checkpoint" $ do
    it "has format version 4, empty maps and a copy that equals the original" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let copy = copyCheckpoint checkpoint
      checkpointVersion checkpoint `shouldBe` 4
      checkpointValues checkpoint `shouldBe` Map.empty
      checkpointChannelVersions checkpoint `shouldBe` Map.empty
      checkpointVersionsSeen checkpoint `shouldBe` Map.empty
      copy `shouldBe` checkpoint
  describe "snapshot bumps" $ do
    it "a bump is seen by the nodes that read the old version" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let checkpoint' = checkpoint
            { checkpointChannelVersions = Map.singleton "items" (VersionInt 3)
            , checkpointVersionsSeen = Map.singleton "writer" (Map.singleton "items" (VersionInt 3))
            }
          bumped =
            markBumpsSeen
              checkpoint'
              (Map.singleton "items" (VersionInt 4))
              (Map.singleton "items" (Set.singleton "writer"))
      checkpointVersionsSeen bumped
        `shouldBe`
          Map.singleton "writer"
            (Map.fromList
               [ ("items", VersionInt 4)
               , (bumpReadKey "items", VersionInt 3)
               , (bumpAdvancedKey "items", VersionInt 4)
               ])
      versionsSeenWithoutBumps bumped
        `shouldBe` Map.singleton "writer" (Map.singleton "items" (VersionInt 3))
    it "a bump from no version reaches the subscribers that never ran" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let bumped =
            markBumpsSeen
              checkpoint
              (Map.singleton "items" (VersionInt 1))
              (Map.singleton "items" (Set.singleton "reader"))
      checkpointVersionsSeen bumped
        `shouldBe`
          Map.singleton "reader"
            (Map.fromList [("items", VersionInt 1), (bumpAdvancedKey "items", VersionInt 1)])
      versionsSeenWithoutBumps bumped `shouldBe` Map.empty
    it "a node that read two bumped channels gets each version it really read" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let checkpoint' = checkpoint
            { checkpointChannelVersions = Map.fromList [("a", VersionInt 3), ("b", VersionInt 5)]
            , checkpointVersionsSeen = Map.singleton "writer" (Map.fromList [("a", VersionInt 3), ("b", VersionInt 5)])
            }
          bumped =
            markBumpsSeen
              checkpoint'
              (Map.fromList [("a", VersionInt 4), ("b", VersionInt 6)])
              (Map.fromList [("a", Set.singleton "writer"), ("b", Set.singleton "writer")])
      checkpointVersionsSeen bumped
        `shouldBe`
          Map.singleton "writer"
            (Map.fromList
               [ ("a", VersionInt 4)
               , ("b", VersionInt 6)
               , (bumpReadKey "a", VersionInt 3)
               , (bumpReadKey "b", VersionInt 5)
               , (bumpAdvancedKey "a", VersionInt 4)
               , (bumpAdvancedKey "b", VersionInt 6)
               ])
      versionsSeenWithoutBumps bumped
        `shouldBe` Map.singleton "writer" (Map.fromList [("a", VersionInt 3), ("b", VersionInt 5)])
    it "a node that read one bumped channel and never ran the other drops the latter" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let checkpoint' = checkpoint
            { checkpointChannelVersions = Map.fromList [("a", VersionInt 3), ("b", VersionInt 5)]
            , checkpointVersionsSeen = Map.singleton "writer" (Map.singleton "a" (VersionInt 3))
            }
          bumped =
            markBumpsSeen
              checkpoint'
              (Map.fromList [("a", VersionInt 4), ("b", VersionInt 6)])
              (Map.fromList [("a", Set.singleton "writer"), ("b", Set.singleton "writer")])
      checkpointVersionsSeen bumped
        `shouldBe`
          Map.singleton "writer"
            (Map.fromList
               [ ("a", VersionInt 4)
               , ("b", VersionInt 6)
               , (bumpReadKey "a", VersionInt 3)
               , (bumpAdvancedKey "a", VersionInt 4)
               , (bumpAdvancedKey "b", VersionInt 6)
               ])
      versionsSeenWithoutBumps bumped
        `shouldBe` Map.singleton "writer" (Map.singleton "a" (VersionInt 3))
  describe "a checkpoint built from channels" $ do
    it "channels become checkpoint values and a delta snapshot" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let
        checkpoint' = checkpoint
            { checkpointChannelVersions =
                Map.fromList
                  [ ("count", VersionInt 1)
                  , ("items", VersionInt 3)
                  ]
            , checkpointVersionsSeen =
                Map.singleton "node" (Map.singleton "count" (VersionInt 1))
            }
        countChannel =
          case channelUpdate (newLastValue "count") [Types.ChannelUpdateValue (5 :: Int)] of
            Right (channel, _) -> channel
            Left failure -> error ("unexpected update error: " ++ show failure)
        itemsChannel =
          case channelUpdate (newDeltaChannel appendReducer [])
               [ Types.ChannelUpdateValue ["a"]
               , Types.ChannelUpdateValue ["b"]
               ] of
            Right (channel, _) -> channel
            Left failure -> error ("unexpected update error: " ++ show failure)
        countEntry = ChannelEntry
          { entryName = "count"
          , entryAvailable = channelAvailable countChannel
          , entrySnapshotFreq = Nothing
          , entryStored = storedOf countChannel
          , entrySnapshot = Nothing
          , entryIsOverwrite = \_ -> False
          }
        itemsEntry = ChannelEntry
          { entryName = "items"
          , entryAvailable = channelAvailable itemsChannel
          , entrySnapshotFreq = Just (deltaFrequency itemsChannel)
          , entryStored = storedOf itemsChannel
          , entrySnapshot =
              case channelRead itemsChannel of
                Right value -> Just (dumpsTyped (DeltaSnapshot value))
                Left failure -> error ("unexpected read error: " ++ show failure)
          , entryIsOverwrite = \_ -> False
          }
        options = CreateCheckpointOptions
          { createId = Nothing
          , createUpdatedChannels = Just (Set.fromList ["items", "count"])
          , createNextVersion = \case
              Just (VersionInt number) -> VersionInt (number + 1)
              _ -> VersionInt 1
          , createSnapshotSet = Set.singleton "items"
          , createStoredVersions = Just (Map.singleton "items" (VersionInt 3))
          , createTriggers = Map.empty
          }
      built <- createCheckpoint
        checkpoint'
        (Map.fromList [("count", countEntry), ("items", itemsEntry)])
        2
        options
      checkpointVersion built `shouldBe` 4
      Map.lookup "count" (checkpointValues built)
        `shouldBe` Just (dumpsTyped (5 :: Int))
      Map.lookup "items" (checkpointValues built)
        `shouldBe` Just (dumpsTyped (DeltaSnapshot (["a", "b"] :: [Text])))
      checkpointChannelVersions built
        `shouldBe` Map.fromList [("count", VersionInt 1), ("items", VersionInt 4)]
      checkpointVersionsSeen built
        `shouldBe` Map.singleton "node" (Map.singleton "count" (VersionInt 1))
      checkpointUpdatedChannels built `shouldBe` Just ["count", "items"]
      Text.splitOn "-" (unCheckpointId (checkpointId built)) !! 3 `shouldBe` "8002"
  describe "the exit-mode task identifiers" $ do
    let
      reference = CheckpointId "0f0e0d0c-0b0a-0908-0706-050403020100"
      otherTask = CheckpointId "11111111-2222-3333-4444-555555555555"
      groups value = Text.splitOn "-" (unCheckpointId value)
    it "keeps groups 2 to 5 and embeds the step in the first group" $ do
      let exit = exitDeltaTaskId 1 reference
          late = exitDeltaLateTaskId 1 reference
      groups exit
        `shouldBe` ["00000001", "0b0a", "0908", "0706", "050403020100"]
      groups late
        `shouldBe` ["ffffffff", "0000", "0001", "0706", "050403020100"]
      fromString (Text.unpack (unCheckpointId exit)) `shouldSatisfy` isJust
      fromString (Text.unpack (unCheckpointId late)) `shouldSatisfy` isJust
      exit `shouldSatisfy` (< exitDeltaTaskId 2 reference)
      late `shouldSatisfy` (< exitDeltaLateTaskId 2 reference)
      exit `shouldSatisfy` (< reference)
      late `shouldSatisfy` (> reference)
    it "gives two tasks of one step different identifiers" $ do
      exitDeltaTaskId 1 reference `shouldSatisfy` (/= exitDeltaTaskId 1 otherTask)
      exitDeltaLateTaskId 1 reference `shouldSatisfy` (/= exitDeltaLateTaskId 1 otherTask)
      groups (exitDeltaTaskId 1 otherTask) !! 1 `shouldBe` "2222"
    it "never returns the null task identifier" $ do
      let nullTask = CheckpointId "00000000-0000-0000-0000-000000000000"
      groups (exitDeltaTaskId 0 nullTask)
        `shouldBe` ["00000000", "0000", "0000", "0000", "000000000001"]
    it "splits a late step of 65536 or more into two 16-bit groups" $ do
      let late = exitDeltaLateTaskId 65536 reference
      groups late
        `shouldBe` ["ffffffff", "0001", "0000", "0706", "050403020100"]
      exitDeltaLateTaskId 65535 reference `shouldSatisfy` (< late)
      late `shouldSatisfy` (< exitDeltaLateTaskId 65537 reference)
      fromString (Text.unpack (unCheckpointId late)) `shouldSatisfy` isJust
  describe "delta snapshot cadence" $ do
    it "snapshots when the update counter reaches the frequency" $ do
      let
        itemsEntry = ChannelEntry
          { entryName = "items"
          , entryAvailable = True
          , entrySnapshotFreq = Just 1000
          , entryStored = Nothing
          , entrySnapshot = Nothing
          , entryIsOverwrite = \_ -> False
          }
        channels = Map.singleton "items" itemsEntry
        versions = Map.singleton "items" (VersionInt 1)
      deltaChannelsToSnapshot channels (Map.singleton "items" (999, 3)) versions
        `shouldBe` Set.empty
      deltaChannelsToSnapshot channels (Map.singleton "items" (1000, 3)) versions
        `shouldBe` Set.singleton "items"
    it "snapshots when the superstep counter reaches the 5000 bound" $ do
      let
        itemsEntry = ChannelEntry
          { entryName = "items"
          , entryAvailable = True
          , entrySnapshotFreq = Just 10000
          , entryStored = Nothing
          , entrySnapshot = Nothing
          , entryIsOverwrite = \_ -> False
          }
        channels = Map.singleton "items" itemsEntry
        versions = Map.singleton "items" (VersionInt 1)
      deltaMaxSuperstepsSinceSnapshot `shouldBe` 5000
      deltaChannelsToSnapshot channels (Map.singleton "items" (0, 4999)) versions
        `shouldBe` Set.empty
      deltaChannelsToSnapshot channels (Map.singleton "items" (0, 5000)) versions
        `shouldBe` Set.singleton "items"
    it "a never-written channel never snapshots" $ do
      let
        itemsEntry = ChannelEntry
          { entryName = "items"
          , entryAvailable = True
          , entrySnapshotFreq = Just 1000
          , entryStored = Nothing
          , entrySnapshot = Nothing
          , entryIsOverwrite = \_ -> False
          }
        channels = Map.singleton "items" itemsEntry
        versions = Map.empty
      deltaChannelsToSnapshot channels (Map.singleton "items" (0, 5000)) versions
        `shouldBe` Set.empty
    it "a pending write forces a snapshot of its delta channel" $ do
      let
        itemsEntry = ChannelEntry
          { entryName = "items"
          , entryAvailable = True
          , entrySnapshotFreq = Just 100
          , entryStored = Nothing
          , entrySnapshot = Nothing
          , entryIsOverwrite = \_ -> False
          }
        countEntry = ChannelEntry
          { entryName = "count"
          , entryAvailable = True
          , entrySnapshotFreq = Nothing
          , entryStored = Nothing
          , entrySnapshot = Nothing
          , entryIsOverwrite = \_ -> False
          }
        channels = Map.fromList [("items", itemsEntry), ("count", countEntry)]
        pending =
          [ PendingWrite
              { pendingTaskId = "task1"
              , pendingChannel = "items"
              , pendingValue = (["a"] :: [Text])
              }
          , PendingWrite
              { pendingTaskId = "task2"
              , pendingChannel = "count"
              , pendingValue = (["c"] :: [Text])
              }
          ]
      deltaChannelsWithPendingWrites channels pending `shouldBe` Set.singleton "items"
    it "an overwrite snapshot resets the channel counters to (0, 0)" $ do
      let
        overwriteValue = Types.Overwrite { Types.overwriteValue = toJSON (["b"] :: [Text]) }
        overwriteTyped = dumpsTyped overwriteValue
        overwriteTag = typedTag overwriteTyped
        itemsEntry = ChannelEntry
          { entryName = "items"
          , entryAvailable = True
          , entrySnapshotFreq = Just 1000
          , entryStored = Nothing
          , entrySnapshot = Just (dumpsTyped (DeltaSnapshot (["b"] :: [Text])))
          , entryIsOverwrite = \v -> typedTag v == overwriteTag
          }
        otherEntry = ChannelEntry
          { entryName = "other"
          , entryAvailable = True
          , entrySnapshotFreq = Just 1000
          , entryStored = Nothing
          , entrySnapshot = Nothing
          , entryIsOverwrite = \_ -> False
          }
        channels = Map.fromList [("items", itemsEntry), ("other", otherEntry)]
        versions = Map.fromList [("items", VersionInt 1), ("other", VersionInt 1)]
        parents = Map.empty :: Map.Map CheckpointNamespace CheckpointId
        overwritten = deltaChannelsOverwritten channels [("items", overwriteTyped)]
        savedMetadata = CheckpointMetadata
          { metadataSource = Just SourceUpdate
          , metadataStep = Just 0
          , metadataParents = parents
          , metadataRunId = Nothing
          , metadataCountersSinceDeltaSnapshot =
              Map.fromList [("items", (3, 2)), ("other", (1, 1))]
          , metadataExtra = Map.empty
          }
        (toSnapshot, metadata) = createCheckpointPlanForUpdateStateApi
          channels
          (Set.singleton "items")
          SourceUpdate
          1
          parents
          savedMetadata
          False
          overwritten
          versions
      overwritten `shouldBe` Set.singleton "items"
      toSnapshot `shouldBe` Set.singleton "items"
      metadataCountersSinceDeltaSnapshot metadata `shouldBe` Map.singleton "other" (1, 2)
      metadataSource metadata `shouldBe` Just SourceUpdate
      metadataStep metadata `shouldBe` Just 1
  describe "replaying a delta history" $ do
    it "replays a delta channel from the seed and writes with one saver call" $ do
      memory <- newMemorySaver checkpointSerdeConfig
      calls <- newIORef (0 :: Int)
      let history =
            DeltaChannelHistory
              { deltaHistoryWrites =
                  [ PendingWrite "t0" "items" "a"
                  , PendingWrite "t1" "items" "b"
                  ]
              , deltaHistorySeed = Just "seed"
              }
          base :: CheckpointSaver Text
          base = memoryCheckpointSaver memory
          saver =
            base
              { saverDeltaHistory = \_ names -> do
                  modifyIORef' calls (+ 1)
                  pure (Right (Map.fromList [(n, history) | n <- names]))
              }
      fetched <- fetchDeltaHistories saver (rootConfig (ThreadId "t1")) ["items"]
      count <- readIORef calls
      count `shouldBe` 1
      case fetched of
        Left failure -> expectationFailure (show failure)
        Right histories ->
          case Map.lookup "items" histories of
            Nothing -> expectationFailure "no history for items"
            Just found ->
              case replayFromHistory
                     (\seed -> Right (Left [seed]))
                     (\write -> Right (Types.ChannelUpdateValue [write]))
                     (newDeltaChannel appendReducer [])
                     found of
                Left failure -> expectationFailure (show failure)
                Right restored ->
                  channelRead restored `shouldBe` Right ["seed", "a", "b"]
    it "makes no saver call when no channel needs a history" $ do
      calls <- newIORef (0 :: Int)
      memory <- newMemorySaver checkpointSerdeConfig
      let base :: CheckpointSaver Text
          base = memoryCheckpointSaver memory
          saver =
            base
              { saverDeltaHistory = \_ _ -> do
                  modifyIORef' calls (+ 1)
                  pure (Right Map.empty)
              }
      _ <- fetchDeltaHistories saver (rootConfig (ThreadId "t1")) []
      readIORef calls >>= (`shouldBe` 0)
    it "replays an aggregate one write at a time" $ do
      let aggregate = newBinaryOperatorAggregate (++) (Just ([] :: [Text]))
          history =
            DeltaChannelHistory
              { deltaHistoryWrites =
                  [PendingWrite "t0" "log" "!b", PendingWrite "t1" "log" "c"]
              , deltaHistorySeed = Nothing
              }
          batched =
            channelUpdate
              aggregate
              [Types.ChannelUpdateOverwrite ["b"], Types.ChannelUpdateValue ["c"]]
      fmap (channelRead . fst) batched `shouldBe` Right (Right ["b"])
      case replayFromHistory (Right . pure) decodeWrite aggregate history of
        Left failure -> expectationFailure (show failure)
        Right restored -> channelRead restored `shouldBe` Right ["b", "c"]
    it "replays two overwrites that a batched update rejects" $ do
      let aggregate = newBinaryOperatorAggregate (++) (Just ([] :: [Text]))
          history =
            DeltaChannelHistory
              { deltaHistoryWrites =
                  [PendingWrite "t" "log" "!a", PendingWrite "t" "log" "!b"]
              , deltaHistorySeed = Nothing
              }
      channelUpdate
        aggregate
        [Types.ChannelUpdateOverwrite ["a"], Types.ChannelUpdateOverwrite ["b"]]
        `shouldSatisfy` isLeft
      case replayFromHistory (Right . pure) decodeWrite aggregate history of
        Left failure -> expectationFailure (show failure)
        Right restored -> channelRead restored `shouldBe` Right ["b"]

  describe "restoring channels from a checkpoint" $ do
    it "restores present values directly and absent channels from the empty form" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let checkpoint' =
            checkpoint
              { checkpointValues = Map.singleton "count" (dumpsTyped (5 :: Int))
              , checkpointChannelVersions = Map.singleton "count" (VersionInt 1)
              }
          countSpec = ChannelRestoreSpec
            { restoreName = "count"
            , restoreChannel = newLastValue "count" :: LastValue Int
            , restoreNeedsHistory = False
            , restoreDecodeStored = \value -> case loadsTyped defaultSerdeConfig value of
                Right stored -> Right stored
                Left failure -> Left (ChannelRestoreFailed "count" failure)
            , restoreDecodeWrite =
                \_ -> Left (ChannelRestoreFailed "count" (SerdeConfigError "no history to replay"))
            }
          itemsSpec = ChannelRestoreSpec
            { restoreName = "items"
            , restoreChannel = newDeltaChannel appendReducer []
            , restoreNeedsHistory = True
            , restoreDecodeStored =
                \_ -> Left (ChannelRestoreFailed "items" (SerdeConfigError "no stored value to decode"))
            , restoreDecodeWrite =
                \_ -> Left (ChannelRestoreFailed "items" (SerdeConfigError "no history to replay"))
            }
          channels = [SomeChannel countSpec, SomeChannel itemsSpec]
      restored <- channelsFromCheckpoint channels checkpoint' Nothing Nothing
      case restored of
        Left failure -> expectationFailure (show failure)
        Right restoredChannels -> do
          -- items has no version, so it is not selected for a history and the
          -- restore succeeds without a saver
          length restoredChannels `shouldBe` 2
          -- the checkpoint holds the stored value of count and nothing for items
          Map.lookup "count" (checkpointValues checkpoint')
            `shouldBe` Just (dumpsTyped (5 :: Int))
          Map.lookup "items" (checkpointValues checkpoint') `shouldBe` Nothing
          -- count is restored directly from its stored value, so it reads 5
          channelRead (channelRestore (newLastValue "count" :: LastValue Int) (Just (5 :: Int)))
            `shouldBe` Right (5 :: Int)
          -- items has no stored value, so it is restored from the absent form
          channelRead (channelRestore (newDeltaChannel appendReducer []) Nothing)
            `shouldBe` Right ([] :: [Text])
    it "fails to restore a delta channel history without a saver or config" $ do
      memory <- newMemorySaver checkpointSerdeConfig
      checkpoint <- emptyCheckpoint :: IO (Checkpoint Text)
      let checkpoint' =
            checkpoint
              { checkpointChannelVersions = Map.singleton "items" (VersionInt 1)
              }
          channelSpec = ChannelRestoreSpec
            { restoreName = "items"
            , restoreChannel = newDeltaChannel appendReducer []
            , restoreNeedsHistory = True
            , restoreDecodeStored = \seed -> Right (Left [seed])
            , restoreDecodeWrite = \write -> Right (Types.ChannelUpdateValue [write])
            }
          channels = [SomeChannel channelSpec]
          saver :: CheckpointSaver Text
          saver = memoryCheckpointSaver memory
          config = rootConfig (ThreadId "t1")
      withoutSaver <- channelsFromCheckpoint channels checkpoint' Nothing (Just config)
      case withoutSaver of
        Left (DeltaHistoryMissing names) -> names `shouldBe` ["items"]
        Left failure -> expectationFailure (show failure)
        Right _ -> expectationFailure "expected a restore failure"
      withoutConfig <- channelsFromCheckpoint channels checkpoint' (Just saver) Nothing
      case withoutConfig of
        Left (DeltaHistoryMissing names) -> names `shouldBe` ["items"]
        Left failure -> expectationFailure (show failure)
        Right _ -> expectationFailure "expected a restore failure"
    it "restoring the channels of a built checkpoint is the inverse of the build" $ do
      let
        messagesChannel =
          case channelUpdate (newTopic :: Topic Text) [["hi"]] of
            Right (channel, _) -> channel
            Left failure -> error ("unexpected update error: " ++ show failure)
        stepChannel =
          case channelUpdate (newLastValue "step") [Types.ChannelUpdateValue (1 :: Int)] of
            Right (channel, _) -> channel
            Left failure -> error ("unexpected update error: " ++ show failure)
        messagesEntry = ChannelEntry
          { entryName = "messages"
          , entryAvailable = channelAvailable messagesChannel
          , entrySnapshotFreq = Nothing
          , entryStored = storedOf messagesChannel
          , entrySnapshot = Nothing
          , entryIsOverwrite = \_ -> False
          }
        stepEntry = ChannelEntry
          { entryName = "step"
          , entryAvailable = channelAvailable stepChannel
          , entrySnapshotFreq = Nothing
          , entryStored = storedOf stepChannel
          , entrySnapshot = Nothing
          , entryIsOverwrite = \_ -> False
          }
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let checkpoint' =
            checkpoint
              { checkpointChannelVersions =
                  Map.fromList
                    [ ("messages", VersionInt 1)
                    , ("step", VersionInt 1)
                    ]
            }
          options = CreateCheckpointOptions
            { createId = Nothing
            , createUpdatedChannels = Just (Set.fromList ["messages", "step"])
            , createNextVersion = \case
                Just (VersionInt number) -> VersionInt (number + 1)
                _ -> VersionInt 1
            , createSnapshotSet = Set.empty
            , createStoredVersions = Nothing
            , createTriggers = Map.empty
            }
      built <- createCheckpoint
        checkpoint'
        (Map.fromList [("messages", messagesEntry), ("step", stepEntry)])
        1
        options
      Map.lookup "messages" (checkpointValues built)
        `shouldBe` Just (dumpsTyped (["hi"] :: [Text]))
      Map.lookup "step" (checkpointValues built)
        `shouldBe` Just (dumpsTyped (1 :: Int))
      checkpointChannelVersions built
        `shouldBe` Map.fromList [("messages", VersionInt 1), ("step", VersionInt 1)]
      case restoreChans (roundTripSpec newTopic (newLastValue "step")) (checkpointValues built) of
        Left failure -> expectationFailure (show failure)
        Right restored -> do
          availableNames restored `shouldBe` ["messages", "step"]
          checkpointMap restored `shouldBe` checkpointValues built
          assembleState restored `shouldBe` RoundTripState ["hi"] 1

  describe "checkpoint superseded" $ do
    it "the thread's latest identifier differs from the addressed one" $ do
      memory <- newMemorySaver checkpointSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
          config = rootConfig (ThreadId "t1")
          first = CheckpointId "cp1"
          second = CheckpointId "cp2"
      base <- emptyCheckpoint :: IO (Checkpoint Text)
      let checkpointFirst =
            base
              { checkpointId = first
              , checkpointValues = Map.singleton "msg" "value-1"
              , checkpointChannelVersions = Map.singleton "msg" (VersionInt 1)
              }
          checkpointSecond =
            base
              { checkpointId = second
              , checkpointValues = Map.singleton "msg" "value-2"
              , checkpointChannelVersions = Map.singleton "msg" (VersionInt 2)
              }
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            checkpointFirst
            (testMetadata 0)
            (Map.singleton "msg" (VersionInt 1))
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            (withCheckpointId first config)
            checkpointSecond
            (testMetadata 1)
            (Map.singleton "msg" (VersionInt 2))
      supersededFirst <- checkpointSuperseded checkpointSaver (withCheckpointId first config)
      supersededFirst `shouldBe` True
      supersededSecond <- checkpointSuperseded checkpointSaver (withCheckpointId second config)
      supersededSecond `shouldBe` False
    it "the configuration addresses no identifier" $ do
      memory <- newMemorySaver checkpointSerdeConfig
      let checkpointSaver :: CheckpointSaver Text
          checkpointSaver = memoryCheckpointSaver memory
          config = rootConfig (ThreadId "t1")
          first = CheckpointId "cp1"
          second = CheckpointId "cp2"
      base <- emptyCheckpoint :: IO (Checkpoint Text)
      let checkpointFirst =
            base
              { checkpointId = first
              , checkpointValues = Map.singleton "msg" "value-1"
              , checkpointChannelVersions = Map.singleton "msg" (VersionInt 1)
              }
          checkpointSecond =
            base
              { checkpointId = second
              , checkpointValues = Map.singleton "msg" "value-2"
              , checkpointChannelVersions = Map.singleton "msg" (VersionInt 2)
              }
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            config
            checkpointFirst
            (testMetadata 0)
            (Map.singleton "msg" (VersionInt 1))
      _ <-
        expectRight
          =<< saverPut
            checkpointSaver
            (withCheckpointId first config)
            checkpointSecond
            (testMetadata 1)
            (Map.singleton "msg" (VersionInt 2))
      superseded <- checkpointSuperseded checkpointSaver config
      superseded `shouldBe` False
      tuple <- expectTuple =<< saverGetTuple checkpointSaver config
      checkpointId (tupleCheckpoint tuple) `shouldBe` second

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

-- | The two-channel state of the round-trip test: a topic of 'Text' messages
--   and a last value of an 'Int' step counter.
data RoundTripState = RoundTripState
  { roundTripStateMessages :: [Text]
  , roundTripStateStep :: Int
  }
  deriving (Eq, Show)

-- | The declaration of the round-trip state channels, built from the given
--   channels.
roundTripSpec :: Topic Text -> LastValue Int -> StateSpec RoundTripState ()
roundTripSpec messages step = mkStateSpec (RoundTripState [] 0)
  [ mkField "messages" messages
      (\state value -> state { roundTripStateMessages = value })
      []
      (\_ -> Nothing)
      (loadsTyped defaultSerdeConfig)
  , mkField "step" step
      (\state value -> state { roundTripStateStep = value })
      0
      (\_ -> Nothing)
      (loadsTyped defaultSerdeConfig)
  ]
