-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE GADTs #-}
{-# OPTIONS_GHC -Wno-orphans #-}
--
-- | Building a checkpoint from channels and restoring channels from a
-- checkpoint.
--
-- 'emptyCheckpoint' and 'createCheckpoint' build checkpoints from live
-- channels, 'deltaChannelsToSnapshot' and the counter plan decide which delta
-- channels snapshot, 'markBumpsSeen' keeps the versions seen consistent when a
-- snapshot bumps a channel, and 'channelsFromCheckpoint' restores channels
-- from a checkpoint, replaying the delta history of the channels that need
-- it. It mirrors @langgraph/pregel/_checkpoint.py@.
module LangGraph.Channels.Checkpoint
  ( typedValueTag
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
  , snapshotBumps
  , bumpAdvancedKey
  , bumpReadKey
  , markBumpsSeen
  , versionsSeenWithoutBumps
  , fetchDeltaHistories
  , replayFromHistory
  , ChannelRestoreSpec (..)
  , SomeChannel (..)
  , channelsFromCheckpoint
  ) where

import LangGraph.Channels.Base
  ( Channel
  , ChannelStored
  , ChannelUpdate
  , channelReplay
  , channelRestore
  )
import LangGraph.Errors (LangGraphError (DeltaHistoryMissing))
import Data.Bits ((.&.), shiftR)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Time.Clock (getCurrentTime)
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointNamespace
  , CheckpointSource
  , CheckpointMetadata (..)
  , CheckpointSaver (..)
  , CheckpointTuple (..)
  , ChannelVersion
  , ChannelVersions
  , DeltaChannelHistory (..)
  , PendingWrite (..)
  , SaverError
  , checkpointNamespace
  )
import LangGraph.Checkpoint.Id (newCheckpointId)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (..)
  , TypeTag (..)
  , TypedValue (..)
  , decodeFields
  , encodeField
  )
import Numeric (showHex)

-- | The stable serializer tag of @TypedValue@.
--
-- The tag is the explicit string @LangGraph.Checkpoint.Serde.Base.TypedValue@.
typedValueTag :: TypeTag
typedValueTag = TypeTag "LangGraph.Checkpoint.Serde.Base.TypedValue"

-- | Build an empty checkpoint: the channel-layer format version @4@, a fresh
-- identifier, the current timestamp and empty channel values, channel
-- versions, versions seen and updated channels.
emptyCheckpoint :: IO (Checkpoint v)
emptyCheckpoint = do
  checkpointId <- newCheckpointId (Just (-2))
  timestamp <- getCurrentTime
  pure
    Checkpoint
      { checkpointVersion = 4
      , checkpointId = checkpointId
      , checkpointTimestamp = timestamp
      , checkpointValues = Map.empty
      , checkpointChannelVersions = Map.empty
      , checkpointVersionsSeen = Map.empty
      , checkpointUpdatedChannels = Nothing
      }

-- | Return a copy of the checkpoint value itself.
--
-- A checkpoint is an immutable value, so the copy is as safe as the original.
copyCheckpoint :: Checkpoint v -> Checkpoint v
copyCheckpoint = id

-- | Whether the checkpoint addressed by a configuration has been superseded by
-- a newer one in the same thread and namespace.
--
-- The configuration's checkpoint is read first; when it addresses no
-- identifier, or the checkpoint is missing, the configuration is not
-- superseded. Otherwise the thread's latest checkpoint is listed and the two
-- identifiers compared: they differ when a newer checkpoint exists. A saver
-- error also reads as not superseded: a failed read or listing is not evidence
-- of a newer checkpoint. It mirrors Python's @checkpoint_superseded@.
checkpointSuperseded
  :: CheckpointSaver v
  -> CheckpointConfig
  -> IO Bool
checkpointSuperseded saver config = do
  addressed <- saverGetTuple saver config
  case addressed of
    Left _ -> pure False
    Right Nothing -> pure False
    Right (Just tuple) -> do
      let latestConfig =
            config
              { configNamespace = Just (checkpointNamespace config)
              , configCheckpoint = Nothing
              }
      listed <- saverList saver (Just latestConfig) Map.empty Nothing (Just 1)
      case listed of
        Left _ -> pure False
        Right [] -> pure False
        Right (latest : _) ->
          pure
            ( checkpointId (tupleCheckpoint tuple)
              /= checkpointId (tupleCheckpoint latest)
            )

-- | The null task identifier, which a synthetic exit identifier must never
--   equal: readers apply writes under it as the anchor checkpoint's own pending
--   writes.
nullTaskId :: CheckpointId
nullTaskId = CheckpointId "00000000-0000-0000-0000-000000000000"

-- | Build the exit-mode task identifier of a step.
--
-- The zero-padded step replaces the first group and groups 2 to 5 of the task
-- identifier are kept, so two tasks of one step stay distinct and the
-- identifier orders by step. A synthetic identifier that would equal the null
-- task identifier gets a trailing @1@ instead. It mirrors Python's
-- @exit_delta_task_id@.
exitDeltaTaskId :: Int -> CheckpointId -> CheckpointId
exitDeltaTaskId step taskId =
  let stepText = hex 8 (fromIntegral step)
      groups = drop 1 (Text.splitOn "-" (unCheckpointId taskId))
      synthetic = CheckpointId (Text.intercalate "-" (stepText : groups))
  in if synthetic == nullTaskId
       then
         CheckpointId
           (Text.intercalate
              "-"
              [stepText, "0000", "0000", "0000", "000000000001"])
       else synthetic

-- | Build the late exit-mode task identifier of a step.
--
-- The identifier starts with @ffffffff@, splits the step into its high and low
-- 16 bits, and keeps groups 4 and 5 of the task identifier, so it sorts after
-- every other identifier of the thread and stays a valid identifier for a step
-- of any size. It mirrors Python's @exit_delta_late_task_id@.
exitDeltaLateTaskId :: Int -> CheckpointId -> CheckpointId
exitDeltaLateTaskId step taskId =
  let groups = Text.splitOn "-" (unCheckpointId taskId)
      suffix = case groups of
        (_ : _ : _ : fourth : fifth : _) -> [fourth, fifth]
        _ -> drop 3 groups
      high = hex 4 (fromIntegral ((step `shiftR` 16) .&. 0xFFFF))
      low = hex 4 (fromIntegral (step .&. 0xFFFF))
  in CheckpointId
       (Text.intercalate "-" ("ffffffff" : high : low : suffix))

-- | Render an integer as a fixed-width, zero-padded lowercase hexadecimal text.
hex :: Int -> Integer -> Text
hex width value =
  Text.justifyRight width '0' (Text.pack (showHex value ""))

-- | One live channel of a step, as seen by the checkpoint builder.
--
-- The stored form and the snapshot are already encoded as 'TypedValue': the
-- stored form is the channel's checkpoint, absent when the channel is empty or
-- is a delta channel, and the snapshot is a delta snapshot blob, present only
-- for the delta channels in the snapshot set. 'entryIsOverwrite' decodes a
-- stored write and reports whether it matches an overwrite.
data ChannelEntry = ChannelEntry
  { -- | The name of the channel.
    entryName :: Text
  , -- | Whether the channel is available, i.e. has a value.
    entryAvailable :: Bool
  , -- | The snapshot frequency of a delta channel, 'Nothing' otherwise.
    entrySnapshotFreq :: Maybe Int
  , -- | The stored form of the channel, already encoded, or absent.
    entryStored :: Maybe TypedValue
  , -- | The snapshot blob of a delta channel in the snapshot set, or absent.
    entrySnapshot :: Maybe TypedValue
  , -- | Whether a stored write is an overwrite: decode the write and match the
    --   overwrite.
    entryIsOverwrite :: TypedValue -> Bool
  }

-- | A channel entry is shown by its fields, except the overwrite matcher, which
-- is a function.
instance Show ChannelEntry where
  show entry =
    "ChannelEntry {entryName = "
      <> show (entryName entry)
      <> ", entryAvailable = "
      <> show (entryAvailable entry)
      <> ", entrySnapshotFreq = "
      <> show (entrySnapshotFreq entry)
      <> ", entryStored = "
      <> show (entryStored entry)
      <> ", entrySnapshot = "
      <> show (entrySnapshot entry)
      <> "}"

-- | The options of 'createCheckpoint'.
data CreateCheckpointOptions = CreateCheckpointOptions
  { -- | The identifier of the new checkpoint, or a fresh one.
    createId :: Maybe CheckpointId
  , -- | The channels updated by this checkpoint, or none.
    createUpdatedChannels :: Maybe (Set.Set Text)
  , -- | The next version of a channel from its current version, 'Nothing' when
    --   the channel had no version yet.
    createNextVersion :: Maybe ChannelVersion -> ChannelVersion
  , -- | The channels to snapshot in this checkpoint.
    createSnapshotSet :: Set.Set Text
  , -- | The channel versions of the last checkpoint the saver stored.
    createStoredVersions :: Maybe ChannelVersions
  , -- | The nodes that trigger on each channel.
    createTriggers :: Map.Map Text [Text]
  }

-- | The options are shown by their fields, except the next version, which is a
-- function.
instance Show CreateCheckpointOptions where
  show options =
    "CreateCheckpointOptions {createId = "
      <> show (createId options)
      <> ", createUpdatedChannels = "
      <> show (createUpdatedChannels options)
      <> ", createSnapshotSet = "
      <> show (createSnapshotSet options)
      <> ", createStoredVersions = "
      <> show (createStoredVersions options)
      <> ", createTriggers = "
      <> show (createTriggers options)
      <> "}"

-- | Build a new checkpoint from the previous checkpoint and the live channels.
--
-- The previous channel versions are kept and each channel contributes its
-- stored form to the checkpoint values, absent ones omitted. Every channel in
-- the snapshot set is written with its snapshot blob; a snapshotted channel
-- whose version has not moved since the last stored checkpoint is bumped so
-- that a snapshot without a write still stores a blob, and a never-written
-- channel in the snapshot set gets a first version and its snapshot, because
-- a forced snapshot must still stop the ancestor walk. Each bump is marked as
-- seen for the nodes that read the old version through 'markBumpsSeen'. The
-- updated channel names are carried sorted, and the identifier is the given
-- one or a time-sorting one built with the step as clock sequence.
createCheckpoint
  :: Checkpoint TypedValue
  -> Map.Map Text ChannelEntry
  -> Int
  -> CreateCheckpointOptions
  -> IO (Checkpoint TypedValue)
createCheckpoint checkpoint channels step options = do
  newId <-
    case createId options of
      Just given -> pure given
      Nothing -> newCheckpointId (Just step)
  timestamp <- getCurrentTime
  pure
    Checkpoint
      { checkpointVersion = 4
      , checkpointId = newId
      , checkpointTimestamp = timestamp
      , checkpointValues = newValues
      , checkpointChannelVersions = newVersions
      , checkpointVersionsSeen =
          checkpointVersionsSeen
            (markBumpsSeen
              checkpoint
              bumpVersions
              (Map.map Set.fromList (createTriggers options)))
      , checkpointUpdatedChannels =
          case createUpdatedChannels options of
            Nothing -> Nothing
            Just set -> Just (Set.toList set)
      }
  where
    oldVersions = checkpointChannelVersions checkpoint
    (newValues, newVersions, bumpVersions) =
      Map.foldlWithKey' stepChannel (Map.empty, oldVersions, Map.empty) channels
    stepChannel (values, versions, bumps) name entry
      | not (name `Map.member` oldVersions) =
          -- A forced snapshot of a never-written channel still has to land to
          -- stop the ancestor walk, and `put` only stores blobs for versioned
          -- channels.
          case (name `Set.member` createSnapshotSet options, entrySnapshot entry) of
            (True, Just snapshot) ->
              let newVersion = createNextVersion options Nothing
               in (Map.insert name snapshot values,
                   Map.insert name newVersion versions,
                   Map.insert name newVersion bumps)
            _ -> (values, versions, bumps)
      | otherwise =
          if name `Set.member` createSnapshotSet options
            then
              -- `put` only stores a blob for a channel whose version moved, so
              -- snapshotting a channel this step did not write needs a bump:
              -- exit mode reaching the cadence on a superstep that skipped the
              -- channel, and a fork's first checkpoint.
              let old = Map.lookup name oldVersions
              in case (entrySnapshot entry, createStoredVersions options, old) of
                (Just snapshot, Just stored, Just oldVersion)
                  | Map.lookup name stored == Just oldVersion ->
                      let newVersion = createNextVersion options (Just oldVersion)
                       in (Map.insert name snapshot values,
                           Map.insert name newVersion versions,
                           Map.insert name newVersion bumps)
                (Just snapshot, _, _) -> (Map.insert name snapshot values, versions, bumps)
                (Nothing, _, _) -> (values, versions, bumps)
            else
              case entryStored entry of
                Just stored -> (Map.insert name stored values, versions, bumps)
                Nothing -> (values, versions, bumps)

-- | The maximum number of supersteps since the last delta snapshot before a
--   delta channel must snapshot regardless of its update count.
--
-- A delta channel snapshots when either its accumulated update count reaches
-- its snapshot frequency or this many supersteps have passed since its last
-- snapshot, whichever comes first. It mirrors Python's
-- @DELTA_MAX_SUPERSTEPS_SINCE_SNAPSHOT@.
deltaMaxSuperstepsSinceSnapshot :: Int
deltaMaxSuperstepsSinceSnapshot = 5000

-- | Whether a channel entry, if present, is a delta channel.
--
-- A delta channel is identified by its snapshot frequency; a channel without
-- one is not a delta channel.
isDeltaChannel :: Maybe ChannelEntry -> Bool
isDeltaChannel (Just entry) = entrySnapshotFreq entry /= Nothing
isDeltaChannel Nothing = False

-- | The set of delta channel names that should snapshot now.
--
-- A delta channel snapshots when either its accumulated update count reaches
-- its snapshot frequency or the total supersteps since its last snapshot
-- reaches 'deltaMaxSuperstepsSinceSnapshot'. A channel that is not a delta
-- channel, is unavailable, or has no channel version was never written on this
-- branch, so it has nothing to snapshot. This is a pure predicate — no
-- mutation.
deltaChannelsToSnapshot
  :: Map.Map Text ChannelEntry
  -> Map.Map Text (Int, Int)
  -> ChannelVersions
  -> Set.Set Text
deltaChannelsToSnapshot channels counters channelVersions =
  Set.fromList
    [ name
    | (name, entry) <- Map.toList channels
    , Just frequency <- [entrySnapshotFreq entry]
    , entryAvailable entry
    , Map.member name channelVersions
    , let (updates, supersteps) = Map.findWithDefault (0, 0) name counters
    , updates >= frequency || supersteps >= deltaMaxSuperstepsSinceSnapshot
    ]

-- | The set of delta channels touched by the pending writes of a checkpoint.
--
-- A checkpoint's pending writes belong to the child that consumed them, and
-- nothing records which child that was. A new branch snapshots every delta
-- channel they touch, so its ancestor walk never replays them.
deltaChannelsWithPendingWrites
  :: Map.Map Text ChannelEntry
  -> [PendingWrite v]
  -> Set.Set Text
deltaChannelsWithPendingWrites specs pendingWrites =
  Set.fromList
    [ pendingChannel write
    | write <- pendingWrites
    , isDeltaChannel (Map.lookup (pendingChannel write) specs)
    ]

-- | The set of delta channels that a set of writes set with an overwrite.
--
-- 'update_state' saves a full snapshot of these channels in the checkpoint it
-- creates, like the loop does when a node returns an overwrite. Otherwise,
-- reading the channel later starts from an older snapshot and replays the
-- writes the overwrite threw away.
deltaChannelsOverwritten
  :: Map.Map Text ChannelEntry
  -> [(Text, TypedValue)]
  -> Set.Set Text
deltaChannelsOverwritten specs writes =
  Set.fromList
    [ channel
    | (channel, value) <- writes
    , Just entry <- [Map.lookup channel specs]
    , isDeltaChannel (Just entry)
    , entryIsOverwrite entry value
    ]

-- | Advance the @counters_since_delta_snapshot@ counters for one superstep of
--   a non-fresh thread, mirroring the per-superstep counter bump in the loop.
--
-- Every delta channel's superstep counter advances by one, and its update
-- counter advances by one only for the channels the step wrote. The previous
-- counters are read from the saved metadata.
createMetadataForUpdateStateApi
  :: Map.Map Text ChannelEntry
  -> Set.Set Text
  -> CheckpointMetadata
  -> Map.Map Text (Int, Int)
createMetadataForUpdateStateApi channels updatedChannels prevMetadata =
  Map.foldlWithKey' stepCounter Map.empty channels
  where
    stepCounter counters name entry
      | isDeltaChannel (Just entry) =
          let (updates, supersteps) =
                Map.findWithDefault
                  (0, 0)
                  name
                  (metadataCountersSinceDeltaSnapshot prevMetadata)
              updates' = updates + if name `Set.member` updatedChannels then 1 else 0
          in Map.insert name (updates', supersteps + 1) counters
      | otherwise = counters

-- | The channels to snapshot and the metadata for an update_state head.
--
-- A fresh thread snapshots every delta channel it wrote, as the rest have no
-- version and nothing to store. A non-fresh thread advances the counters and
-- snapshots the delta channels that reached their cadence together with the
-- fork channels, then resets the counters of every channel that snapshots. The
-- metadata carries the source, step and parents, and the counters only for the
-- channels whose counters are non-zero.
createCheckpointPlanForUpdateStateApi
  :: Map.Map Text ChannelEntry
  -> Set.Set Text
  -> CheckpointSource
  -> Int
  -> Map.Map CheckpointNamespace CheckpointId
  -> CheckpointMetadata
  -> Bool
  -> Set.Set Text
  -> ChannelVersions
  -> (Set.Set Text, CheckpointMetadata)
createCheckpointPlanForUpdateStateApi
  channels
  updatedChannels
  source
  step
  parents
  savedMetadata
  isFreshThread
  forkChannels
  channelVersions =
  if isFreshThread
    then (freshSnapshotSet, baseMetadata)
    else (snapshotted, baseMetadata { metadataCountersSinceDeltaSnapshot = nonZero })
  where
    baseMetadata =
      CheckpointMetadata
        { metadataSource = Just source
        , metadataStep = Just step
        , metadataParents = parents
        , metadataRunId = Nothing
        , metadataCountersSinceDeltaSnapshot = Map.empty
        , metadataExtra = Map.empty
        }
    freshSnapshotSet =
      Set.fromList
        [ name
        | (name, entry) <- Map.toList channels
        , isDeltaChannel (Just entry)
        , entryAvailable entry
        , Map.member name channelVersions
        ]
    newCounters = createMetadataForUpdateStateApi channels updatedChannels savedMetadata
    snapshotted =
      deltaChannelsToSnapshot channels newCounters channelVersions
        `Set.union`
        forkChannels
    resetCounters = Map.fromList [(name, (0, 0)) | name <- Set.toList snapshotted]
    -- The reset wins over the new counters: every channel that snapshots starts
    -- again at (0, 0), and the (0, 0) counters are dropped from the metadata.
    nonZero = Map.filter (\v -> v /= (0, 0)) (Map.union resetCounters newCounters)

-- | The reserved versions-seen key under which the version a node really read
-- is kept when a snapshot bump records the new version of a channel.
--
-- A snapshot bump moves a channel's version forward so that the channel is
-- re-serialized; the nodes that read the old version are then marked as having
-- seen the new version, and the version they really read is kept under this
-- reserved key so that 'versionsSeenWithoutBumps' can restore it. A node can
-- be involved with several bumped channels, so each channel carries its own
-- mark under this reserved prefix.
snapshotBumps :: Text
snapshotBumps = "__snapshot_bumps__"

-- | The separator that joins the reserved key to a channel name in a bump
-- mark key. Channel names carry neither separator, so the keys can't collide.
bumpKeySep :: Text
bumpKeySep = "|"

-- | The terminator that joins the reserved key to a channel name in a bump
-- read key.
bumpKeyEnd :: Text
bumpKeyEnd = ":"

-- | The reserved key under which the new version of a bumped channel is kept,
-- so that 'versionsSeenWithoutBumps' can tell a bumped channel apart from one
-- the node read without a bump.
bumpAdvancedKey :: Text -> Text
bumpAdvancedKey channel = snapshotBumps <> bumpKeySep <> channel

-- | The reserved key under which the version a node really read of a bumped
-- channel is kept, so that 'versionsSeenWithoutBumps' can restore it.
bumpReadKey :: Text -> Text
bumpReadKey channel = snapshotBumps <> bumpKeyEnd <> channel

-- | Whether a versions-seen key is a reserved bump mark key rather than a
-- channel name.
isBumpMarkKey :: Text -> Bool
isBumpMarkKey key = Text.isPrefixOf snapshotBumps key

-- | Mark the versions seen when a snapshot bumps a channel.
--
-- A snapshot bump moves the version of the given channels forward (the new
-- versions are @channels@). For every node that read the old version of a
-- bumped channel, the node is marked as having seen the new version and the
-- version it really read is kept under the reserved read key of the channel.
-- For every node that triggers on a bumped channel but never ran, an entry is
-- added so that the bump reaches the subscribers that never ran; such an entry
-- carries no read key, so that 'versionsSeenWithoutBumps' drops it. Every
-- bumped channel a node is involved with carries the reserved advanced key,
-- so that 'versionsSeenWithoutBumps' can tell a bumped channel apart from one
-- the node read without a bump.
--
-- @triggers@ carries, keyed by channel name, the nodes that trigger on the
-- channel; it is needed because the nodes that never ran have no entry in the
-- versions seen and can only be found this way.
markBumpsSeen
  :: Checkpoint v
  -> ChannelVersions
  -> Map.Map Text (Set.Set Text)
  -> Checkpoint v
markBumpsSeen checkpoint channels triggers =
  checkpoint { checkpointVersionsSeen = newVersionsSeen }
  where
    oldVersions = checkpointVersionsSeen checkpoint
    oldChannelVersions = checkpointChannelVersions checkpoint
    -- The channels whose version moved forward by the bump, or that were not
    -- present before.
    bumpSet =
      Set.filter
        (\c -> Map.lookup c oldChannelVersions /= Just (channels Map.! c))
        (Set.fromList (Map.keys channels))
    -- The new versions seen of a node that ran: the bumped channels it read
    -- are marked as seen at the new version, and the version the node really
    -- read is kept under the reserved read key of the channel.
    markSeen versions =
      foldr
        (\(c, v) acc ->
          if c `Set.member` bumpSet
            then Map.insert c (channels Map.! c) (Map.insert (bumpReadKey c) v acc)
            else Map.insert c v acc)
        Map.empty
        (Map.toList versions)
    -- The new versions seen of a node: the versions it ran with, plus the
    -- bumped channels it triggers on but never read. A node that never read a
    -- bumped channel gets the channel at the new version but no read key, so
    -- that 'versionsSeenWithoutBumps' drops the entry; every bumped channel
    -- the node is involved with gets the advanced key.
    versionsSeenOf node =
      let base = case Map.lookup node oldVersions of
                   Just v -> markSeen v
                   Nothing -> Map.empty
          neverRead =
            [ c
              | (c, nodes) <- Map.toList triggers
              , c `Set.member` bumpSet
              , node `Set.member` nodes
              , not (Map.member c base)
            ]
          withChannels =
            foldr (\c acc -> Map.insert c (channels Map.! c) acc) base neverRead
          involved =
            (Map.keysSet base `Set.intersection` bumpSet) `Set.union` (Set.fromList neverRead)
          marked =
            foldr
              (\c acc -> Map.insert (bumpAdvancedKey c) (channels Map.! c) acc)
              withChannels
              (Set.toList involved)
      in marked
    -- The nodes to consider: the ones that ran and the ones that trigger on a
    -- channel.
    allNodes =
      Set.union (Map.keysSet oldVersions) (foldr Set.union Set.empty (Map.elems triggers))
    newVersionsSeen =
      Map.fromList [(n, m) | n <- Set.toList allNodes, m <- [versionsSeenOf n], not (Map.null m)]

-- | The versions seen, without the snapshot bumps.
--
-- The bumped channels are returned as the version the node really read (the
-- version kept under the reserved read key of the channel), and the entries of
-- a node that never read a bumped channel disappear. The nodes whose versions
-- seen become empty are dropped.
versionsSeenWithoutBumps :: Checkpoint v -> Map.Map Text ChannelVersions
versionsSeenWithoutBumps checkpoint =
  Map.fromList [(n, m) | (n, v) <- Map.toList (checkpointVersionsSeen checkpoint), m <- [withoutBumps v], not (Map.null m)]
  where
    withoutBumps versions =
      foldr step Map.empty (Map.toList versions)
      where
        step (c, v) acc
          | isBumpMarkKey c = acc
          | otherwise =
              case Map.lookup (bumpAdvancedKey c) versions of
                Just _ -> case Map.lookup (bumpReadKey c) versions of
                  Just r -> Map.insert c r acc
                  Nothing -> acc
                Nothing -> Map.insert c v acc

-- | Fetch the delta histories of every channel that needs one, in one call to
-- the saver.
--
-- No call is made when no channel needs a history. It mirrors the single
-- @get_delta_channel_history@ call of Python's @channels_from_checkpoint@.
fetchDeltaHistories
  :: CheckpointSaver v
  -> CheckpointConfig
  -> [Text]
  -> IO (Either SaverError (Map.Map Text (DeltaChannelHistory v)))
fetchDeltaHistories _ _ [] = pure (Right Map.empty)
fetchDeltaHistories saver config names = saverDeltaHistory saver config names

-- | Rebuild a channel from its delta history.
--
-- The channel is restored from the nearest seed, absent when the walk found
-- none, and the writes are replayed oldest first with 'channelReplay'. A delta
-- channel therefore takes the last overwrite as its new base, and a binary
-- operator aggregate applies the writes one at a time, so a second overwrite in
-- the history is not rejected as it would be in one batched update. It mirrors
-- Python's @_replay@.
replayFromHistory
  :: Channel c
  => (v -> Either LangGraphError (ChannelStored c))
  -- ^ Decode the seed into the stored form of the channel.
  -> (v -> Either LangGraphError (ChannelUpdate c))
  -- ^ Decode a write into an update of the channel.
  -> c
  -> DeltaChannelHistory v
  -> Either LangGraphError c
replayFromHistory decodeSeed decodeWrite channel history = do
  seed <- traverse decodeSeed (deltaHistorySeed history)
  writes <- traverse (decodeWrite . pendingValue) (deltaHistoryWrites history)
  channelReplay (channelRestore channel seed) writes

-- | The restore spec of one channel: the channel, the name it is restored
-- from the checkpoint under, whether it needs a delta history when it has no
-- stored form, and the decoders of the stored form and of the writes of a
-- history.
--
-- The decoders are plain functions, so the operations of this module apply
-- them without a 'Channel' or 'SerdeType' instance in scope.
data ChannelRestoreSpec c v = ChannelRestoreSpec
  { -- | The name of the channel, used in the checkpoint map and in the
    --   restore error.
    restoreName :: Text
  , -- | The channel to restore.
    restoreChannel :: c
  , -- | Whether the channel needs a delta history when it has no stored
    --   form: a delta channel or a binary operator aggregate.
    restoreNeedsHistory :: Bool
  , -- | Decode the stored form of the channel.
    restoreDecodeStored :: v -> Either LangGraphError (ChannelStored c)
  , -- | Decode a write into an update of the channel.
    restoreDecodeWrite :: v -> Either LangGraphError (ChannelUpdate c)
  }

-- | A channel of any type, for restoring a heterogeneous set of channels.
--
-- It hides the channel type so that channels of different channel types can be
-- held in one list.
data SomeChannel v where
  SomeChannel :: Channel c => ChannelRestoreSpec c v -> SomeChannel v

-- | Restore the channels of a checkpoint.
--
-- A channel whose name has a version in the checkpoint but no stored value
-- needs the delta history of its ancestors: every such channel is fetched in
-- one call to the saver and rebuilt from the seed and the writes with
-- 'replayFromHistory'. Every other channel is restored directly from its
-- stored form, or from the absent form when it has none. When a channel needs
-- a history and no saver or no configuration was given, the restore fails
-- before any channel is built, with 'DeltaHistoryMissing' naming the
-- channels; a saver that cannot fetch the histories is reported the same
-- way, because the history is then effectively missing. It mirrors Python's
-- @channels_from_checkpoint@.
channelsFromCheckpoint
  :: [SomeChannel v]
  -> Checkpoint v
  -> Maybe (CheckpointSaver v)
  -> Maybe CheckpointConfig
  -> IO (Either LangGraphError [SomeChannel v])
channelsFromCheckpoint specs checkpoint saver config = do
  let deltaChannels =
        [ restoreName spec
        | SomeChannel spec <- specs
        , restoreNeedsHistory spec
        , restoreName spec `Map.member` checkpointChannelVersions checkpoint
        , not (restoreName spec `Map.member` checkpointValues checkpoint)
        ]
  case (saver, config) of
    (Just s, Just c) -> do
      histories <- fetchDeltaHistories s c deltaChannels
      case histories of
        Left _ -> pure (Left (DeltaHistoryMissing deltaChannels))
        Right maps -> pure (restoreChannels specs maps)
    _ ->
      if null deltaChannels
        then pure (restoreChannels specs Map.empty)
        else pure (Left (DeltaHistoryMissing deltaChannels))
  where
    restoreChannels channelSpecs histories = traverse (restoreOne histories) channelSpecs
    restoreOne histories (SomeChannel spec) =
      case Map.lookup (restoreName spec) histories of
        Just history -> do
          channel <- replayFromHistory
            (restoreDecodeStored spec)
            (restoreDecodeWrite spec)
            (restoreChannel spec)
            history
          pure (SomeChannel spec { restoreChannel = channel })
        Nothing ->
          case Map.lookup (restoreName spec) (checkpointValues checkpoint) of
            Nothing ->
              pure
                (SomeChannel spec
                   { restoreChannel = channelRestore (restoreChannel spec) Nothing })
            Just value -> do
              stored <- restoreDecodeStored spec value
              pure
                (SomeChannel spec
                   { restoreChannel = channelRestore (restoreChannel spec) (Just stored) })

-- | A @TypedValue@ serializes as its inner tag and its payload under the
-- @TypedValue@ tag.
--
-- The inner tag is written as a text field and the payload is written
-- verbatim, so a value reads back with the same tag and payload even when its
-- inner type is not serializable by the serializer.
instance SerdeType TypedValue where
  serdeTag _ = typedValueTag
  serdeEncode (TypedValue tag payload) =
    encodeField (serdeEncode (unTypeTag tag)) <> encodeField payload
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [tagBytes, payloadBytes] -> do
        tag <- serdeDecode tagBytes
        pure (TypedValue (TypeTag tag) payloadBytes)
      _ -> Left "TypedValue payload must contain exactly two fields"
