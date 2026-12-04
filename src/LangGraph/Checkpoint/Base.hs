-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The checkpoint record, its metadata, the tuple a saver returns and the
-- @CheckpointSaver@ interface of blocking 'IO' operations.
module LangGraph.Checkpoint.Base
  ( CheckpointId (..)
  , ThreadId (..)
  , CheckpointNamespace (..)
  , CheckpointSource (..)
  , ChannelVersion (..)
  , ChannelVersions
  , Checkpoint (..)
  , MetadataValue (..)
  , CheckpointMetadata (..)
  , PendingWrite (..)
  , CheckpointConfig (..)
  , CheckpointTuple (..)
  , DeltaChannelHistory (..)
  , getCheckpointId
  , checkpointNamespace
  , rootConfig
  , withCheckpointId
  , getCheckpointMetadata
  , writesIdxMap
  , writesSortKey
  ) where

import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)

-- | The identifier of a checkpoint: a UUID version 6 string that sorts by time.
newtype CheckpointId = CheckpointId {unCheckpointId :: Text}
  deriving stock (Eq, Ord, Show)

-- | The identifier of a thread: the @thread_id@ key of a run configuration.
newtype ThreadId = ThreadId {unThreadId :: Text}
  deriving stock (Eq, Ord, Show)

-- | The identifier of a checkpoint namespace; the empty namespace is the root.
newtype CheckpointNamespace = CheckpointNamespace {unCheckpointNamespace :: Text}
  deriving stock (Eq, Ord, Show)

-- | Where a checkpoint came from.
data CheckpointSource
  = -- | The first input checkpoint of a run.
    SourceInput
  | -- | A checkpoint written by the loop after a superstep.
    SourceLoop
  | -- | A checkpoint written by an explicit state update.
    SourceUpdate
  | -- | A checkpoint forked from another checkpoint.
    SourceFork
  deriving stock (Eq, Show)

-- | The version of one channel: an integer, a floating-point number or text.
data ChannelVersion
  = -- | An integer version.
    VersionInt Int
  | -- | A floating-point version.
    VersionFloat Double
  | -- | A text version.
    VersionText Text
  deriving stock (Eq, Ord, Show)

-- | The version of each channel in a checkpoint, keyed by channel name.
type ChannelVersions = Map Text ChannelVersion

-- | A checkpoint: the format version, the identifier, the timestamp, the
-- channel values and versions, the versions each node has seen and the
-- channels updated by this checkpoint.
data Checkpoint v = Checkpoint
  { -- | The checkpoint format version; this record uses version @1@.
    checkpointVersion :: Int
  , -- | The identifier of this checkpoint.
    checkpointId :: CheckpointId
  , -- | The ISO 8601 timestamp at which the checkpoint was written.
    checkpointTimestamp :: UTCTime
  , -- | The value of each channel at this checkpoint.
    checkpointValues :: Map Text v
  , -- | The version of each channel at this checkpoint.
    checkpointChannelVersions :: ChannelVersions
  , -- | The channel versions each node has seen, keyed by node identifier.
    checkpointVersionsSeen :: Map Text ChannelVersions
  , -- | The channels updated by this checkpoint, if the writer named any.
    checkpointUpdatedChannels :: Maybe [Text]
  }
  deriving stock (Eq, Show)

-- | A value stored under an extra metadata key.
data MetadataValue
  = -- | A text value.
    MetaText Text
  | -- | An integer value.
    MetaInt Int
  | -- | A boolean value.
    MetaBool Bool
  | -- | A floating-point value.
    MetaDouble Double
  | -- | An object value, keyed by its field names.
    MetaMap (Map Text MetadataValue)
  | -- | A list value.
    MetaList [MetadataValue]
  deriving stock (Eq, Show)

-- | The metadata attached to a checkpoint.
data CheckpointMetadata = CheckpointMetadata
  { -- | Where the checkpoint came from.
    metadataSource :: Maybe CheckpointSource
  , -- | The step the checkpoint was written at.
    metadataStep :: Maybe Int
  , -- | The parent checkpoint of each namespace.
    metadataParents :: Map CheckpointNamespace CheckpointId
  , -- | The identifier of the run that wrote the checkpoint.
    metadataRunId :: Maybe Text
  , -- | The update and superstep counters since the last delta snapshot, by channel.
    metadataCountersSinceDeltaSnapshot :: Map Text (Int, Int)
  , -- | Extra metadata keys and their values.
    metadataExtra :: Map Text MetadataValue
  }
  deriving stock (Eq, Show)

-- | An intermediate write for a checkpoint: the task identifier, the channel
-- name and the written value.
data PendingWrite v = PendingWrite
  { -- | The identifier of the task that wrote the value.
    pendingTaskId :: Text
  , -- | The name of the channel the value was written to.
    pendingChannel :: Text
  , -- | The value that was written.
    pendingValue :: v
  }
  deriving stock (Eq, Show)

-- | The part of a run configuration that addresses a checkpoint.
data CheckpointConfig = CheckpointConfig
  { -- | The thread the checkpoint belongs to; this key is required.
    configThreadId :: ThreadId
  , -- | The checkpoint namespace, or 'Nothing' for the root.
    configNamespace :: Maybe CheckpointNamespace
  , -- | The checkpoint identifier, or 'Nothing' for the latest checkpoint.
    configCheckpoint :: Maybe CheckpointId
  , -- | The @metadata@ values of the run configuration.
    configMetadata :: Map Text MetadataValue
  , -- | The @configurable@ values of the run configuration.
    configExtra :: Map Text MetadataValue
  }
  deriving stock (Eq, Show)

-- | A checkpoint together with the configuration that addresses it, its
-- metadata, its optional parent and its optional pending writes.
data CheckpointTuple v = CheckpointTuple
  { -- | The configuration that identifies this checkpoint.
    tupleConfig :: CheckpointConfig
  , -- | The checkpoint itself.
    tupleCheckpoint :: Checkpoint v
  , -- | The metadata stored with the checkpoint.
    tupleMetadata :: CheckpointMetadata
  , -- | The configuration of the parent checkpoint, when there is one.
    tupleParentConfig :: Maybe CheckpointConfig
  , -- | The pending writes of the checkpoint, when any were stored.
    tuplePendingWrites :: Maybe [PendingWrite v]
  }
  deriving stock (Eq, Show)

-- | The writes and optional seed of one delta channel.
data DeltaChannelHistory v = DeltaChannelHistory
  { -- | The writes of the channel, oldest first.
    deltaHistoryWrites :: [PendingWrite v]
  , -- | The nearest stored value of the channel, when the walk found one.
    deltaHistorySeed :: Maybe v
  }
  deriving stock (Eq, Show)

-- | Return the checkpoint identifier named by a configuration, if any.
--
-- A configuration without a checkpoint identifier addresses the latest
-- checkpoint of its thread and namespace.
getCheckpointId :: CheckpointConfig -> Maybe CheckpointId
getCheckpointId = configCheckpoint

-- | Return the namespace a configuration addresses.
--
-- A configuration that names no namespace addresses the root namespace, the
-- empty namespace.
checkpointNamespace :: CheckpointConfig -> CheckpointNamespace
checkpointNamespace config =
  case configNamespace config of
    Just namespace -> namespace
    Nothing -> CheckpointNamespace ""

-- | Build a configuration for the root namespace of a thread.
--
-- The namespace is left absent, so the saver resolves it to the empty
-- namespace; there is no checkpoint identifier and no extra metadata.
rootConfig :: ThreadId -> CheckpointConfig
rootConfig threadId =
  CheckpointConfig
    { configThreadId = threadId
    , configNamespace = Nothing
    , configCheckpoint = Nothing
    , configMetadata = Map.empty
    , configExtra = Map.empty
    }

-- | Return a copy of the configuration that names the given checkpoint,
-- keeping the thread, namespace and metadata values.
withCheckpointId :: CheckpointId -> CheckpointConfig -> CheckpointConfig
withCheckpointId checkpointId config =
  config {configCheckpoint = Just checkpointId}

-- | Merge the run configuration's metadata values into checkpoint metadata,
-- following @get_checkpoint_metadata@.
--
-- Existing keys win, the reserved keys and every key beginning with @__@ are
-- skipped, and NUL characters are removed from text values. The @metadata@
-- values are visited before the @configurable@ values. A configuration
-- @run_id@ becomes the metadata's typed run identifier when that identifier is
-- absent.
getCheckpointMetadata :: CheckpointConfig -> CheckpointMetadata -> CheckpointMetadata
getCheckpointMetadata config metadata =
  foldl' applyMetadataEntry (normalizeMetadata metadata) (configurationMetadata config)

-- | The configuration metadata entries in merge order: @metadata@ first and
-- @configurable@ second.
configurationMetadata :: CheckpointConfig -> [(Text, MetadataValue)]
configurationMetadata config =
  Map.toList (configMetadata config) <> Map.toList (configExtra config)

-- | Merge one configuration key into metadata unless the metadata already has
-- it or the key is reserved.
applyMetadataEntry :: CheckpointMetadata -> (Text, MetadataValue) -> CheckpointMetadata
applyMetadataEntry metadata (key, value)
  | isReservedMetadataKey key = metadata
  | metadataKeyPresent metadata key = metadata
  | otherwise = insertMetadataKey metadata key (normalizeMetadataValue value)

-- | Insert a configuration key at its typed metadata field when the value fits,
-- and among the extra values otherwise.
insertMetadataKey :: CheckpointMetadata -> Text -> MetadataValue -> CheckpointMetadata
insertMetadataKey metadata key value =
  case (key, value) of
    ("source", MetaText source) ->
      case parseCheckpointSource source of
        Just checkpointSource -> metadata {metadataSource = Just checkpointSource}
        Nothing -> insertExtra
    ("step", MetaInt step) -> metadata {metadataStep = Just step}
    ("run_id", MetaText runId) -> metadata {metadataRunId = Just runId}
    ("parents", _) -> metadata
    ("counters_since_delta_snapshot", _) -> metadata
    _ -> insertExtra
  where
    insertExtra =
      metadata {metadataExtra = Map.insert key value (metadataExtra metadata)}

-- | Whether metadata already has a key, counting the typed fields as well as the
-- extra values.
metadataKeyPresent :: CheckpointMetadata -> Text -> Bool
metadataKeyPresent metadata key =
  Map.member key (metadataExtra metadata) || case key of
    "source" -> maybe False (const True) (metadataSource metadata)
    "step" -> maybe False (const True) (metadataStep metadata)
    "parents" -> True
    "run_id" -> maybe False (const True) (metadataRunId metadata)
    "counters_since_delta_snapshot" -> True
    _ -> False

-- | Parse a metadata source string.
parseCheckpointSource :: Text -> Maybe CheckpointSource
parseCheckpointSource source =
  case source of
    "input" -> Just SourceInput
    "loop" -> Just SourceLoop
    "update" -> Just SourceUpdate
    "fork" -> Just SourceFork
    _ -> Nothing

-- | The configuration keys that are never copied into checkpoint metadata.
reservedMetadataKeys :: [Text]
reservedMetadataKeys =
  [ "thread_id"
  , "checkpoint_id"
  , "checkpoint_ns"
  , "checkpoint_map"
  , "langgraph_step"
  , "langgraph_node"
  , "langgraph_triggers"
  , "langgraph_path"
  , "langgraph_checkpoint_ns"
  ]

-- | Whether a configuration key is reserved or private.
isReservedMetadataKey :: Text -> Bool
isReservedMetadataKey key =
  key `elem` reservedMetadataKeys || "__" `Text.isPrefixOf` key

-- | Remove NUL characters from the text values of stored metadata.
normalizeMetadata :: CheckpointMetadata -> CheckpointMetadata
normalizeMetadata metadata =
  metadata
    { metadataRunId = fmap stripNul (metadataRunId metadata)
    , metadataExtra = Map.map normalizeMetadataValue (metadataExtra metadata)
    }

-- | Remove NUL characters from one metadata value.
normalizeMetadataValue :: MetadataValue -> MetadataValue
normalizeMetadataValue value =
  case value of
    MetaText text -> MetaText (stripNul text)
    MetaMap fields -> MetaMap (Map.map normalizeMetadataValue fields)
    MetaList values -> MetaList (map normalizeMetadataValue values)
    MetaInt _ -> value
    MetaBool _ -> value
    MetaDouble _ -> value

-- | Remove every NUL character from text.
stripNul :: Text -> Text
stripNul = Text.filter (/= '\0')

-- | The negative index reserved for each special channel.
--
-- A write to one of these channels is stored with the mapped index instead of
-- its position in the call, keeping it apart from ordinary writes. Every other
-- channel uses its position in the call.
writesIdxMap :: Map Text Int
writesIdxMap =
  Map.fromList
    [ ("__error__", -1)
    , ("__scheduled__", -2)
    , ("__interrupt__", -3)
    , ("__resume__", -4)
    ]

-- | The order in which the writes of one superstep are replayed.
--
-- Writes are ordered by task path, then task identifier, then index. A write
-- stored without a task path has the empty path and therefore sorts before a
-- write with one, and a smaller task path sorts before a larger path
-- regardless of the task identifier or index.
writesSortKey :: Text -> Text -> Int -> (Text, Text, Int)
writesSortKey taskPath taskId idx = (taskPath, taskId, idx)
