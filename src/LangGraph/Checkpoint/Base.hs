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
  ) where

import Data.Map (Map)
import Data.Text (Text)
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
