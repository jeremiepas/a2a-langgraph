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
  , SaverError (..)
  , PruneStrategy (..)
  , CheckpointSaver (..)
  , checkpointSerdeConfig
  , withAllowlist
  , getCheckpointId
  , checkpointNamespace
  , rootConfig
  , withCheckpointId
  , getCheckpointMetadata
  , writesIdxMap
  , writesSortKey
  , defaultNextVersion
  , defaultDeltaChannelHistory
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as ByteString8
import qualified Data.List as List
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeError
  , SerdeType (..)
  , TypeTag (..)
  , decodeFields
  , defaultSerdeConfig
  , encodeField
  , withAllowedTags
  )
import Text.Read (readMaybe)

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
  { -- | The checkpoint format version; this record uses version @1@, while the
    -- channel layer builds its checkpoints with format version @4@ (see
    -- @LangGraph.Channels.Checkpoint@).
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

-- | The serializer configuration that accepts the checkpoint envelope and
-- pending writes, on top of 'defaultSerdeConfig'.
--
-- Use this configuration for a saver unless you deliberately restrict the
-- allowlist. 'defaultSerdeConfig' alone accepts the channel value types but
-- not the checkpoint or pending-write tags, so a saver built with it stores
-- checkpoints that fail to read back.
checkpointSerdeConfig :: SerdeConfig
checkpointSerdeConfig =
  withAllowedTags
    ( Set.unions
        [ serdeTags (Proxy @(Checkpoint Text))
        , serdeTags (Proxy @CheckpointMetadata)
        , serdeTags (Proxy @(PendingWrite Text))
        ]
    )
    defaultSerdeConfig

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

-- | A failure of a saver operation.
--
-- Failures are returned as values; a saver operation never throws an exception
-- through the interface.
data SaverError
  = -- | A value could not be encoded by the serializer.
    SaverEncode SerdeError
  | -- | A stored value could not be decoded by the serializer.
    SaverDecode SerdeError
  | -- | The storage backend failed.
    SaverBackend Text
  | -- | The operation is not supported by the saver.
    SaverUnsupported Text
  deriving stock (Eq, Show)

-- | The strategy a caller asks a saver to prune a thread with.
data PruneStrategy
  = -- | Keep the newest checkpoint of each namespace and its pending writes.
    KeepLatest
  | -- | Delete every checkpoint and write of the listed threads.
    DeleteAll
  deriving stock (Eq, Show)

-- | The blocking 'IO' interface every checkpoint saver implements.
--
-- Each operation returns its result in 'Either', so a serializer or backend
-- failure is a value rather than an exception. There is no separate
-- non-blocking twin: a caller that needs concurrency runs these actions on its
-- own executor. The
-- record is parameterized by the channel value @v@, so one implementation
-- serves every graph value type.
data CheckpointSaver v = CheckpointSaver
  { -- | The serializer configuration the saver reads and writes with.
    saverSerde :: SerdeConfig
  , -- | Derive a saver over the same storage whose serializer also accepts the
    -- given type tags, leaving the original saver's allowlist unchanged.
    saverWithAllowlist :: Set TypeTag -> CheckpointSaver v
  , -- | Return the checkpoint tuple addressed by a configuration, or 'Nothing'
    -- when the thread, namespace or identifier does not exist.
    saverGetTuple ::
        CheckpointConfig ->
        IO (Either SaverError (Maybe (CheckpointTuple v)))
  , -- | List checkpoint tuples, newest first, filtered by an optional base
    -- configuration, metadata values, an optional @before@ cursor and a limit.
    saverList ::
        Maybe CheckpointConfig ->
        Map Text MetadataValue ->
        Maybe CheckpointConfig ->
        Maybe Int ->
        IO (Either SaverError [CheckpointTuple v])
  , -- | Store a checkpoint with its metadata and new channel versions, and
    -- return the configuration that addresses the stored checkpoint.
    saverPut ::
        CheckpointConfig ->
        Checkpoint v ->
        CheckpointMetadata ->
        ChannelVersions ->
        IO (Either SaverError CheckpointConfig)
  , -- | Store intermediate writes for a checkpoint: the @(channel, value)@
    -- pairs, the task identifier and the task path.
    saverPutWrites ::
        CheckpointConfig ->
        [(Text, v)] ->
        Text ->
        Text ->
        IO (Either SaverError ())
  , -- | Delete every checkpoint, blob and write of a thread across all its
    -- namespaces.
    saverDeleteThread ::
        ThreadId ->
        IO (Either SaverError ())
  , -- | Delete the checkpoints whose metadata names one of the given run
    -- identifiers, together with their pending writes.
    saverDeleteForRuns ::
        [Text] ->
        IO (Either SaverError ())
  , -- | Copy the complete checkpoint chain of the source thread to the target
    -- thread, preserving identifiers, namespaces, parents, blobs and writes.
    saverCopyThread ::
        ThreadId ->
        ThreadId ->
        IO (Either SaverError ())
  , -- | Prune the given threads with the given strategy.
    saverPrune ::
        [ThreadId] ->
        PruneStrategy ->
        IO (Either SaverError ())
  , -- | Return the next version of a channel from its current version, or
    -- 'Nothing' when the channel had no version yet.
    saverNextVersion ::
        Maybe ChannelVersion ->
        IO (Either SaverError ChannelVersion)
  , -- | Return the delta history of each requested channel for the target
    -- checkpoint, walking the parent chain once for all channels.
    saverDeltaHistory ::
        CheckpointConfig ->
        [Text] ->
        IO (Either SaverError (Map Text (DeltaChannelHistory v)))
  }

-- | Return a saver over the same storage whose serializer also accepts the
-- given type tags.
--
-- The derived saver shares the storage of the original: only its serializer
-- allowlist is widened, and the original keeps its own allowlist.
withAllowlist :: Set TypeTag -> CheckpointSaver v -> CheckpointSaver v
withAllowlist extraTags saver =
  saverWithAllowlist saver extraTags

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
  List.foldl' applyMetadataEntry (normalizeMetadata metadata) (configurationMetadata config)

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

-- | Return the next version of a channel from its current version.
--
-- With no current version the next version is @1@. An integer or
-- floating-point version is increased by @1@; a text version is an unsupported
-- operation and returns 'SaverUnsupported'.
defaultNextVersion :: Maybe ChannelVersion -> Either SaverError ChannelVersion
defaultNextVersion Nothing = Right (VersionInt 1)
defaultNextVersion (Just (VersionInt number)) = Right (VersionInt (number + 1))
defaultNextVersion (Just (VersionFloat number)) = Right (VersionFloat (number + 1))
defaultNextVersion (Just (VersionText _)) =
  Left (SaverUnsupported "next channel version is not supported for a text version")

-- | Return the delta history of each requested channel by walking the parent
-- chain of the target checkpoint.
--
-- The walk starts at the target checkpoint's parent, so the target's own
-- writes are excluded. Every ancestor is read once with 'saverGetTuple' and the
-- walk continues through 'tupleParentConfig' until each channel has found the
-- nearest ancestor whose channel values contain it. That value becomes the
-- channel's seed. Writes are collected oldest first; a channel whose walk
-- reaches the root without a stored value has no seed. An empty channel list
-- returns an empty map without reading a tuple.
defaultDeltaChannelHistory ::
  CheckpointSaver v ->
  CheckpointConfig ->
  [Text] ->
  IO (Either SaverError (Map Text (DeltaChannelHistory v)))
defaultDeltaChannelHistory saver config channels
  | null channels = pure (Right Map.empty)
  | otherwise = do
      target <- saverGetTuple saver config
      case target of
        Left failure -> pure (Left failure)
        Right Nothing -> pure (Right (buildDeltaHistories channels Map.empty Map.empty))
        Right (Just tuple) ->
          walk
            (tupleParentConfig tuple)
            Map.empty
            Map.empty
            (Set.fromList channels)
  where
    walk cursor collected seeds remaining =
      case cursor of
        Nothing -> pure (Right (buildDeltaHistories channels collected seeds))
        Just parent
          | Set.null remaining ->
              pure (Right (buildDeltaHistories channels collected seeds))
          | otherwise -> do
              result <- saverGetTuple saver parent
              case result of
                Left failure -> pure (Left failure)
                Right Nothing ->
                  pure (Right (buildDeltaHistories channels collected seeds))
                Right (Just tuple) ->
                  let hereWrites =
                        filter
                          (\write -> Set.member (pendingChannel write) remaining)
                          (tupleWrites tuple)
                      collected' = addDeltaWrites collected hereWrites
                      seeded =
                        Map.foldlWithKey'
                          ( \found channel value ->
                              if Set.member channel remaining
                                then Map.insert channel value found
                                else found
                          )
                          Map.empty
                          (checkpointValues (tupleCheckpoint tuple))
                      seeds' = Map.union seeded seeds
                      remaining' = Set.difference remaining (Map.keysSet seeded)
                   in walk (tupleParentConfig tuple) collected' seeds' remaining'

-- | The pending writes of a tuple, treating an absent list as empty.
tupleWrites :: CheckpointTuple v -> [PendingWrite v]
tupleWrites tuple =
  case tuplePendingWrites tuple of
    Nothing -> []
    Just writes -> writes

-- | Prepend one checkpoint's writes to the collected chain.
--
-- The order inside a checkpoint is preserved and an older checkpoint's writes
-- are placed before the writes of a newer one, so the result is oldest first.
addDeltaWrites ::
  Map Text [PendingWrite v] ->
  [PendingWrite v] ->
  Map Text [PendingWrite v]
addDeltaWrites collected = foldr addWrite collected
  where
    addWrite write found =
      Map.insertWith
        (\newer older -> newer <> older)
        (pendingChannel write)
        [write]
        found

-- | Build the result map with an entry for every requested channel.
buildDeltaHistories ::
  [Text] ->
  Map Text [PendingWrite v] ->
  Map Text v ->
  Map Text (DeltaChannelHistory v)
buildDeltaHistories channels collected seeds =
  Map.fromList
    [ ( channel
      , DeltaChannelHistory
          { deltaHistoryWrites = Map.findWithDefault [] channel collected
          , deltaHistorySeed = Map.lookup channel seeds
          }
      )
    | channel <- channels
    ]

-- | The stable serializer tag of @Checkpoint@.
checkpointTag :: TypeTag
checkpointTag = TypeTag "LangGraph.Checkpoint.Base.Checkpoint"

-- | The stable serializer tag of @CheckpointMetadata@.
checkpointMetadataTag :: TypeTag
checkpointMetadataTag = TypeTag "LangGraph.Checkpoint.Base.CheckpointMetadata"

-- | The stable serializer tag of 'MetadataValue'.
metadataValueTag :: TypeTag
metadataValueTag = TypeTag "LangGraph.Checkpoint.Base.MetadataValue"

-- | The stable serializer tag of 'ChannelVersion'.
channelVersionTag :: TypeTag
channelVersionTag = TypeTag "LangGraph.Checkpoint.Base.ChannelVersion"

-- | The stable serializer tag of @PendingWrite@.
pendingWriteTag :: TypeTag
pendingWriteTag = TypeTag "LangGraph.Checkpoint.Base.PendingWrite"

-- | A checkpoint serializes as its version, identifier, timestamp, channel
-- values and versions, versions seen and updated channels.
instance SerdeType v => SerdeType (Checkpoint v) where
  serdeTag _ = checkpointTag
  serdeTags _ = Set.insert checkpointTag (serdeTags (Proxy @v))
  serdeEncode checkpoint =
    encodeField (intBytes (checkpointVersion checkpoint))
      <> encodeField (textBytes (unCheckpointId (checkpointId checkpoint)))
      <> encodeField (timeBytes (checkpointTimestamp checkpoint))
      <> encodeMap textBytes serdeEncode (checkpointValues checkpoint)
      <> encodeMap textBytes encodeChannelVersion (checkpointChannelVersions checkpoint)
      <> encodeMap
        textBytes
        (encodeMap textBytes encodeChannelVersion)
        (checkpointVersionsSeen checkpoint)
      <> encodeMaybe (encodeList textBytes) (checkpointUpdatedChannels checkpoint)
  serdeDecode bytes = do
    fields0 <- decodeFields bytes
    (version, fields1) <- decodeField decodeInt fields0
    (identifier, fields2) <- decodeField decodeCheckpointId fields1
    (timestamp, fields3) <- decodeField decodeTime fields2
    (values, fields4) <- decodeMapFields decodeText serdeDecode fields3
    (channelVersions, fields5) <- decodeMapFields decodeText decodeChannelVersion fields4
    (versionsSeen, fields6) <-
      decodeMapFields decodeText (decodeMapPayload decodeText decodeChannelVersion) fields5
    (updatedChannels, fields7) <- decodeMaybeFields (decodeListPayload decodeText) fields6
    if null fields7
      then
        Right
          Checkpoint
            { checkpointVersion = version
            , checkpointId = identifier
            , checkpointTimestamp = timestamp
            , checkpointValues = values
            , checkpointChannelVersions = channelVersions
            , checkpointVersionsSeen = versionsSeen
            , checkpointUpdatedChannels = updatedChannels
            }
      else Left "trailing Checkpoint fields"

-- | Checkpoint metadata serializes as its typed fields and extra values.
instance SerdeType CheckpointMetadata where
  serdeTag _ = checkpointMetadataTag
  serdeEncode = encodeCheckpointMetadata
  serdeDecode = decodeCheckpointMetadata

-- | A metadata value serializes under its constructor's variant name.
instance SerdeType MetadataValue where
  serdeTag _ = metadataValueTag
  serdeEncode = encodeMetadataValue
  serdeDecode = decodeMetadataValue

-- | A channel version serializes under its constructor's variant name.
instance SerdeType ChannelVersion where
  serdeTag _ = channelVersionTag
  serdeEncode = encodeChannelVersion
  serdeDecode = decodeChannelVersion

-- | A pending write serializes as its task identifier, channel and value.
instance SerdeType v => SerdeType (PendingWrite v) where
  serdeTag _ = pendingWriteTag
  serdeTags _ = Set.insert pendingWriteTag (serdeTags (Proxy @v))
  serdeEncode write =
    encodeField (textBytes (pendingTaskId write))
      <> encodeField (textBytes (pendingChannel write))
      <> encodeField (serdeEncode (pendingValue write))
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [taskIdField, channelField, valueField] ->
        PendingWrite
          <$> decodeText taskIdField
          <*> decodeText channelField
          <*> serdeDecode valueField
      _ -> Left "PendingWrite payload must contain exactly three fields"

-- | Encode checkpoint metadata as its fixed fields.
encodeCheckpointMetadata :: CheckpointMetadata -> ByteString
encodeCheckpointMetadata metadata =
  encodeMaybe encodeCheckpointSource (metadataSource metadata)
    <> encodeMaybe intBytes (metadataStep metadata)
    <> encodeMap
      (textBytes . unCheckpointNamespace)
      (textBytes . unCheckpointId)
      (metadataParents metadata)
    <> encodeMaybe textBytes (metadataRunId metadata)
    <> encodeMap
      textBytes
      (encodePair intBytes intBytes)
      (metadataCountersSinceDeltaSnapshot metadata)
    <> encodeMap textBytes encodeMetadataValue (metadataExtra metadata)

-- | Decode checkpoint metadata from its fixed fields.
decodeCheckpointMetadata :: ByteString -> Either Text CheckpointMetadata
decodeCheckpointMetadata bytes = do
  fields0 <- decodeFields bytes
  (source, fields1) <- decodeMaybeFields decodeCheckpointSource fields0
  (step, fields2) <- decodeMaybeFields decodeInt fields1
  (parents, fields3) <-
    decodeMapFields decodeCheckpointNamespace decodeCheckpointId fields2
  (runId, fields4) <- decodeMaybeFields decodeText fields3
  (counters, fields5) <-
    decodeMapFields decodeText (decodePair decodeInt decodeInt) fields4
  (extra, fields6) <- decodeMapFields decodeText decodeMetadataValue fields5
  if null fields6
    then
      Right
        CheckpointMetadata
          { metadataSource = source
          , metadataStep = step
          , metadataParents = parents
          , metadataRunId = runId
          , metadataCountersSinceDeltaSnapshot = counters
          , metadataExtra = extra
          }
    else Left "trailing CheckpointMetadata fields"

-- | Encode one metadata value under its constructor's variant name.
encodeMetadataValue :: MetadataValue -> ByteString
encodeMetadataValue value =
  case value of
    MetaText text -> encodeVariant "text" (textBytes text)
    MetaInt number -> encodeVariant "int" (intBytes number)
    MetaBool boolean -> encodeVariant "bool" (boolBytes boolean)
    MetaDouble number -> encodeVariant "double" (doubleBytes number)
    MetaMap fields -> encodeVariant "map" (encodeMap textBytes encodeMetadataValue fields)
    MetaList values -> encodeVariant "list" (encodeList encodeMetadataValue values)

-- | Decode one metadata value from its constructor's variant name.
decodeMetadataValue :: ByteString -> Either Text MetadataValue
decodeMetadataValue bytes = do
  fields <- decodeFields bytes
  case fields of
    [nameField, payloadField] ->
      case ByteString8.unpack nameField of
        "text" -> MetaText <$> decodeText payloadField
        "int" -> MetaInt <$> decodeInt payloadField
        "bool" -> MetaBool <$> decodeBool payloadField
        "double" -> MetaDouble <$> decodeDouble payloadField
        "map" -> MetaMap <$> decodeMapPayload decodeText decodeMetadataValue payloadField
        "list" -> MetaList <$> decodeListPayload decodeMetadataValue payloadField
        other -> Left ("unknown metadata value: " <> Text.pack other)
    _ -> Left "MetadataValue payload must contain exactly two fields"

-- | Encode one channel version under its constructor's variant name.
encodeChannelVersion :: ChannelVersion -> ByteString
encodeChannelVersion version =
  case version of
    VersionInt number -> encodeVariant "int" (intBytes number)
    VersionFloat number -> encodeVariant "float" (doubleBytes number)
    VersionText text -> encodeVariant "text" (textBytes text)

-- | Decode one channel version from its constructor's variant name.
decodeChannelVersion :: ByteString -> Either Text ChannelVersion
decodeChannelVersion bytes = do
  fields <- decodeFields bytes
  case fields of
    [nameField, payloadField] ->
      case ByteString8.unpack nameField of
        "int" -> VersionInt <$> decodeInt payloadField
        "float" -> VersionFloat <$> decodeDouble payloadField
        "text" -> VersionText <$> decodeText payloadField
        other -> Left ("unknown channel version: " <> Text.pack other)
    _ -> Left "ChannelVersion payload must contain exactly two fields"

-- | Encode a value under a variant name and its payload.
encodeVariant :: ByteString -> ByteString -> ByteString
encodeVariant name payload = encodeField name <> encodeField payload

-- | Encode an optional value as a presence flag and the value.
encodeMaybe :: (a -> ByteString) -> Maybe a -> ByteString
encodeMaybe encode value =
  case value of
    Nothing -> encodeField "0"
    Just present -> encodeField "1" <> encodeField (encode present)

-- | Encode a list as its length and its elements.
encodeList :: (a -> ByteString) -> [a] -> ByteString
encodeList encode values =
  encodeField (countBytes (length values))
    <> mconcat [encodeField (encode value) | value <- values]

-- | Encode a map as its size and its key and value pairs.
encodeMap :: (k -> ByteString) -> (v -> ByteString) -> Map k v -> ByteString
encodeMap encodeKey encodeValue values =
  encodeField (countBytes (Map.size values))
    <> mconcat
      [ encodeField (encodeKey key) <> encodeField (encodeValue value)
      | (key, value) <- Map.toList values
      ]

-- | Encode a pair as two fields.
encodePair :: (a -> ByteString) -> (b -> ByteString) -> (a, b) -> ByteString
encodePair encodeFirst encodeSecond (first, second) =
  encodeField (encodeFirst first) <> encodeField (encodeSecond second)

-- | Decode one field and return it with the remaining fields.
decodeField :: (ByteString -> Either Text a) -> [ByteString] -> Either Text (a, [ByteString])
decodeField decode fields =
  case fields of
    field : rest -> do
      value <- decode field
      Right (value, rest)
    [] -> Left "missing field"

-- | Decode an optional value written by 'encodeMaybe'.
decodeMaybeFields ::
  (ByteString -> Either Text a) ->
  [ByteString] ->
  Either Text (Maybe a, [ByteString])
decodeMaybeFields decode fields =
  case fields of
    flagField : rest ->
      case ByteString8.unpack flagField of
        "0" -> Right (Nothing, rest)
        "1" ->
          case rest of
            valueField : remaining -> do
              value <- decode valueField
              Right (Just value, remaining)
            [] -> Left "truncated optional value"
        _ -> Left "invalid optional value flag"
    [] -> Left "missing optional value flag"

-- | Decode a list written by 'encodeList'.
decodeListFields ::
  (ByteString -> Either Text a) ->
  [ByteString] ->
  Either Text ([a], [ByteString])
decodeListFields decode fields =
  case fields of
    countField : rest -> do
      count <- decodeCount countField
      decodeListElements count rest []
    [] -> Left "missing list length"
  where
    decodeListElements 0 remaining values = Right (reverse values, remaining)
    decodeListElements count (valueField : remaining) values = do
      value <- decode valueField
      decodeListElements (count - 1) remaining (value : values)
    decodeListElements _ [] _ = Left "truncated list"

-- | Decode a map written by 'encodeMap'.
decodeMapFields ::
  Ord k =>
  (ByteString -> Either Text k) ->
  (ByteString -> Either Text v) ->
  [ByteString] ->
  Either Text (Map k v, [ByteString])
decodeMapFields decodeKey decodeValue fields =
  case fields of
    countField : rest -> do
      count <- decodeCount countField
      decodeMapEntries count rest Map.empty
    [] -> Left "missing map size"
  where
    decodeMapEntries 0 remaining values = Right (values, remaining)
    decodeMapEntries count (keyField : valueField : remaining) values = do
      key <- decodeKey keyField
      value <- decodeValue valueField
      decodeMapEntries (count - 1) remaining (Map.insert key value values)
    decodeMapEntries _ _ _ = Left "truncated map"

-- | Decode a payload that holds a list.
decodeListPayload :: (ByteString -> Either Text a) -> ByteString -> Either Text [a]
decodeListPayload decode bytes = do
  fields <- decodeFields bytes
  (values, rest) <- decodeListFields decode fields
  if null rest then Right values else Left "trailing list fields"

-- | Decode a payload that holds a map.
decodeMapPayload ::
  Ord k =>
  (ByteString -> Either Text k) ->
  (ByteString -> Either Text v) ->
  ByteString ->
  Either Text (Map k v)
decodeMapPayload decodeKey decodeValue bytes = do
  fields <- decodeFields bytes
  (values, rest) <- decodeMapFields decodeKey decodeValue fields
  if null rest then Right values else Left "trailing map fields"

-- | Decode a pair written by 'encodePair'.
decodePair ::
  (ByteString -> Either Text a) ->
  (ByteString -> Either Text b) ->
  ByteString ->
  Either Text (a, b)
decodePair decodeFirst decodeSecond bytes = do
  fields <- decodeFields bytes
  case fields of
    [firstField, secondField] ->
      (,) <$> decodeFirst firstField <*> decodeSecond secondField
    _ -> Left "pair payload must contain exactly two fields"

-- | Encode a checkpoint source as its name.
encodeCheckpointSource :: CheckpointSource -> ByteString
encodeCheckpointSource source =
  textBytes $ case source of
    SourceInput -> "input"
    SourceLoop -> "loop"
    SourceUpdate -> "update"
    SourceFork -> "fork"

-- | Decode a checkpoint source from its name.
decodeCheckpointSource :: ByteString -> Either Text CheckpointSource
decodeCheckpointSource bytes = do
  source <- decodeText bytes
  case parseCheckpointSource source of
    Just checkpointSource -> Right checkpointSource
    Nothing -> Left ("unknown checkpoint source: " <> source)

-- | Decode a checkpoint identifier from its text.
decodeCheckpointId :: ByteString -> Either Text CheckpointId
decodeCheckpointId bytes = CheckpointId <$> decodeText bytes

-- | Decode a checkpoint namespace from its text.
decodeCheckpointNamespace :: ByteString -> Either Text CheckpointNamespace
decodeCheckpointNamespace bytes = CheckpointNamespace <$> decodeText bytes

-- | Encode an integer payload.
intBytes :: Int -> ByteString
intBytes = serdeEncode

-- | Decode an integer payload.
decodeInt :: ByteString -> Either Text Int
decodeInt = serdeDecode

-- | Encode a boolean payload.
boolBytes :: Bool -> ByteString
boolBytes = serdeEncode

-- | Decode a boolean payload.
decodeBool :: ByteString -> Either Text Bool
decodeBool = serdeDecode

-- | Encode a floating-point payload.
doubleBytes :: Double -> ByteString
doubleBytes = serdeEncode

-- | Decode a floating-point payload.
decodeDouble :: ByteString -> Either Text Double
decodeDouble = serdeDecode

-- | Encode a text payload.
textBytes :: Text -> ByteString
textBytes = serdeEncode

-- | Decode a text payload.
decodeText :: ByteString -> Either Text Text
decodeText = serdeDecode

-- | Encode a timestamp as its ISO 8601 text.
timeBytes :: UTCTime -> ByteString
timeBytes = ByteString8.pack . show

-- | Decode a timestamp from its ISO 8601 text.
decodeTime :: ByteString -> Either Text UTCTime
decodeTime bytes =
  maybe (Left "invalid timestamp") Right (readMaybe (ByteString8.unpack bytes))

-- | Encode a count as text.
countBytes :: Int -> ByteString
countBytes = ByteString8.pack . show

-- | Decode a count from its text.
decodeCount :: ByteString -> Either Text Int
decodeCount bytes =
  maybe (Left "invalid count") Right (readMaybe (ByteString8.unpack bytes))
