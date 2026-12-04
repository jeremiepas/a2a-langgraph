-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}

-- | The in-memory checkpoint saver.
module LangGraph.Checkpoint.Memory
  ( Blob (..)
  , StoredCheckpoint (..)
  , StoredWrite (..)
  , MemoryState (..)
  , MemorySaver (..)
  , newMemorySaver
  , memoryCheckpointSaver
  ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import qualified Data.List as List
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import LangGraph.Checkpoint.Base
  ( ChannelVersion (..)
  , ChannelVersions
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
  , checkpointNamespace
  , getCheckpointMetadata
  , writesIdxMap
  , writesSortKey
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeError
  , SerdeType
  , TypeTag (..)
  , TypedValue (..)
  , dumpsTyped
  , loadsTyped
  , withAllowedTags
  )
import System.Random (randomRIO)
import Text.Read (readMaybe)

-- | A channel blob: either a stored value or the empty marker that records a
-- channel with no value at this version.
data Blob
  = -- | The channel had no value at this version.
    BlobEmpty
  | -- | The channel value, serialized under its type tag.
    BlobValue !TypedValue
  deriving stock (Eq, Show)

-- | A stored checkpoint: the serialized checkpoint (without its channel
-- values), its serialized metadata and the identifier of its parent.
data StoredCheckpoint = StoredCheckpoint
  { -- | The serialized checkpoint.
    storedCheckpoint :: !TypedValue
  , -- | The serialized checkpoint metadata.
    storedMetadata :: !TypedValue
  , -- | The identifier of the parent checkpoint, when the write named one.
    storedParent :: !(Maybe CheckpointId)
  }
  deriving stock (Eq, Show)

-- | A stored intermediate write: the task identifier, channel, task path and
-- serialized value. The write's index is its key in the write map.
data StoredWrite = StoredWrite
  { -- | The identifier of the task that produced the write.
    storedTaskId :: !Text
  , -- | The channel the write targets.
    storedChannel :: !Text
  , -- | The task path the write belongs to, or the empty path.
    storedTaskPath :: !Text
  , -- | The serialized value of the write.
    storedValue :: !TypedValue
  }
  deriving stock (Eq, Show)

-- | The complete state of an in-memory saver.
--
-- Checkpoints are keyed by thread, namespace and checkpoint identifier;
-- channel blobs by thread, namespace, channel and version; and writes by
-- thread, namespace, checkpoint identifier and the pair of task identifier
-- and index.
data MemoryState = MemoryState
  { -- | The checkpoints, keyed by thread, namespace and identifier.
    stateCheckpoints ::
      Map ThreadId (Map CheckpointNamespace (Map CheckpointId StoredCheckpoint))
  , -- | The pending writes, keyed by thread, namespace and checkpoint, then by
    -- task identifier and index.
    stateWrites ::
      Map
        (ThreadId, CheckpointNamespace, CheckpointId)
        (Map (Text, Int) StoredWrite)
  , -- | The channel blobs, keyed by thread, namespace, channel and version.
    stateBlobs :: Map (ThreadId, CheckpointNamespace, Text, ChannelVersion) Blob
  }
  deriving stock (Eq, Show)

-- | The in-memory saver: its serializer configuration and the single
-- transaction variable that holds every checkpoint, write and blob.
data MemorySaver = MemorySaver
  { -- | The serializer configuration reads and writes use.
    memorySerde :: !SerdeConfig
  , -- | The single state variable shared by every operation of the saver.
    memoryState :: !(TVar MemoryState)
  }

-- | Create an empty in-memory saver that serializes with the given
-- configuration.
--
-- The configuration must accept the checkpoint envelope and pending-write
-- tags; 'LangGraph.Checkpoint.Base.checkpointSerdeConfig' is the usual choice.
-- A configuration that only accepts channel value types stores checkpoints
-- that fail to read back.
newMemorySaver :: SerdeConfig -> IO MemorySaver
newMemorySaver serde = do
  state <- newTVarIO emptyMemoryState
  pure MemorySaver {memorySerde = serde, memoryState = state}

-- | Expose an in-memory saver as the blocking 'IO' checkpoint saver record.
--
-- Every operation runs against the saver's one 'TVar', so a read-modify-write
-- across checkpoints, writes and blobs is atomic.
memoryCheckpointSaver :: forall v. SerdeType v => MemorySaver -> CheckpointSaver v
memoryCheckpointSaver saver =
  CheckpointSaver
    { saverSerde = memorySerde saver
    , saverWithAllowlist = \extraTags ->
        memoryCheckpointSaver
          saver {memorySerde = withAllowedTags extraTags (memorySerde saver)}
    , saverGetTuple = \config ->
        getTupleP (memorySerde saver) config <$> readTVarIO (memoryState saver)
    , saverList = \config metadataFilter before limit ->
        listP (memorySerde saver) config metadataFilter before limit
          <$> readTVarIO (memoryState saver)
    , saverPut = \config checkpoint metadata newVersions -> do
        atomically $
          modifyTVar'
            (memoryState saver)
            (putP (memorySerde saver) config checkpoint metadata newVersions)
        pure (Right (storedConfig config checkpoint))
    , saverPutWrites = \config writes taskId taskPath ->
        atomically $ do
          state <- readTVar (memoryState saver)
          case putWritesP (memorySerde saver) config writes taskId taskPath state of
            Left failure -> pure (Left failure)
            Right updated -> writeTVar (memoryState saver) updated >> pure (Right ())
    , saverDeleteThread = \thread -> do
        atomically $ modifyTVar' (memoryState saver) (deleteThreadP thread)
        pure (Right ())
    , saverDeleteForRuns = \runs ->
        atomically $ do
          state <- readTVar (memoryState saver)
          case deleteForRunsP (memorySerde saver) runs state of
            Left failure -> pure (Left failure)
            Right updated -> writeTVar (memoryState saver) updated >> pure (Right ())
    , saverCopyThread = \source target -> do
        atomically $ modifyTVar' (memoryState saver) (copyThreadP source target)
        pure (Right ())
    , saverPrune = \threads strategy ->
        atomically $ do
          state <- readTVar (memoryState saver)
          case pruneP (memorySerde saver) threads strategy state of
            Left failure -> pure (Left failure)
            Right updated -> writeTVar (memoryState saver) updated >> pure (Right ())
    , saverNextVersion = \current -> do
        fraction <- randomRIO (0, 10 ^ (16 :: Int) - 1 :: Integer)
        pure (Right (memoryNextVersion fraction current))
    , saverDeltaHistory = \config channels ->
        deltaHistoryP (memorySerde saver) config channels
          <$> readTVarIO (memoryState saver)
    }

-- | The empty state of a fresh in-memory saver.
emptyMemoryState :: MemoryState
emptyMemoryState =
  MemoryState
    { stateCheckpoints = Map.empty
    , stateWrites = Map.empty
    , stateBlobs = Map.empty
    }

-- | The configuration that names a stored checkpoint.
storedConfig :: CheckpointConfig -> Checkpoint v -> CheckpointConfig
storedConfig config checkpoint =
  namedConfig
    (configThreadId config)
    (checkpointNamespace config)
    (Just (checkpointId checkpoint))

-- | A configuration that names a thread, namespace and optional checkpoint and
-- carries no metadata values.
namedConfig ::
  ThreadId ->
  CheckpointNamespace ->
  Maybe CheckpointId ->
  CheckpointConfig
namedConfig thread namespace checkpoint =
  CheckpointConfig
    { configThreadId = thread
    , configNamespace = Just namespace
    , configCheckpoint = checkpoint
    , configMetadata = Map.empty
    , configExtra = Map.empty
    }

-- | Read the checkpoint addressed by a configuration.
getTupleP ::
  SerdeType v =>
  SerdeConfig ->
  CheckpointConfig ->
  MemoryState ->
  Either SaverError (Maybe (CheckpointTuple v))
getTupleP serde config state =
  case selected of
    Nothing -> Right Nothing
    Just (checkpoint, stored) ->
      Just <$> buildTuple serde thread namespace checkpoint stored state
  where
    thread = configThreadId config
    namespace = checkpointNamespace config
    checkpoints =
      Map.findWithDefault
        Map.empty
        namespace
        (Map.findWithDefault Map.empty thread (stateCheckpoints state))
    selected =
      case configCheckpoint config of
        Just checkpoint ->
          fmap (\stored -> (checkpoint, stored)) (Map.lookup checkpoint checkpoints)
        Nothing -> Map.lookupMax checkpoints

-- | Build a checkpoint tuple from a stored checkpoint and the surrounding
-- state.
buildTuple ::
  forall v.
  SerdeType v =>
  SerdeConfig ->
  ThreadId ->
  CheckpointNamespace ->
  CheckpointId ->
  StoredCheckpoint ->
  MemoryState ->
  Either SaverError (CheckpointTuple v)
buildTuple serde thread namespace checkpoint stored state = do
  checkpointValue <-
    liftSerde (loadsTyped serde (storedCheckpoint stored)) ::
      Either SaverError (Checkpoint v)
  metadata <- liftSerde (loadsTyped serde (storedMetadata stored))
  values <-
    loadBlobs serde thread namespace (checkpointChannelVersions checkpointValue) state
  writes <- orderedWrites serde thread namespace checkpoint state
  let parent = fmap (\parentId -> namedConfig thread namespace (Just parentId)) (storedParent stored)
  pure
    CheckpointTuple
      { tupleConfig = namedConfig thread namespace (Just checkpoint)
      , tupleCheckpoint = checkpointValue {checkpointValues = values}
      , tupleMetadata = metadata
      , tupleParentConfig = parent
      , tuplePendingWrites = Just writes
      }

-- | Assemble channel values from the blobs named by the channel versions. An
-- empty marker and a version without a blob are omitted.
loadBlobs ::
  SerdeType v =>
  SerdeConfig ->
  ThreadId ->
  CheckpointNamespace ->
  ChannelVersions ->
  MemoryState ->
  Either SaverError (Map Text v)
loadBlobs serde thread namespace versions state =
  fmap Map.fromList
    . fmap catMaybes
    . traverse loadBlob
    $ Map.toList versions
  where
    loadBlob (channel, version) =
      case Map.lookup (thread, namespace, channel, version) (stateBlobs state) of
        Nothing -> Right Nothing
        Just BlobEmpty -> Right Nothing
        Just (BlobValue typed) -> do
          value <- liftSerde (loadsTyped serde typed)
          pure (Just (channel, value))

-- | The pending writes of a checkpoint, ordered by task path, task identifier
-- and index.
orderedWrites ::
  SerdeType v =>
  SerdeConfig ->
  ThreadId ->
  CheckpointNamespace ->
  CheckpointId ->
  MemoryState ->
  Either SaverError [PendingWrite v]
orderedWrites serde thread namespace checkpoint state =
  traverse decodeWrite ordered
  where
    stored =
      Map.findWithDefault
        Map.empty
        (thread, namespace, checkpoint)
        (stateWrites state)
    ordered =
      List.sortOn
        (\((taskId, index), write) -> writesSortKey (storedTaskPath write) taskId index)
        (Map.toList stored)
    decodeWrite (_, write) = do
      value <- liftSerde (loadsTyped serde (storedValue write))
      pure
        PendingWrite
          { pendingTaskId = storedTaskId write
          , pendingChannel = storedChannel write
          , pendingValue = value
          }

-- | List checkpoint tuples, newest first within each namespace, applying the
-- optional base configuration, metadata filter, @before@ cursor and limit.
listP ::
  SerdeType v =>
  SerdeConfig ->
  Maybe CheckpointConfig ->
  Map Text MetadataValue ->
  Maybe CheckpointConfig ->
  Maybe Int ->
  MemoryState ->
  Either SaverError [CheckpointTuple v]
listP serde config metadataFilter before limit state = do
  tuples <- fmap concat (traverse listThread threadIds)
  pure $
    case limit of
      Nothing -> tuples
      Just count -> applyLimit count tuples
  where
    threadIds =
      case config of
        Just base -> [configThreadId base]
        Nothing -> Map.keys (stateCheckpoints state)
    namespaceFilter = config >>= configNamespace
    checkpointFilter = config >>= configCheckpoint
    beforeCheckpoint = before >>= configCheckpoint
    listThread thread =
      fmap concat
        . traverse (listNamespace thread)
        $ selectedNamespaces thread
    selectedNamespaces thread =
      case namespaceFilter of
        Just namespace ->
          [ (namespace, checkpoints)
          | (namespace', checkpoints) <-
              Map.toList (Map.findWithDefault Map.empty thread (stateCheckpoints state))
          , namespace' == namespace
          ]
        Nothing ->
          Map.toList (Map.findWithDefault Map.empty thread (stateCheckpoints state))
    listNamespace thread (namespace, checkpoints) =
      fmap catMaybes
        . traverse (listCheckpoint thread namespace)
        . reverse
        . Map.toList
        $ checkpoints
    listCheckpoint thread namespace (checkpoint, stored)
      | maybe False (/= checkpoint) checkpointFilter = pure Nothing
      | maybe False (<= checkpoint) beforeCheckpoint = pure Nothing
      | otherwise = do
          metadata <- liftSerde (loadsTyped serde (storedMetadata stored))
          if metadataMatches metadataFilter metadata
            then Just <$> buildTuple serde thread namespace checkpoint stored state
            else pure Nothing

-- | Apply a list limit; a limit of zero or less returns no tuple.
applyLimit :: Int -> [a] -> [a]
applyLimit limit values
  | limit <= 0 = []
  | otherwise = take limit values

-- | Whether every requested metadata key has the requested value.
metadataMatches :: Map Text MetadataValue -> CheckpointMetadata -> Bool
metadataMatches query metadata =
  all
    (\(key, value) -> metadataLookup key metadata == Just value)
    (Map.toList query)

-- | Look up one metadata key, including the typed fields.
metadataLookup :: Text -> CheckpointMetadata -> Maybe MetadataValue
metadataLookup key metadata =
  case key of
    "source" -> MetaText . sourceText <$> metadataSource metadata
    "step" -> MetaInt <$> metadataStep metadata
    "run_id" -> MetaText <$> metadataRunId metadata
    "parents" ->
      Just
        . MetaMap
        . Map.fromList
        $ [ (unCheckpointNamespace parentNamespace, MetaText (unCheckpointId parentCheckpoint))
          | (parentNamespace, parentCheckpoint) <- Map.toList (metadataParents metadata)
          ]
    "counters_since_delta_snapshot" ->
      Just
        . MetaMap
        . Map.map (\(updates, supersteps) -> MetaList [MetaInt updates, MetaInt supersteps])
        $ metadataCountersSinceDeltaSnapshot metadata
    _ -> Map.lookup key (metadataExtra metadata)

-- | The text of a checkpoint source.
sourceText :: CheckpointSource -> Text
sourceText source =
  case source of
    SourceInput -> "input"
    SourceLoop -> "loop"
    SourceUpdate -> "update"
    SourceFork -> "fork"

-- | Store a checkpoint, its new-version blobs and its parent link.
putP ::
  forall v.
  SerdeType v =>
  SerdeConfig ->
  CheckpointConfig ->
  Checkpoint v ->
  CheckpointMetadata ->
  ChannelVersions ->
  MemoryState ->
  MemoryState
putP _ config checkpoint metadata newVersions state =
  state
    { stateCheckpoints =
        insertCheckpoint
          (configThreadId config)
          (checkpointNamespace config)
          (checkpointId checkpoint)
          stored
          (stateCheckpoints state)
    , stateBlobs =
        List.foldl'
          (\blobs (key, blob) -> Map.insert key blob blobs)
          (stateBlobs state)
          newBlobs
    }
  where
    values = checkpointValues checkpoint
    stored =
      StoredCheckpoint
        { storedCheckpoint =
            dumpsTyped (checkpoint {checkpointValues = Map.empty} :: Checkpoint v)
        , storedMetadata = dumpsTyped (getCheckpointMetadata config metadata)
        , storedParent = configCheckpoint config
        }
    newBlobs =
      [ ( (configThreadId config, checkpointNamespace config, channel, version)
        , maybe BlobEmpty (BlobValue . dumpsTyped) (Map.lookup channel values)
        )
      | (channel, version) <- Map.toList newVersions
      ]

-- | Insert a checkpoint into the nested state map.
insertCheckpoint ::
  ThreadId ->
  CheckpointNamespace ->
  CheckpointId ->
  StoredCheckpoint ->
  Map ThreadId (Map CheckpointNamespace (Map CheckpointId StoredCheckpoint)) ->
  Map ThreadId (Map CheckpointNamespace (Map CheckpointId StoredCheckpoint))
insertCheckpoint thread namespace checkpoint stored checkpoints =
  Map.insert
    thread
    ( Map.insert
        namespace
        (Map.insert checkpoint stored namespaceCheckpoints)
        threadCheckpoints
    )
    checkpoints
  where
    threadCheckpoints = Map.findWithDefault Map.empty thread checkpoints
    namespaceCheckpoints = Map.findWithDefault Map.empty namespace threadCheckpoints

-- | Store the writes of one call, applying the special-channel indices and the
-- idempotence rule for repeated non-negative indices.
putWritesP ::
  SerdeType v =>
  SerdeConfig ->
  CheckpointConfig ->
  [(Text, v)] ->
  Text ->
  Text ->
  MemoryState ->
  Either SaverError MemoryState
putWritesP _ config writes taskId taskPath state =
  case configCheckpoint config of
    Nothing -> Left (SaverUnsupported "putWrites requires a checkpoint identifier")
    Just checkpoint ->
      let key = (configThreadId config, checkpointNamespace config, checkpoint)
          existing = Map.findWithDefault Map.empty key (stateWrites state)
          updated = fst (List.foldl' addWrite (existing, 0) writes)
          writes' =
            if Map.null updated
              then Map.delete key (stateWrites state)
              else Map.insert key updated (stateWrites state)
       in Right state {stateWrites = writes'}
  where
    addWrite (stored, index) (channel, value) =
      let writeIndex = Map.findWithDefault index channel writesIdxMap
          innerKey = (taskId, writeIndex)
          kept
            | writeIndex >= 0 && Map.member innerKey stored = stored
            | otherwise =
                Map.insert
                  innerKey
                  StoredWrite
                    { storedTaskId = taskId
                    , storedChannel = channel
                    , storedTaskPath = taskPath
                    , storedValue = dumpsTyped value
                    }
                  stored
       in (kept, index + 1)

-- | Delete every checkpoint, write and blob of a thread.
deleteThreadP :: ThreadId -> MemoryState -> MemoryState
deleteThreadP thread state =
  state
    { stateCheckpoints = Map.delete thread (stateCheckpoints state)
    , stateWrites =
        Map.filterWithKey (\(owner, _, _) _ -> owner /= thread) (stateWrites state)
    , stateBlobs =
        Map.filterWithKey (\(owner, _, _, _) _ -> owner /= thread) (stateBlobs state)
    }

-- | Delete the checkpoints whose metadata names one of the given runs, and
-- their writes, across every namespace. An empty list or a list of unknown run
-- identifiers is a no-operation; channel blobs are left for later collection.
deleteForRunsP ::
  SerdeConfig ->
  [Text] ->
  MemoryState ->
  Either SaverError MemoryState
deleteForRunsP _ [] state = Right state
deleteForRunsP serde runs state = do
  removed <- fmap catMaybes (traverse checkpointRun (checkpointKeys state))
  pure
    state
      { stateCheckpoints =
          List.foldl' (flip deleteCheckpoint) (stateCheckpoints state) removed
      , stateWrites =
          List.foldl' (flip Map.delete) (stateWrites state) removed
      }
  where
    checkpointRun key@(thread, namespace, checkpoint) = do
      case Map.lookup checkpoint =<< Map.lookup namespace =<< Map.lookup thread (stateCheckpoints state) of
        Nothing -> Right Nothing
        Just stored -> do
          metadata <- liftSerde (loadsTyped serde (storedMetadata stored))
          pure $
            if maybe False (`elem` runs) (metadataRunId metadata)
              then Just key
              else Nothing

-- | Every checkpoint key in the state.
checkpointKeys :: MemoryState -> [(ThreadId, CheckpointNamespace, CheckpointId)]
checkpointKeys state =
  [ (thread, namespace, checkpoint)
  | (thread, namespaces) <- Map.toList (stateCheckpoints state)
  , (namespace, checkpoints) <- Map.toList namespaces
  , checkpoint <- Map.keys checkpoints
  ]

-- | Delete one checkpoint from the nested state map.
deleteCheckpoint ::
  (ThreadId, CheckpointNamespace, CheckpointId) ->
  Map ThreadId (Map CheckpointNamespace (Map CheckpointId StoredCheckpoint)) ->
  Map ThreadId (Map CheckpointNamespace (Map CheckpointId StoredCheckpoint))
deleteCheckpoint (thread, namespace, checkpoint) checkpoints =
  Map.update updateThread thread checkpoints
  where
    updateThread namespaces =
      Just (Map.update updateNamespace namespace namespaces)
    updateNamespace checkpoints' =
      Just (Map.delete checkpoint checkpoints')

-- | Copy every checkpoint, write and blob of the source thread to the target
-- thread, preserving identifiers, namespaces, parents and metadata values.
copyThreadP :: ThreadId -> ThreadId -> MemoryState -> MemoryState
copyThreadP source target state =
  state
    { stateCheckpoints =
        Map.insert
          target
          (Map.unionWith Map.union sourceCheckpoints targetCheckpoints)
          (stateCheckpoints state)
    , stateWrites =
        Map.unionWith Map.union remappedWrites (stateWrites state)
    , stateBlobs =
        Map.union remappedBlobs (stateBlobs state)
    }
  where
    sourceCheckpoints = Map.findWithDefault Map.empty source (stateCheckpoints state)
    targetCheckpoints = Map.findWithDefault Map.empty target (stateCheckpoints state)
    remappedWrites =
      Map.fromList
        [ ((target, namespace, checkpoint), writes)
        | ((owner, namespace, checkpoint), writes) <- Map.toList (stateWrites state)
        , owner == source
        ]
    remappedBlobs =
      Map.fromList
        [ ((target, namespace, channel, version), blob)
        | ((owner, namespace, channel, version), blob) <- Map.toList (stateBlobs state)
        , owner == source
        ]

-- | Prune the listed threads with the given strategy.
pruneP ::
  SerdeConfig ->
  [ThreadId] ->
  PruneStrategy ->
  MemoryState ->
  Either SaverError MemoryState
pruneP _ [] _ state = Right state
pruneP _ threads DeleteAll state =
  Right
    state
      { stateCheckpoints =
          List.foldl' (flip Map.delete) (stateCheckpoints state) threads
      , stateWrites =
          Map.filterWithKey (\(owner, _, _) _ -> owner `notElem` threads) (stateWrites state)
      }
pruneP serde threads KeepLatest state = do
  kept <- fmap Set.fromList (fmap concat (traverse keepLatest (threadTargets state threads)))
  pure
    state
      { stateCheckpoints =
          Map.mapWithKey
            (\thread namespaces ->
              if thread `elem` threads
                then
                  Map.mapWithKey
                    (\namespace checkpoints ->
                      Map.filterWithKey
                        (\checkpoint _ -> Set.member (thread, namespace, checkpoint) kept)
                        checkpoints
                    )
                    namespaces
                else namespaces
            )
            (stateCheckpoints state)
      , stateWrites =
          Map.filterWithKey
            (\(thread, namespace, checkpoint) _ ->
              thread `notElem` threads
                || Set.member (thread, namespace, checkpoint) kept
            )
            (stateWrites state)
      }
  where
    keepLatest (thread, namespace) = do
      case Map.lookupMax (Map.findWithDefault Map.empty namespace (Map.findWithDefault Map.empty thread (stateCheckpoints state))) of
        Nothing -> Right []
        Just (latest, _) -> keepLatestChain serde state thread namespace latest

-- | The thread and namespace pairs that a pruning pass has to inspect.
threadTargets :: MemoryState -> [ThreadId] -> [(ThreadId, CheckpointNamespace)]
threadTargets state threads =
  [ (thread, namespace)
  | thread <- threads
  , namespace <- Map.keys (Map.findWithDefault Map.empty thread (stateCheckpoints state))
  ]

-- | The checkpoints a @keep_latest@ pass must keep for one namespace: the
-- latest checkpoint and, for every delta channel, the ancestors needed to
-- reach the nearest delta snapshot, or the whole chain when no snapshot
-- exists.
keepLatestChain ::
  SerdeConfig ->
  MemoryState ->
  ThreadId ->
  CheckpointNamespace ->
  CheckpointId ->
  Either SaverError [(ThreadId, CheckpointNamespace, CheckpointId)]
keepLatestChain serde state thread namespace latest = do
  let chain = parentChain state thread namespace latest
  channels <- deltaChannelsIn serde state thread namespace chain
  if Set.null channels
    then Right [key latest]
    else do
      required <-
        fmap concat
          . traverse
            (\channel -> deltaAncestors serde state thread namespace channel chain)
          $ Set.toList channels
      pure (key latest : required)
  where
    key checkpoint = (thread, namespace, checkpoint)

-- | The delta channels of a checkpoint chain: every channel named by a
-- checkpoint's delta counters and every channel whose stored value at a
-- checkpoint is a delta snapshot.
deltaChannelsIn ::
  SerdeConfig ->
  MemoryState ->
  ThreadId ->
  CheckpointNamespace ->
  [(CheckpointId, StoredCheckpoint)] ->
  Either SaverError (Set Text)
deltaChannelsIn serde state thread namespace =
  fmap Set.unions . traverse channelsAt
  where
    channelsAt (_, stored) = do
      checkpoint <-
        liftSerde (loadsTyped serde (storedCheckpoint stored)) ::
          Either SaverError (Checkpoint Text)
      metadata <- liftSerde (loadsTyped serde (storedMetadata stored))
      let snapshots =
            Set.fromList
              [ channel
              | (channel, version) <- Map.toList (checkpointChannelVersions checkpoint)
              , isDeltaSnapshotBlob state thread namespace channel version
              ]
          counters = Map.keysSet (metadataCountersSinceDeltaSnapshot metadata)
      pure (Set.union snapshots counters)

-- | The stored checkpoints from the given checkpoint back to the root, newest
-- first.
parentChain ::
  MemoryState ->
  ThreadId ->
  CheckpointNamespace ->
  CheckpointId ->
  [(CheckpointId, StoredCheckpoint)]
parentChain state thread namespace start =
  case Map.lookup start checkpoints of
    Nothing -> []
    Just stored -> (start, stored) : walk (storedParent stored)
  where
    checkpoints =
      Map.findWithDefault
        Map.empty
        namespace
        (Map.findWithDefault Map.empty thread (stateCheckpoints state))
    walk Nothing = []
    walk (Just parent) =
      case Map.lookup parent checkpoints of
        Nothing -> []
        Just stored -> (parent, stored) : walk (storedParent stored)

-- | The checkpoints from the latest down to the nearest delta snapshot of one
-- channel, or the whole chain when no snapshot exists.
deltaAncestors ::
  SerdeConfig ->
  MemoryState ->
  ThreadId ->
  CheckpointNamespace ->
  Text ->
  [(CheckpointId, StoredCheckpoint)] ->
  Either SaverError [(ThreadId, CheckpointNamespace, CheckpointId)]
deltaAncestors serde state thread namespace channel chain = go [] chain
  where
    go _ [] = Right [(thread, namespace, checkpoint) | (checkpoint, _) <- chain]
    go seen ((checkpoint, stored) : rest) = do
      value <-
        liftSerde (loadsTyped serde (storedCheckpoint stored)) ::
          Either SaverError (Checkpoint Text)
      let here = (thread, namespace, checkpoint)
          snapshot =
            case Map.lookup channel (checkpointChannelVersions value) of
              Nothing -> False
              Just version -> isDeltaSnapshotBlob state thread namespace channel version
      if snapshot
        then Right (reverse (here : seen))
        else go (here : seen) rest

-- | Whether a blob is a stored delta snapshot.
isDeltaSnapshotBlob ::
  MemoryState ->
  ThreadId ->
  CheckpointNamespace ->
  Text ->
  ChannelVersion ->
  Bool
isDeltaSnapshotBlob state thread namespace channel version =
  case Map.lookup (thread, namespace, channel, version) (stateBlobs state) of
    Just (BlobValue typed) ->
      typedTag typed == TypeTag "LangGraph.Checkpoint.Serde.Types.DeltaSnapshot"
    _ -> False

-- | The in-memory next channel version: a 32-digit integer part and a 16-digit
-- random fraction.
memoryNextVersion :: Integer -> Maybe ChannelVersion -> ChannelVersion
memoryNextVersion fraction current =
  VersionText
    ( Text.justifyRight 32 '0' (Text.pack (show (currentInteger + 1)))
        <> "."
        <> Text.justifyRight 16 '0' (Text.pack (show fraction))
    )
  where
    currentInteger =
      case current of
        Nothing -> 0
        Just (VersionInt number) -> number
        Just (VersionFloat number) -> truncate number
        Just (VersionText text) ->
          case readMaybe (Text.unpack (Text.takeWhile (/= '.') text)) of
            Just number -> number
            Nothing -> 0

-- | Return the delta history of each requested channel for the target
-- checkpoint.
--
-- The parent chain is walked once, newest ancestor first, and the target's own
-- writes are excluded. Each channel terminates independently at the nearest
-- ancestor whose channel blob is non-empty; that blob is the channel's seed,
-- whether it is a delta snapshot or a plain pre-delta value. The seed
-- ancestor's own writes are collected because they produce its child
-- checkpoint, while writes at older checkpoints are subsumed by the seed and
-- never reached. Within one ancestor the writes follow 'writesSortKey' (task
-- path, then task identifier, then index), so pathless writes come first and
-- parallel tasks replay in task-path order; the per-ancestor lists are
-- concatenated oldest first.
deltaHistoryP ::
  forall v.
  SerdeType v =>
  SerdeConfig ->
  CheckpointConfig ->
  [Text] ->
  MemoryState ->
  Either SaverError (Map Text (DeltaChannelHistory v))
deltaHistoryP _ _ [] _ = Right Map.empty
deltaHistoryP serde config channels state = do
  let thread = configThreadId config
      namespace = checkpointNamespace config
      checkpoints =
        Map.findWithDefault
          Map.empty
          namespace
          (Map.findWithDefault Map.empty thread (stateCheckpoints state))
      target =
        case configCheckpoint config of
          Just checkpoint -> Just checkpoint
          Nothing -> fst <$> Map.lookupMax checkpoints
      chain =
        case target >>= (\checkpoint -> checkpoints Map.!? checkpoint) of
          Nothing -> []
          Just stored ->
            maybe [] (parentChain state thread namespace) (storedParent stored)
  (writes, seeds) <-
    walk chain (Map.fromList [(channel, []) | channel <- channels]) Map.empty (Set.fromList channels)
  pure
    ( Map.fromList
        [ ( channel
          , DeltaChannelHistory
              { deltaHistoryWrites = Map.findWithDefault [] channel writes
              , deltaHistorySeed = Map.lookup channel seeds
              }
          )
        | channel <- channels
        ]
    )
  where
    walk [] writes seeds _ = Right (writes, seeds)
    walk ((checkpoint, stored) : rest) writes seeds remaining
      | Set.null remaining = Right (writes, seeds)
      | otherwise = do
          checkpointValue <-
            liftSerde (loadsTyped serde (storedCheckpoint stored)) ::
              Either SaverError (Checkpoint Text)
          seedPairs <-
            fmap catMaybes (traverse (seedAt checkpointValue) (Set.toList remaining))
          writesAtCheckpoint <-
            orderedWrites
              serde
              (configThreadId config)
              (checkpointNamespace config)
              checkpoint
              state
          let hereWrites =
                filter (\write -> Set.member (pendingChannel write) remaining) writesAtCheckpoint
              hereMap =
                List.foldl'
                  (\acc write ->
                    Map.insertWith
                      (\new old -> old <> new)
                      (pendingChannel write)
                      [write]
                      acc
                  )
                  Map.empty
                  hereWrites
              -- The walk visits ancestors newest first, so @hereMap@ is the
              -- older checkpoint and @writes@ holds the newer checkpoints.
              collected = Map.unionWith (\older newer -> older <> newer) hereMap writes
              terminated = map fst seedPairs
              seeds' =
                List.foldl'
                  (\acc (channel, value) -> Map.insert channel value acc)
                  seeds
                  seedPairs
              remaining' = List.foldl' (flip Set.delete) remaining terminated
          walk rest collected seeds' remaining'
    seedAt checkpointValue channel =
      case Map.lookup channel (checkpointChannelVersions checkpointValue) of
        Nothing -> Right Nothing
        Just version ->
          case Map.lookup (configThreadId config, checkpointNamespace config, channel, version) (stateBlobs state) of
            Just (BlobValue typed) -> do
              value <- liftSerde (loadsTyped serde typed) :: Either SaverError v
              pure (Just (channel, value))
            _ -> Right Nothing

-- | Convert a serializer failure into a saver failure.
liftSerde :: Either SerdeError a -> Either SaverError a
liftSerde = either (Left . SaverDecode) Right
