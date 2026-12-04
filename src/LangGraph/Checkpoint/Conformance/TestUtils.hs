-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | Builders and comparison helpers shared by the conformance checks.
module LangGraph.Checkpoint.Conformance.TestUtils
  ( -- * Checkpoints
    generateCheckpoint

    -- * Configurations
  , generateConfig

    -- * Metadata
  , generateMetadata

    -- * Storing checkpoints
  , putTestCheckpoint
  , putTestCheckpoints

    -- * Delta chains
  , buildDeltaChain

    -- * Comparisons
  , compareCheckpoint
  , compareTuple
  ) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (getCurrentTime)
import LangGraph.Checkpoint.Base
  ( ChannelVersion (VersionInt)
  , ChannelVersions
  , Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , MetadataValue (..)
  , SaverError
  , ThreadId (..)
  , checkpointNamespace
  )
import LangGraph.Checkpoint.Conformance.Value (ConformanceValue (valueInt))
import LangGraph.Checkpoint.Id (newCheckpointId)

-- | Build a well-formed checkpoint.
--
-- The checkpoint always has version @1@. A given identifier is kept; without
-- one a fresh identifier is generated. The timestamp is the current time and
-- every map that the caller does not supply is empty.
generateCheckpoint ::
  Maybe CheckpointId ->
  Maybe (Map Text v) ->
  Maybe ChannelVersions ->
  Maybe (Map Text ChannelVersions) ->
  IO (Checkpoint v)
generateCheckpoint checkpointIdentifier values versions versionsSeen = do
  identifier <- maybe (newCheckpointId Nothing) pure checkpointIdentifier
  timestamp <- getCurrentTime
  pure
    Checkpoint
      { checkpointVersion = 1
      , checkpointId = identifier
      , checkpointTimestamp = timestamp
      , checkpointValues = maybe Map.empty id values
      , checkpointChannelVersions = maybe Map.empty id versions
      , checkpointVersionsSeen = maybe Map.empty id versionsSeen
      , checkpointUpdatedChannels = Nothing
      }

-- | Build a configuration for a thread, namespace and optional checkpoint.
--
-- A given thread identifier is kept; without one a fresh identifier is
-- generated. The namespace is the given one, or the empty namespace when none
-- is given. The checkpoint identifier is present exactly when one is given.
generateConfig ::
  Maybe ThreadId ->
  Maybe CheckpointNamespace ->
  Maybe CheckpointId ->
  IO CheckpointConfig
generateConfig threadIdentifier namespace checkpointIdentifier = do
  thread <- maybe generatedThread pure threadIdentifier
  pure
    CheckpointConfig
      { configThreadId = thread
      , configNamespace = Just (maybe (CheckpointNamespace "") id namespace)
      , configCheckpoint = checkpointIdentifier
      , configMetadata = Map.empty
      , configExtra = Map.empty
      }

-- | Generate a thread identifier from a fresh checkpoint identifier.
generatedThread :: IO ThreadId
generatedThread = do
  CheckpointId identifier <- newCheckpointId Nothing
  pure (ThreadId identifier)

-- | Build checkpoint metadata.
--
-- The metadata has source @loop@, step @0@ and no parents. Extra keys are
-- stored in 'metadataExtra'; the reserved keys @source@, @step@, @parents@ and
-- @run_id@ are written to their typed fields instead, so an extra key overrides
-- the default of the same name.
generateMetadata :: Map Text MetadataValue -> CheckpointMetadata
generateMetadata extra =
  foldl addEntry defaults (Map.toList extra)
  where
    defaults =
      CheckpointMetadata
        { metadataSource = Just SourceLoop
        , metadataStep = Just 0
        , metadataParents = Map.empty
        , metadataRunId = Nothing
        , metadataCountersSinceDeltaSnapshot = Map.empty
        , metadataExtra = Map.empty
        }

-- | Apply one extra metadata entry to its typed field or to the extra map.
addEntry :: CheckpointMetadata -> (Text, MetadataValue) -> CheckpointMetadata
addEntry metadata (key, value) =
  case (key, value) of
    ("source", MetaText source) ->
      case parseSource source of
        Just checkpointSource ->
          metadata {metadataSource = Just checkpointSource}
        Nothing -> insertExtra
    ("step", MetaInt step) -> metadata {metadataStep = Just step}
    ("parents", MetaMap parents) ->
      metadata
        { metadataParents =
            Map.fromList
              [ (CheckpointNamespace namespace, CheckpointId checkpoint)
              | (namespace, MetaText checkpoint) <- Map.toList parents
              ]
        }
    ("run_id", MetaText runId) -> metadata {metadataRunId = Just runId}
    _ -> insertExtra
  where
    insertExtra =
      metadata {metadataExtra = Map.insert key value (metadataExtra metadata)}

-- | Parse a checkpoint source from its Python name.
parseSource :: Text -> Maybe CheckpointSource
parseSource source = case source of
  "input" -> Just SourceInput
  "loop" -> Just SourceLoop
  "update" -> Just SourceUpdate
  "fork" -> Just SourceFork
  _ -> Nothing

-- | Store one checkpoint and return the configuration that addresses it.
--
-- The checkpoint has a fresh identifier and the current timestamp. When no
-- channel versions are given, each supplied channel value gets version @1@
-- and the new versions default to those derived versions. Supplied versions
-- are kept and the new versions default to them. A supplied parent contributes
-- its checkpoint identifier to the stored configuration. Supplied metadata is
-- used as-is; without metadata the default metadata is used.
putTestCheckpoint ::
  CheckpointSaver v ->
  Maybe ThreadId ->
  Maybe CheckpointNamespace ->
  Maybe CheckpointConfig ->
  Maybe (Map Text v) ->
  Maybe ChannelVersions ->
  Maybe CheckpointMetadata ->
  Maybe ChannelVersions ->
  IO (Either SaverError CheckpointConfig)
putTestCheckpoint
  checkpointSaver
  threadIdentifier
  namespace
  parentConfig
  values
  versions
  metadata
  newVersions = do
    checkpoint <-
      generateCheckpoint Nothing values effectiveVersions Nothing
    config <-
      generateConfig
        threadIdentifier
        namespace
        (parentConfig >>= configCheckpoint)
    saverPut
      checkpointSaver
      config
      checkpoint
      storedMetadata
      storedNewVersions
    where
      -- | The channel versions of the checkpoint: supplied versions, or
      -- version @1@ for every supplied value when none are given.
      effectiveVersions :: Maybe ChannelVersions
      effectiveVersions =
        case versions of
          Just suppliedVersions -> Just suppliedVersions
          Nothing ->
            case values of
              Just suppliedValues
                | not (Map.null suppliedValues) ->
                    Just (Map.map (const (VersionInt 1)) suppliedValues)
              _ -> Nothing

      -- | The new versions handed to the saver, defaulting to the effective
      -- channel versions.
      storedNewVersions :: ChannelVersions
      storedNewVersions =
        maybe (maybe Map.empty id effectiveVersions) id newVersions

      -- | The metadata handed to the saver, defaulting to the standard
      -- metadata.
      storedMetadata :: CheckpointMetadata
      storedMetadata =
        maybe (generateMetadata Map.empty) id metadata

-- | Store a grid of test checkpoints.
--
-- The grid holds the given number of threads, namespaces and successive
-- checkpoints per thread and namespace. Threads are named @thread-0@ onwards;
-- namespace @0@ is the root and later namespaces are @child:1@ onwards.
-- Configurations are returned in insertion order: threads first, then
-- namespaces, then checkpoints. The first checkpoint of each thread and
-- namespace has no parent; each later one names its predecessor.
putTestCheckpoints ::
  CheckpointSaver v ->
  Int ->
  Int ->
  Int ->
  IO (Either SaverError [CheckpointConfig])
putTestCheckpoints checkpointSaver nThreads nNamespaces nCheckpoints =
  go initialPairs []
  where
    initialPairs =
      [ (threadFor threadIndex, namespaceFor namespaceIndex)
      | threadIndex <- [0 .. nThreads - 1]
      , namespaceIndex <- [0 .. nNamespaces - 1]
      ]

    go [] stored = pure (Right (reverse stored))
    go ((thread, namespace) : remaining) stored = do
      result <- putChain thread namespace Nothing []
      case result of
        Left failure -> pure (Left failure)
        Right configurations ->
          go remaining (reverse configurations <> stored)

    putChain thread namespace parentConfig stored
      | length stored >= nCheckpoints =
          pure (Right (reverse stored))
      | otherwise = do
          result <-
            putTestCheckpoint
              checkpointSaver
              (Just thread)
              (Just namespace)
              parentConfig
              Nothing
              Nothing
              Nothing
              Nothing
          case result of
            Left failure -> pure (Left failure)
            Right config ->
              putChain thread namespace (Just config) (config : stored)

-- | Build a delta-chain fixture for the channel history group.
--
-- The chain holds one checkpoint per step from @0@ to @totalSteps - 1@, oldest
-- first. A step listed in the snapshot steps stores the integer sample of its
-- step as the channel value and derives channel version @step + 1@ for it.
-- Every other step stores no channel value and gets one pending write of the
-- integer sample of its step on the channel. Each checkpoint names its
-- predecessor as parent. The returned configurations address the stored
-- checkpoints in insertion order; a failed saver operation stops the chain and
-- is returned as-is.
buildDeltaChain ::
  ConformanceValue v =>
  CheckpointSaver v ->
  Maybe ThreadId ->
  Maybe CheckpointNamespace ->
  Text ->
  [Int] ->
  Int ->
  IO (Either SaverError [CheckpointConfig])
buildDeltaChain
  checkpointSaver
  threadIdentifier
  namespace
  channel
  snapshotSteps
  totalSteps =
    go Nothing 0 []
    where
      go _ step stored
        | step >= totalSteps = pure (Right (reverse stored))
      go previousConfig step stored = do
        let snapshot = step `elem` snapshotSteps
            value = valueInt step
            values =
              if snapshot
                then Just (Map.singleton channel value)
                else Nothing
            versions =
              if snapshot
                then Just (Map.singleton channel (VersionInt (step + 1)))
                else Nothing
            metadata = (generateMetadata Map.empty) {metadataStep = Just step}
        result <-
          putTestCheckpoint
            checkpointSaver
            threadIdentifier
            namespace
            previousConfig
            values
            versions
            (Just metadata)
            versions
        case result of
          Left failure -> pure (Left failure)
          Right config -> do
            written <-
              if snapshot
                then pure (Right ())
                else
                  saverPutWrites
                    checkpointSaver
                    config
                    [(channel, value)]
                    (deltaTaskId step)
                    ""
            case written of
              Left failure -> pure (Left failure)
              Right () -> go (Just config) (step + 1) (config : stored)

-- | Compare two checkpoints and return the name of the first differing field.
--
-- The version, identifier, channel versions and versions seen are always
-- compared. The channel values are compared only when the first argument is
-- 'True'. 'Nothing' means the checkpoints agree; a 'Just' message names the
-- differing field, with @channel_values@ for a difference in the value map.
compareCheckpoint :: Eq v => Bool -> Checkpoint v -> Checkpoint v -> Maybe Text
compareCheckpoint checkChannelValues expected actual =
  firstDifference
    [ ("version", checkpointVersion expected /= checkpointVersion actual)
    , ("checkpoint_id", checkpointId expected /= checkpointId actual)
    , ( "channel_versions"
      , checkpointChannelVersions expected /= checkpointChannelVersions actual
      )
    , ( "versions_seen"
      , checkpointVersionsSeen expected /= checkpointVersionsSeen actual
      )
    , ( "channel_values"
      , checkChannelValues
          && checkpointValues expected /= checkpointValues actual
      )
    ]

-- | Compare two checkpoint tuples and return the name of the first differing
-- field.
--
-- The thread, namespace and checkpoint identifier, the checkpoint and the
-- requested metadata keys are always compared. The first flag enables the
-- pending-write count check and the second the channel-value check of the
-- checkpoint comparison. A parent difference, including a difference in
-- presence, is named @parent_config@; a pending-write difference is named
-- @pending_writes@.
compareTuple ::
  Eq v =>
  Bool ->
  Bool ->
  [Text] ->
  CheckpointTuple v ->
  CheckpointTuple v ->
  Maybe Text
compareTuple checkWrites checkChannelValues metadataKeys expected actual =
  case firstDifference comparisons of
    Just field -> Just field
    Nothing ->
      case compareCheckpoint checkChannelValues
        (tupleCheckpoint expected)
        (tupleCheckpoint actual) of
        Just field -> Just field
        Nothing
          | not (metadataKeysMatch expectedMetadata actualMetadata metadataKeys) ->
              Just "metadata"
          | parentIdentifier expected /= parentIdentifier actual ->
              Just "parent_config"
          | checkWrites && pendingWriteCount expected /= pendingWriteCount actual ->
              Just "pending_writes"
          | otherwise -> Nothing
  where
    expectedConfig = tupleConfig expected
    actualConfig = tupleConfig actual
    expectedMetadata = tupleMetadata expected
    actualMetadata = tupleMetadata actual

    comparisons =
      [ ("thread_id", configThreadId expectedConfig /= configThreadId actualConfig)
      , ( "namespace"
        , checkpointNamespace expectedConfig
            /= checkpointNamespace actualConfig
        )
      , ( "checkpoint_id"
        , configCheckpoint expectedConfig /= configCheckpoint actualConfig
        )
      ]

-- | The checkpoint identifier of a tuple's parent, if it has a parent.
parentIdentifier :: CheckpointTuple v -> Maybe CheckpointId
parentIdentifier = (>>= configCheckpoint) . tupleParentConfig

-- | The number of pending writes of a tuple, treating an absent list as zero.
pendingWriteCount :: CheckpointTuple v -> Int
pendingWriteCount = maybe 0 length . tuplePendingWrites

-- | Whether every requested metadata key has the same value in both records.
metadataKeysMatch ::
  CheckpointMetadata ->
  CheckpointMetadata ->
  [Text] ->
  Bool
metadataKeysMatch expected actual =
  all (metadataKeyMatches expected actual)

-- | Whether one metadata key has the same value in both records.
--
-- The reserved keys read their typed field and every other key reads the
-- extra-value map. A key absent from both records matches, as in Python's
-- @metadata.get(key)@ comparison.
metadataKeyMatches :: CheckpointMetadata -> CheckpointMetadata -> Text -> Bool
metadataKeyMatches expected actual key =
  case key of
    "source" -> metadataSource expected == metadataSource actual
    "step" -> metadataStep expected == metadataStep actual
    "parents" -> metadataParents expected == metadataParents actual
    "run_id" -> metadataRunId expected == metadataRunId actual
    "counters_since_delta_snapshot" ->
      metadataCountersSinceDeltaSnapshot expected
        == metadataCountersSinceDeltaSnapshot actual
    _ ->
      Map.lookup key (metadataExtra expected)
        == Map.lookup key (metadataExtra actual)

-- | Return the name of the first differing field, or 'Nothing' when none
-- differs.
firstDifference :: [(Text, Bool)] -> Maybe Text
firstDifference [] = Nothing
firstDifference ((field, differs) : rest)
  | differs = Just field
  | otherwise = firstDifference rest

-- | The task identifier of the write stored at a delta-chain step.
deltaTaskId :: Int -> Text
deltaTaskId step = Text.pack ("delta-task-" <> show step)

-- | The thread identifier at a grid position.
threadFor :: Int -> ThreadId
threadFor index =
  ThreadId (Text.pack ("thread-" <> show index))

-- | The namespace at a grid position: the root first, then child namespaces.
namespaceFor :: Int -> CheckpointNamespace
namespaceFor 0 = CheckpointNamespace ""
namespaceFor index =
  CheckpointNamespace (Text.pack ("child:" <> show index))
