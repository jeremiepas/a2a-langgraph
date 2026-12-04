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
  ) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import LangGraph.Checkpoint.Base
  ( ChannelVersions
  , Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSource (..)
  , MetadataValue (..)
  , ThreadId (..)
  )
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
