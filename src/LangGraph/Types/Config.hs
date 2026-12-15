-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE DisambiguateRecordFields #-}

-- | The run configuration of the graph: the default configuration and the
-- operations on the run configuration.
module LangGraph.Types.Config
  ( RunConfig (..)
  , ConfigPatch (..)
  , ConfigWithoutRuntime (..)
  , defaultRunConfig
  , defaultRecursionLimit
  , mergeConfigs
  , ensureConfig
  , patchConfig
  , patchConfigurable
  , recursionLimitValue
  , getStore
  , getStreamWriter
  , resolveDefaultRecursionLimit
  , toCheckpointConfig
  , configWithoutRuntime
  ) where

import Data.Map (Map, empty)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointNamespace (..)
  , MetadataValue (MetaMap, MetaText, MetaInt, MetaBool, MetaDouble)
  , ThreadId (..)
  )
import LangGraph.Store.Base (Store)
import LangGraph.Types
  ( ConfigValue (ConfigText, ConfigInt, ConfigBool, ConfigDouble, ConfigOpaque)
  , Durability (DurabilityAsync)
  , RecursionLimit (RecursionLimitDefault, RecursionLimitExplicit)
  , RunConfig (..)
  , Value
  )
import qualified LangGraph.Types as Types
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

-- | A partial update of the scalar fields of a run configuration.
--
-- Each field is optional: a 'Just' value replaces the corresponding field of the
-- patched configuration, while a 'Nothing' field leaves it untouched. The
-- @configurable@ map is patched separately with 'patchConfigurable'.
data ConfigPatch
  = ConfigPatch
  { -- | The name of the run to set, or 'Nothing' when it is unchanged.
    configPatchRunName :: Maybe Text
  , -- | The identifier of the run to set, or 'Nothing' when it is unchanged.
    configPatchRunId :: Maybe Text
  , -- | The maximum concurrency to set, or 'Nothing' when it is unchanged.
    configPatchMaxConcurrency :: Maybe Int
  }
  deriving stock (Eq, Show)

-- | The default run configuration: empty tags, metadata and configurable, the
-- default recursion limit, no run name, run identifier, maximum concurrency or
-- store, async durability and a stream writer that ignores its argument.
defaultRunConfig :: RunConfig
defaultRunConfig = RunConfig
  { configTags = []
  , configMetadata = empty
  , configRecursionLimit = RecursionLimitDefault
  , configConfigurable = empty
  , configRunName = Nothing
  , configRunId = Nothing
  , configMaxConcurrency = Nothing
  , configDurability = Just DurabilityAsync
  , configStore = Nothing
  , configStreamWriter = \_ -> return ()
  }

-- | Merge several run configurations from left to right.
--
-- The first configuration is the base and each following one overrides it:
-- the tags concatenate keeping their duplicates, the metadata and the
-- configurable values merge per key with the later value winning, except the
-- @lc_versions@ metadata key, which merges one level deeper, a later recursion
-- limit replaces the earlier one unless it is the default, and a later run
-- name, run identifier, maximum concurrency, durability or store replaces the
-- earlier one when it is set. An absent value, an empty list or an empty map
-- is skipped, while an empty text counts as a value. The empty list gives the
-- default configuration, so the defaults are not injected into a merge of
-- configurations.
mergeConfigs :: [RunConfig] -> RunConfig
mergeConfigs [] = defaultRunConfig
mergeConfigs (first : rest) = foldl mergeConfig first rest

-- | Ensure the run configuration: inherit the parent configuration when it is
-- given, then apply the explicit configurations from left to right, filling
-- the default tags, metadata, configurable, durability and recursion limit.
--
-- When an explicit configuration names any checkpoint coordinate
-- (@thread_id@, @checkpoint_ns@, @checkpoint_id@ or @checkpoint_map@), the
-- checkpoint coordinates of the inherited configuration are dropped before
-- the merge, so a child addressing its own checkpoint lineage does not write
-- under the parent's namespace. A child that names no checkpoint coordinate
-- inherits the parent coordinates; the other configurable values merge per
-- key, with the later value winning.
ensureConfig :: Maybe RunConfig -> [RunConfig] -> RunConfig
ensureConfig parent configs =
  foldl inheritConfig (fromMaybe defaultRunConfig parent) configs

-- | Patch a run configuration with a partial update.
--
-- The fields set in the patch replace the corresponding fields of the
-- configuration; the fields left as 'Nothing' in the patch are left untouched.
-- This mirrors the Python @patch_config@, except for the callbacks and the
-- @configurable@ map, which is patched with 'patchConfigurable'.
patchConfig :: ConfigPatch -> RunConfig -> RunConfig
patchConfig patch config =
  config
    { configRunName =
        mergeOption (configRunName config) (configPatchRunName patch)
    , configRunId = mergeOption (configRunId config) (configPatchRunId patch)
    , configMaxConcurrency =
        mergeOption (configMaxConcurrency config) (configPatchMaxConcurrency patch)
    }

-- | Patch the @configurable@ map of a run configuration with a partial update.
--
-- The keys of the patch replace the values of the configuration for the same
-- key; the keys absent from the patch are left untouched. This mirrors the
-- Python @patch_configurable@.
patchConfigurable :: Map Text ConfigValue -> RunConfig -> RunConfig
patchConfigurable values config =
  config
    { configConfigurable =
        mergeConfigurable (configConfigurable config) values
    }

-- | Merge two run configurations: the fields of the later configuration win
-- over the fields of the earlier one, unless they are absent, an empty list,
-- an empty map or the default recursion limit.
mergeConfig :: RunConfig -> RunConfig -> RunConfig
mergeConfig left right =
  left
    { configTags = mergeTags (configTags left) (configTags right)
    , configMetadata = mergeMetadata (Types.configMetadata left) (Types.configMetadata right)
    , configRecursionLimit =
        mergeRecursionLimit (configRecursionLimit left) (configRecursionLimit right)
    , configConfigurable =
        mergeConfigurable (configConfigurable left) (configConfigurable right)
    , configRunName = mergeOption (configRunName left) (configRunName right)
    , configRunId = mergeOption (configRunId left) (configRunId right)
    , configMaxConcurrency =
        mergeOption (configMaxConcurrency left) (configMaxConcurrency right)
    , configDurability = mergeOption (configDurability left) (configDurability right)
    , configStore = mergeOption (configStore left) (configStore right)
    , configStreamWriter = configStreamWriter right
    }

-- | Merge two tag lists: the tags of the later run are appended after the
-- tags of the earlier run, keeping duplicates. An empty list is skipped,
-- because appending it leaves the other list unchanged.
mergeTags :: [Text] -> [Text] -> [Text]
mergeTags left right = left <> right

-- | Merge two metadata maps, with the later value winning per key.
--
-- The @lc_versions@ key is the only metadata key that merges one level
-- deeper: when both sides carry a mapping, the package entries accumulate and
-- a package present in both maps keeps the later version. Every other
-- mapping value is replaced. An empty map is skipped, so the values of the
-- other map survive; an empty text counts as a value.
mergeMetadata :: Map Text MetadataValue -> Map Text MetadataValue -> Map Text MetadataValue
mergeMetadata left right =
  case mergedLcVersions of
    Just versions -> Map.insert "lc_versions" versions merged
    Nothing -> merged
  where
    merged = Map.union right left
    mergedLcVersions =
      case (Map.lookup "lc_versions" left, Map.lookup "lc_versions" right) of
        (Just (MetaMap leftVersions), Just (MetaMap rightVersions)) ->
          Just (MetaMap (Map.union rightVersions leftVersions))
        _ -> Map.lookup "lc_versions" merged

-- | Merge two configurable maps, with the later value winning per key.
--
-- An empty map is skipped, so the values of the other map survive; an empty
-- text counts as a value.
mergeConfigurable :: Map Text ConfigValue -> Map Text ConfigValue -> Map Text ConfigValue
mergeConfigurable left right = Map.union right left

-- | Merge two recursion limits: a later limit replaces the earlier one unless
-- it is the default, so the default does not erase an explicit limit.
mergeRecursionLimit :: RecursionLimit -> RecursionLimit -> RecursionLimit
mergeRecursionLimit left RecursionLimitDefault = left
mergeRecursionLimit _ right = right

-- | The environment variable that holds the default recursion limit.
defaultRecursionLimitEnvVar :: String
defaultRecursionLimitEnvVar = "LANGGRAPH_DEFAULT_RECURSION_LIMIT"

-- | The recursion limit that the library resolves to when
-- @LANGGRAPH_DEFAULT_RECURSION_LIMIT@ is missing, empty or not an integer.
defaultRecursionLimitFallback :: Int
defaultRecursionLimitFallback = 10007

-- | The default recursion limit of the library.
--
-- It is read once from the @LANGGRAPH_DEFAULT_RECURSION_LIMIT@ environment
-- variable at process start and cached for the rest of the process: a value
-- read afterwards is not reflected, mirroring the Python library, which reads
-- the variable when the configuration module is imported. A missing, empty or
-- non-integer value resolves to @10007@.
defaultRecursionLimit :: Int
defaultRecursionLimit = unsafePerformIO readDefaultRecursionLimit
  where
    readDefaultRecursionLimit :: IO Int
    readDefaultRecursionLimit = do
      value <- lookupEnv defaultRecursionLimitEnvVar
      pure $ case value of
        Nothing -> defaultRecursionLimitFallback
        Just text -> resolveDefaultRecursionLimit (Text.pack text)

-- | Resolve the value of @LANGGRAPH_DEFAULT_RECURSION_LIMIT@: an empty value
-- or a value that is not an integer falls back to the library default.
resolveDefaultRecursionLimit :: Text -> Int
resolveDefaultRecursionLimit text =
  case readMaybe (Text.unpack text) of
    Just limit -> limit
    Nothing -> defaultRecursionLimitFallback

-- | The effective recursion limit of a run configuration: the explicit limit
-- when the configuration carries one, and the default resolved from the
-- environment when it carries the default.
recursionLimitValue :: RunConfig -> Int
recursionLimitValue config =
  case configRecursionLimit config of
    RecursionLimitDefault -> defaultRecursionLimit
    RecursionLimitExplicit limit -> limit

-- | The store of a run configuration, or 'Nothing' when the run has no store.
--
-- This is a pure projection over the @configStore@ field: the Python
-- @get_store()@ ambient lookup becomes an explicit parameter.
getStore :: RunConfig -> Maybe Store
getStore config = configStore config

-- | The stream writer of a run configuration, called with each streamed event.
--
-- This is a pure projection over the @configStreamWriter@ field: the Python
-- @get_stream_writer()@ ambient lookup becomes an explicit parameter. When no
-- stream is active, the writer is the no-op writer of the default
-- configuration and ignores its argument, matching the Python
-- @_no_op_stream_writer@.
getStreamWriter :: RunConfig -> Value -> IO ()
getStreamWriter config value = configStreamWriter config value

-- | The run configuration without its runtime fields.
--
-- The store and the stream writer are omitted, so the record can derive 'Eq'
-- and 'Show' and two run configurations that differ only in their store and
-- writer compare equal.
data ConfigWithoutRuntime = ConfigWithoutRuntime
  { -- | The tags of the run, in order.
    tags :: [Text]
  , -- | The metadata of the run, keyed by key name.
    metadata :: Map Text MetadataValue
  , -- | The recursion limit of the run.
    recursionLimit :: RecursionLimit
  , -- | The @configurable@ values of the run, keyed by key name.
    configurable :: Map Text ConfigValue
  , -- | The name of the run, or 'Nothing' when the run is unnamed.
    runName :: Maybe Text
  , -- | The identifier of the run, or 'Nothing' when the run has none.
    runId :: Maybe Text
  , -- | The maximum concurrency of the run, or 'Nothing' when it is not set.
    maxConcurrency :: Maybe Int
  , -- | The durability mode of the run, or 'Nothing' when it is not set.
    durability :: Maybe Durability
  }
  deriving stock (Eq, Show)

-- | The run configuration without its runtime fields.
--
-- The store and the stream writer are dropped, so two run configurations that
-- differ only in those fields compare equal as 'ConfigWithoutRuntime' values.
configWithoutRuntime :: RunConfig -> ConfigWithoutRuntime
configWithoutRuntime config =
  ConfigWithoutRuntime
    { tags = configTags config
    , metadata = Types.configMetadata config
    , recursionLimit = configRecursionLimit config
    , configurable = configConfigurable config
    , runName = configRunName config
    , runId = configRunId config
    , maxConcurrency = configMaxConcurrency config
    , durability = configDurability config
    }

-- | The part of a run configuration that addresses a checkpoint.
--
-- Returns 'Nothing' when the configuration has no @thread_id@, or its
-- @thread_id@ is not a text value, because the thread is required to address
-- a checkpoint. The @checkpoint_ns@ defaults to the empty namespace, the
-- @checkpoint_id@ is 'Nothing' when it is absent or not a text value, the
-- @metadata@ is copied verbatim, and the @configurable@ values that have a
-- metadata counterpart become the extra metadata; opaque values are skipped.
toCheckpointConfig :: RunConfig -> Maybe CheckpointConfig
toCheckpointConfig config =
  case configText config "thread_id" of
    Just threadId ->
      Just
        CheckpointConfig
          { configThreadId = ThreadId threadId
          , configNamespace =
              Just (CheckpointNamespace (fromMaybe "" (configText config "checkpoint_ns")))
          , configCheckpoint =
              case configText config "checkpoint_id" of
                Just checkpointId -> Just (CheckpointId checkpointId)
                Nothing -> Nothing
          , configMetadata = Types.configMetadata config
          , configExtra = configExtraMap (configConfigurable config)
          }
    Nothing -> Nothing

-- | Merge two optional fields: the later value wins when it is set, and the
-- earlier value is kept when the later one is absent.
mergeOption :: Maybe a -> Maybe a -> Maybe a
mergeOption _ (Just value) = Just value
mergeOption left Nothing = left

-- | The keys of the checkpoint coordinates of the @configurable@ map.
checkpointCoordinateKeys :: [Text]
checkpointCoordinateKeys =
  [ "thread_id"
  , "checkpoint_ns"
  , "checkpoint_id"
  , "checkpoint_map"
  ]

-- | Whether a configurable key is a checkpoint coordinate.
isCoordinateKey :: Text -> Bool
isCoordinateKey key = key `elem` checkpointCoordinateKeys

-- | Whether the @configurable@ map of a configuration names any checkpoint
-- coordinate; a present value counts, including an empty text.
namesCoordinate :: RunConfig -> Bool
namesCoordinate config =
  any (\key -> isJust (Map.lookup key (configConfigurable config))) checkpointCoordinateKeys

-- | Drop the checkpoint coordinates from the @configurable@ map of a
-- configuration, keeping every other value.
dropCoordinates :: RunConfig -> RunConfig
dropCoordinates config =
  config
    { configConfigurable =
        Map.fromList [ (key, value)
                     | (key, value) <- Map.toList (configConfigurable config)
                     , not (isCoordinateKey key) ]
    }

-- | Merge a child configuration into a parent configuration: when the child
-- names a checkpoint coordinate, the checkpoint coordinates of the parent are
-- dropped before the merge, so the child addresses its own checkpoint
-- lineage; otherwise the parent is merged as is.
inheritConfig :: RunConfig -> RunConfig -> RunConfig
inheritConfig parent child
  | namesCoordinate child = mergeConfig (dropCoordinates parent) child
  | otherwise             = mergeConfig parent child

-- | The text value of a configurable key, or 'Nothing' when the key is absent
-- or its value is not a text.
configText :: RunConfig -> Text -> Maybe Text
configText config key =
  case Map.lookup key (configConfigurable config) of
    Just (ConfigText text) -> Just text
    _ -> Nothing

-- | The metadata value of a configurable value, or 'Nothing' when the value is
-- opaque and has no metadata counterpart.
configValueToMetadataValue :: ConfigValue -> Maybe MetadataValue
configValueToMetadataValue value =
  case value of
    ConfigText text -> Just (MetaText text)
    ConfigInt number -> Just (MetaInt number)
    ConfigBool boolean -> Just (MetaBool boolean)
    ConfigDouble number -> Just (MetaDouble number)
    ConfigOpaque _ -> Nothing

-- | The @configurable@ values that have a metadata counterpart, as a metadata
-- map; opaque values are skipped.
configExtraMap :: Map Text ConfigValue -> Map Text MetadataValue
configExtraMap values =
  Map.fromList
    [ (key, mapped)
    | (key, value) <- Map.toList values
    , Just mapped <- [configValueToMetadataValue value] ]
