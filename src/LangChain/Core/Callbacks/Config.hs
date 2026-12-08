-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The run configuration and the explicit configuration chain.
--
-- A 'RunnableConfig' carries the tags, metadata, callbacks, run name, maximum
-- concurrency, recursion limit, configurable values and run identifier of a
-- call, plus the extra keys that 'ensureConfig' folds into the configurable
-- map. The defaults are no tags, metadata, callbacks, run name, run identifier
-- or maximum concurrency, the recursion limit @25@ and an empty configurable
-- map.
--
-- 'ensureConfig' copies the mutable values and leaves its input unchanged.
-- 'mergeConfigs' merges from left to right: tags are sorted and deduplicated,
-- metadata merges per key with the nested @lc_versions@ map one level deeper,
-- configurable values merge with the later value winning, and the default
-- recursion limit does not replace a limit already present. Patching keeps an
-- absent field, drops the run name and run identifier when the callbacks are
-- replaced, and merges configurable values with the patch winning.
--
-- The configuration is passed explicitly and there is no context variable and
-- no ambient configuration. A function that asks for it receives the
-- configuration of its call through 'callWithConfig', which gives it the
-- callback manager of the call's own run as its callbacks so a custom event or
-- a nested call belongs to that run and not to its parent. 'callWithConfig'
-- also clears the run name and the run identifier, so the callee starts its
-- own run. A nested call receives its parent's configuration as a value, and
-- no function reads a configuration from the environment. A function that
-- takes only its input is called directly and is not watched.
--
-- 'dispatchCustomEvent' sends a custom event from the active run of a
-- configuration and refuses a keyword argument besides the name, the data and
-- the configuration.
module LangChain.Core.Callbacks.Config
  ( RunnableConfig (..)
  , defaultRunnableConfig
  , ensureConfig
  , mergeConfigs
  , ConfigPatch (..)
  , patchConfig
  , configCallbackManager
  , configRunId
  , configurableValue
  , configRecursionLimit
  , dispatchCustomEvent
  , dispatchCustomEventWith
  , configsForBatch
  , callWithConfig
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangChain.Core.Callbacks.Base
  ( CallbackHandler
  , CallbackManager (..)
  , CallbackSpec (..)
  , RunId (..)
  , addHandler
  , copyManager
  , emptyManager
  , mergeManagers
  )
import LangChain.Core.Callbacks.Manager (freshRunId, onCustomEventWith)
import System.IO.Unsafe (unsafePerformIO)

-- | The configuration of one run.
--
-- The eight keys of the Python @RunnableConfig@ are kept as fields; a key the
-- library does not declare lives in 'rcExtra'. A 'Nothing' recursion limit is
-- the default of twenty-five.
data RunnableConfig = RunnableConfig
  { rcTags :: ![Text]
  -- ^ The tags applied to the run.
  , rcMetadata :: !(Map Text Value)
  -- ^ The metadata applied to the run.
  , rcCallbacks :: !CallbackSpec
  -- ^ The callback handlers of the run.
  , rcRunName :: !(Maybe Text)
  -- ^ The name of the run.
  , rcMaxConcurrency :: !(Maybe Int)
  -- ^ The maximum concurrency of the run, when set.
  , rcRecursionLimit :: !(Maybe Int)
  -- ^ The recursion limit; 'Nothing' means the default of twenty-five.
  , rcConfigurable :: !(Map Text Value)
  -- ^ The configurable values of the run.
  , rcRunId :: !(Maybe RunId)
  -- ^ The identifier of the run, when the caller supplied one.
  , rcExtra :: !(Map Text Value)
  -- ^ The keys outside the eight declared ones.
  }

-- | Compare two configurations by every key except the callbacks, which hold
-- functions.
instance Eq RunnableConfig where
  left == right =
    rcTags left == rcTags right
      && rcMetadata left == rcMetadata right
      && rcRunName left == rcRunName right
      && rcMaxConcurrency left == rcMaxConcurrency right
      && rcRecursionLimit left == rcRecursionLimit right
      && rcConfigurable left == rcConfigurable right
      && rcRunId left == rcRunId right
      && rcExtra left == rcExtra right

-- | Show a configuration without its callbacks.
instance Show RunnableConfig where
  show config =
    "RunnableConfig {rcTags = "
      <> show (rcTags config)
      <> ", rcMetadata = "
      <> show (rcMetadata config)
      <> ", rcRunName = "
      <> show (rcRunName config)
      <> ", rcMaxConcurrency = "
      <> show (rcMaxConcurrency config)
      <> ", rcRecursionLimit = "
      <> show (rcRecursionLimit config)
      <> ", rcConfigurable = "
      <> show (rcConfigurable config)
      <> ", rcRunId = "
      <> show (rcRunId config)
      <> ", rcExtra = "
      <> show (rcExtra config)
      <> "}"

-- | The default configuration: no tags, metadata, callbacks or run identifier.
defaultRunnableConfig :: RunnableConfig
defaultRunnableConfig =
  RunnableConfig
    { rcTags = []
    , rcMetadata = Map.empty
    , rcCallbacks = NoCallbacks
    , rcRunName = Nothing
    , rcMaxConcurrency = Nothing
    , rcRecursionLimit = Nothing
    , rcConfigurable = Map.empty
    , rcRunId = Nothing
    , rcExtra = Map.empty
    }

-- | Ensure that a configuration carries all its keys and its copied values.
--
-- The configuration of this call is ensured when there is one, otherwise the
-- configuration of the parent call is. Every key outside the eight declared
-- ones is folded into 'rcConfigurable' and cleared from 'rcExtra'. A text
-- @model@ or @checkpoint_ns@ configurable value is also copied into the
-- metadata under the same name when the metadata does not already hold that
-- key. The input is left unchanged.
ensureConfig :: RunnableConfig -> Maybe RunnableConfig -> RunnableConfig
ensureConfig parent Nothing = ensureConfigValues parent
ensureConfig _ (Just config) = ensureConfigValues config

-- | The shared body of 'ensureConfig': fold the extra keys into the
-- configurable map and copy the two configurable metadata keys.
ensureConfigValues :: RunnableConfig -> RunnableConfig
ensureConfigValues config =
  config
    { rcConfigurable = configurable
    , rcExtra = Map.empty
    , rcMetadata = foldl copyToMetadata (rcMetadata config) copyableKeys
    }
  where
    configurable = Map.union (rcExtra config) (rcConfigurable config)
    copyableKeys = ["model", "checkpoint_ns"]
    copyToMetadata metadata key =
      case Map.lookup key configurable of
        Just (String value)
          | Map.notMember key metadata -> Map.insert key (String value) metadata
        _ -> metadata

-- | Merge several configurations from left to right.
--
-- Tags are combined into a sorted list without duplicates. Metadata merges
-- per key with the later value winning, except the nested @lc_versions@ map,
-- which merges one level deeper so the versions of several packages coexist.
-- Configurable values merge per key with the later value winning, and a later
-- recursion limit replaces the earlier one unless it is the default of
-- twenty-five. A later run name, maximum concurrency or run identifier
-- replaces the earlier one when it is set, and the key outside the eight
-- declared ones keeps the later value per key. Neither input is changed.
mergeConfigs :: [RunnableConfig] -> RunnableConfig
mergeConfigs [] = defaultRunnableConfig
mergeConfigs (first : rest) = foldl mergeOne first rest
  where
    mergeOne left right =
      left
        { rcTags = sort (nub (rcTags left <> rcTags right))
        , rcMetadata = mergeMetadataDicts (rcMetadata left) (rcMetadata right)
        , rcCallbacks = mergeCallbacks (rcCallbacks left) (rcCallbacks right)
        , rcRunName = later (rcRunName left) (rcRunName right)
        , rcMaxConcurrency = later (rcMaxConcurrency left) (rcMaxConcurrency right)
        , rcRecursionLimit =
            mergeRecursionLimit (rcRecursionLimit left) (rcRecursionLimit right)
        , rcConfigurable = Map.union (rcConfigurable right) (rcConfigurable left)
        , rcRunId = later (rcRunId left) (rcRunId right)
        , rcExtra = Map.union (rcExtra right) (rcExtra left)
        }
    later _ (Just value) = Just value
    later value Nothing = value

-- | Merge two recursion limits.
--
-- A later limit equal to the default of twenty-five does not replace the
-- earlier limit, so merging a limited configuration with one that carries the
-- default keeps the limited one. Any other later limit replaces the earlier
-- one.
mergeRecursionLimit :: Maybe Int -> Maybe Int -> Maybe Int
mergeRecursionLimit left Nothing = left
mergeRecursionLimit left (Just 25) = left
mergeRecursionLimit _ (Just value) = Just value

-- | Merge two metadata maps, with the later value winning per key.
--
-- The nested @lc_versions@ map accumulates so versions of several packages
-- coexist; a package present in both maps keeps the incoming version. Every
-- other nested value is replaced as a whole. This follows
-- @_merge_metadata_dicts@.
mergeMetadataDicts :: Map Text Value -> Map Text Value -> Map Text Value
mergeMetadataDicts base incoming =
  case mergedLcVersions of
    Just versions -> Map.insert "lc_versions" versions merged
    Nothing -> merged
  where
    merged = Map.union incoming base
    mergedLcVersions =
      case (Map.lookup "lc_versions" base, Map.lookup "lc_versions" incoming) of
        (Just (Object baseVersions), Just (Object incomingVersions)) ->
          Just (Object (KeyMap.union incomingVersions baseVersions))
        (_, Just (Object incomingVersions)) ->
          Just (Object incomingVersions)
        (Just (Object baseVersions), Nothing) ->
          Just (Object baseVersions)
        _ -> Map.lookup "lc_versions" merged

-- | Merge two callback specifications.
--
-- The six cases follow @merge_configs@: two plain lists concatenate, a plain
-- list next to a manager is added to a copy of the manager as inheritable
-- handlers, two managers merge, and an absent callbacks value leaves the other
-- side unchanged.
mergeCallbacks :: CallbackSpec -> CallbackSpec -> CallbackSpec
mergeCallbacks NoCallbacks right = right
mergeCallbacks left NoCallbacks = left
mergeCallbacks (HandlerList left) (HandlerList right) =
  HandlerList (left <> right)
mergeCallbacks (HandlerList left) (ManagerCallbacks manager) =
  ManagerCallbacks (addInheritableHandlers left (copyManager manager))
mergeCallbacks (ManagerCallbacks manager) (HandlerList right) =
  ManagerCallbacks (addInheritableHandlers right (copyManager manager))
mergeCallbacks (ManagerCallbacks left) (ManagerCallbacks right) =
  ManagerCallbacks (mergeManagers left right)

-- | Add handlers to a manager as inheritable handlers, keeping their order.
addInheritableHandlers :: [CallbackHandler] -> CallbackManager -> CallbackManager
addInheritableHandlers handlers manager =
  foldl (\acc handler -> addHandler True handler acc) manager handlers

-- | The values a 'patchConfig' replaces in an existing configuration.
--
-- A field left as 'Nothing' keeps the value of the configuration, and an empty
-- 'patchConfigurable' adds no configurable value. Replacing the callbacks also
-- removes the run name and the run identifier, because they belong to the run
-- the old callbacks observed.
data ConfigPatch = ConfigPatch
  { patchCallbacks :: !(Maybe CallbackManager)
  -- ^ The new callback manager, when the callbacks are replaced.
  , patchRecursionLimit :: !(Maybe Int)
  -- ^ The new recursion limit, when it is set.
  , patchMaxConcurrency :: !(Maybe Int)
  -- ^ The new maximum concurrency, when it is set.
  , patchRunName :: !(Maybe Text)
  -- ^ The new run name, when it is set.
  , patchConfigurable :: !(Map Text Value)
  -- ^ The configurable values to merge into the configuration.
  }

-- | Patch an existing configuration.
--
-- A field left absent from the patch keeps its value. Replacing the callbacks
-- drops the run name and the run identifier, because they belong to the run
-- the old callbacks observed. Configurable values merge per key with the patch
-- winning. The configuration is ensured first, so extra keys are folded into
-- its configurable map, and the input is left unchanged.
patchConfig :: ConfigPatch -> RunnableConfig -> RunnableConfig
patchConfig patch config = withConfigurable
  where
    ensured = ensureConfig defaultRunnableConfig (Just config)
    withCallbacks = case patchCallbacks patch of
      Nothing -> ensured
      Just manager ->
        ensured
          { rcCallbacks = ManagerCallbacks manager
          , rcRunName = Nothing
          , rcRunId = Nothing
          }
    withRecursion = case patchRecursionLimit patch of
      Nothing -> withCallbacks
      Just limit -> withCallbacks {rcRecursionLimit = Just limit}
    withConcurrency = case patchMaxConcurrency patch of
      Nothing -> withRecursion
      Just concurrency ->
        withRecursion {rcMaxConcurrency = Just concurrency}
    withName = case patchRunName patch of
      Nothing -> withConcurrency
      Just name -> withConcurrency {rcRunName = Just name}
    withConfigurable =
      withName
        { rcConfigurable =
            Map.union
              (patchConfigurable patch)
              (rcConfigurable withName)
        }

-- | The callback manager of a configuration.
--
-- The manager carries the configuration tags and metadata, and its parent is
-- the run identifier of the configuration or the parent of a supplied manager.
configCallbackManager :: RunnableConfig -> CallbackManager
configCallbackManager config =
  base
    { managerParentRunId = parent
    , managerTags = managerTags base <> rcTags config
    , managerMetadata = Map.union (rcMetadata config) (managerMetadata base)
    }
  where
    base = case rcCallbacks config of
      NoCallbacks -> emptyManager
      HandlerList handlers ->
        emptyManager
          { managerHandlers = handlers
          , managerInheritableHandlers = handlers
          }
      ManagerCallbacks manager -> manager
    parent = case rcCallbacks config of
      ManagerCallbacks manager -> managerParentRunId manager
      _ -> rcRunId config

-- | The identifier of a configuration's run.
--
-- The supplied identifier is returned unchanged; a configuration without one
-- receives a fresh identifier.
configRunId :: RunnableConfig -> RunId
configRunId config = case rcRunId config of
  Just identifier -> identifier
  Nothing -> unsafePerformIO freshRunId
{-# NOINLINE configRunId #-}

-- | Read a configurable value.
configurableValue :: Text -> RunnableConfig -> Maybe Value
configurableValue key config = Map.lookup key (rcConfigurable config)

-- | The recursion limit of a configuration, twenty-five when unset.
configRecursionLimit :: RunnableConfig -> Int
configRecursionLimit config = fromMaybe 25 (rcRecursionLimit config)

-- | Dispatch a custom event from inside the run of a configuration.
--
-- The callback manager of the configuration supplies the active run: its
-- parent run identifier becomes the run identifier of the event, and its tags
-- and metadata, which include the inherited ones, travel with the event. A
-- configuration without an active run fails with 'NoParentRun' and dispatches
-- nothing.
dispatchCustomEvent :: RunnableConfig -> Text -> Value -> IO ()
dispatchCustomEvent config name value =
  dispatchCustomEventWith config name value Map.empty

-- | Dispatch a custom event from inside the run of a configuration, refusing
-- extra keyword arguments.
--
-- A keyword argument besides the name, the data and the configuration is
-- refused with 'ExtraDispatchArgument', which tells the caller to put the value
-- in the data. The event is otherwise the one 'dispatchCustomEvent' sends.
dispatchCustomEventWith ::
  RunnableConfig ->
  Text ->
  Value ->
  Map Text Value ->
  IO ()
dispatchCustomEventWith config name value extra =
  onCustomEventWith (configCallbackManager config) name value extra

-- | The configurations of a batch.
--
-- The first input keeps the run identifier of the given configuration and the
-- other inputs receive a copy without one, following the Python
-- @get_config_list@.
configsForBatch :: RunnableConfig -> Int -> [RunnableConfig]
configsForBatch config count
  | count <= 0 = []
  | otherwise = case rcRunId config of
      Nothing -> replicate count config
      Just _ -> config : replicate (count - 1) (config {rcRunId = Nothing})

-- | Give a function the configuration of its call.
--
-- The function receives the ensured configuration of the call with the
-- callback manager of its run as its callbacks, so a custom event or a nested
-- call it makes belongs to that run and not to its parent. Replacing the
-- callbacks clears the run name and the run identifier, so the callee starts
-- its own run. The configuration is passed as a value: there is no context
-- variable and no ambient configuration to read.
callWithConfig :: RunnableConfig -> (RunnableConfig -> IO a) -> IO a
callWithConfig config body = body callee
  where
    ensured = ensureConfig defaultRunnableConfig (Just config)
    callee =
      ensured
        { rcCallbacks = ManagerCallbacks (configCallbackManager ensured)
        , rcRunName = Nothing
        , rcRunId = Nothing
        }
