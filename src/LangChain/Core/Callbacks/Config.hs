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
-- The configuration is passed explicitly. A function that asks for it receives
-- the configuration of its call, a nested call receives its parent's
-- configuration as a value, and no global, thread-local or ambient current
-- configuration exists. 'dispatchCustomEvent' sends a custom event from the
-- active run of a configuration and refuses a keyword argument besides the
-- name, the data and the configuration.
module LangChain.Core.Callbacks.Config
  ( RunnableConfig (..)
  , defaultRunnableConfig
  , ensureConfig
  , mergeConfigs
  , configCallbackManager
  , configRunId
  , configurableValue
  , configRecursionLimit
  , dispatchCustomEvent
  , dispatchCustomEventWith
  , configsForBatch
  ) where

import Data.Aeson (Value (String))
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangChain.Core.Callbacks.Base
  ( CallbackManager (..)
  , CallbackSpec (..)
  , RunId (..)
  , emptyManager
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
-- Later values win on a shared key, tags are deduplicated and a callbacks list
-- is combined with the later list.
mergeConfigs :: [RunnableConfig] -> RunnableConfig
mergeConfigs [] = defaultRunnableConfig
mergeConfigs (first : rest) = foldl mergeOne first rest
  where
    mergeOne left right =
      left
        { rcTags = nub (rcTags left <> rcTags right)
        , rcMetadata = Map.union (rcMetadata right) (rcMetadata left)
        , rcCallbacks = mergeCallbacks (rcCallbacks left) (rcCallbacks right)
        , rcRunName = later (rcRunName left) (rcRunName right)
        , rcMaxConcurrency = later (rcMaxConcurrency left) (rcMaxConcurrency right)
        , rcRecursionLimit = later (rcRecursionLimit left) (rcRecursionLimit right)
        , rcConfigurable = Map.union (rcConfigurable right) (rcConfigurable left)
        , rcRunId = later (rcRunId left) (rcRunId right)
        , rcExtra = Map.union (rcExtra right) (rcExtra left)
        }
    later _ (Just value) = Just value
    later value Nothing = value

-- | Merge two callback specifications.
--
-- A plain handler list is added to the later manager, and two lists
-- concatenate. An empty specification leaves the other side unchanged.
mergeCallbacks :: CallbackSpec -> CallbackSpec -> CallbackSpec
mergeCallbacks NoCallbacks right = right
mergeCallbacks left NoCallbacks = left
mergeCallbacks (HandlerList left) (HandlerList right) =
  HandlerList (left <> right)
mergeCallbacks (HandlerList left) (ManagerCallbacks manager) =
  ManagerCallbacks
    manager {managerHandlers = left <> managerHandlers manager}
mergeCallbacks (ManagerCallbacks manager) (HandlerList right) =
  ManagerCallbacks
    manager {managerHandlers = managerHandlers manager <> right}
mergeCallbacks (ManagerCallbacks left) (ManagerCallbacks right) =
  ManagerCallbacks
    left
      { managerHandlers = managerHandlers left <> managerHandlers right
      , managerMetadata = Map.union (managerMetadata right) (managerMetadata left)
      , managerTags = nub (managerTags left <> managerTags right)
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
