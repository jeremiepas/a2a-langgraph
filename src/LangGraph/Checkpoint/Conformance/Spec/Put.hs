-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the @put@ capability.
module LangGraph.Checkpoint.Conformance.Spec.Put
  ( putChecks
  ) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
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
  , MetadataValue (..)
  , checkpointNamespace
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapPut)
  )
import LangGraph.Checkpoint.Conformance.Check
  ( Check (..)
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( generateCheckpoint
  , generateConfig
  , generateMetadata
  )
import LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue (..)
  )

-- | The 17 checks of the @put@ capability, in the order of the Python suite.
putChecks :: ConformanceValue v => [Check (CheckpointSaver v)]
putChecks =
  [ Check "put_returns_config" CapPut putReturnsConfig
  , Check "put_roundtrip" CapPut putRoundtrip
  , Check "put_preserves_channel_values" CapPut putPreservesChannelValues
  , Check "put_preserves_channel_versions" CapPut putPreservesChannelVersions
  , Check "put_preserves_versions_seen" CapPut putPreservesVersionsSeen
  , Check "put_preserves_metadata" CapPut putPreservesMetadata
  , Check "put_root_namespace" CapPut putRootNamespace
  , Check "put_child_namespace" CapPut putChildNamespace
  , Check "put_default_namespace" CapPut putDefaultNamespace
  , Check "put_multiple_checkpoints_same_thread" CapPut putMultipleCheckpointsSameThread
  , Check "put_multiple_threads_isolated" CapPut putMultipleThreadsIsolated
  , Check "put_parent_config" CapPut putParentConfig
  , Check "put_incremental_channel_update" CapPut putIncrementalChannelUpdate
  , Check "put_new_channel_added" CapPut putNewChannelAdded
  , Check "put_channel_removed" CapPut putChannelRemoved
  , Check "put_preserves_run_id" CapPut putPreservesRunId
  , Check "put_preserves_versions_seen_values" CapPut putPreservesVersionsSeenValues
  ]

-- | A put returns the configuration that names the stored checkpoint.
putReturnsConfig :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putReturnsConfig saver = do
  config <- generateConfig Nothing Nothing Nothing
  checkpoint <-
    generateCheckpoint
      Nothing
      (Just (Map.singleton "k" (valueText "v")))
      (Just (Map.singleton "k" (VersionInt 1)))
      Nothing
  result <-
    saverPut
      saver
      config
      checkpoint
      (generateMetadata Map.empty)
      (Map.singleton "k" (VersionInt 1))
  pure $ case result of
    Left failure ->
      Just
        ( name
            <> ": put failed: "
            <> Text.pack (show failure)
        )
    Right stored ->
      nameFailure
        name
        ( firstFailure
            [ fieldMismatch "thread_id" (configThreadId config) (configThreadId stored)
            , fieldMismatch
                "checkpoint_ns"
                (CheckpointNamespace "")
                (checkpointNamespace stored)
            , fieldMismatch
                "checkpoint_id"
                (Just (checkpointId checkpoint))
                (configCheckpoint stored)
            ]
        )
  where
    name = "put_returns_config"

-- | A stored checkpoint reads back with the same identifier and value.
putRoundtrip :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putRoundtrip saver = do
  config <- generateConfig Nothing Nothing Nothing
  let identifier = CheckpointId "cp1"
      values = Map.singleton "msg" (valueText "hello")
      versions = Map.singleton "msg" (VersionInt 1)
      metadata =
        (generateMetadata Map.empty)
          { metadataSource = Just SourceInput
          , metadataStep = Just (-1)
          }
  checkValues
    saver
    "put_roundtrip"
    config
    (Just identifier)
    (Just values)
    (Just versions)
    Nothing
    metadata
    versions
    ( \tuple ->
        firstFailure
          [ fieldMismatch
              "checkpoint_id"
              (Just identifier)
              (configCheckpoint (tupleConfig tuple))
          , fieldMismatch
              "channel_values"
              values
              (checkpointValues (tupleCheckpoint tuple))
          ]
    )

-- | Channel values of several kinds round-trip.
putPreservesChannelValues :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putPreservesChannelValues saver = do
  config <- generateConfig Nothing Nothing Nothing
  let values =
        Map.fromList
          [ ("str_val", valueText "hello")
          , ("int_val", valueInt 42)
          , ("list_val", valueList [1, 2, 3])
          , ("dict_val", valueRecord [("nested", 1)])
          ]
      versions = Map.map (const (VersionInt 1)) values
  checkValues
    saver
    "put_preserves_channel_values"
    config
    Nothing
    (Just values)
    (Just versions)
    Nothing
    (generateMetadata Map.empty)
    versions
    ( \tuple ->
        channelValuesMismatch values (checkpointValues (tupleCheckpoint tuple))
    )

-- | Channel versions round-trip.
putPreservesChannelVersions :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putPreservesChannelVersions saver = do
  config <- generateConfig Nothing Nothing Nothing
  let versions =
        Map.fromList
          [ ("a", VersionInt 1)
          , ("b", VersionInt 2)
          ]
      values =
        Map.fromList
          [ ("a", valueText "x")
          , ("b", valueText "y")
          ]
  checkValues
    saver
    "put_preserves_channel_versions"
    config
    Nothing
    (Just values)
    (Just versions)
    Nothing
    (generateMetadata Map.empty)
    versions
    ( \tuple ->
        versionsMismatch
          "channel_versions"
          versions
          (checkpointChannelVersions (tupleCheckpoint tuple))
    )

-- | Versions seen round-trip by key and by value.
putPreservesVersionsSeen :: CheckpointSaver v -> IO (Maybe Text)
putPreservesVersionsSeen saver = do
  config <- generateConfig Nothing Nothing Nothing
  let versionsSeen =
        Map.fromList
          [ ("node1", Map.singleton "ch" (VersionInt 1))
          , ("node2", Map.singleton "ch" (VersionInt 2))
          ]
  checkValues
    saver
    "put_preserves_versions_seen"
    config
    Nothing
    Nothing
    Nothing
    (Just versionsSeen)
    (generateMetadata Map.empty)
    Map.empty
    ( \tuple ->
        versionsSeenMismatch
          versionsSeen
          (checkpointVersionsSeen (tupleCheckpoint tuple))
    )

-- | Metadata round-trips with its source, step and custom keys.
putPreservesMetadata :: CheckpointSaver v -> IO (Maybe Text)
putPreservesMetadata saver = do
  config <- generateConfig Nothing Nothing Nothing
  let metadata =
        generateMetadata
          ( Map.fromList
              [ ("step", MetaInt 3)
              , ("custom_key", MetaText "custom_value")
              ]
          )
  checkValues
    saver
    "put_preserves_metadata"
    config
    Nothing
    Nothing
    Nothing
    Nothing
    metadata
    Map.empty
    ( \tuple ->
        let actual = tupleMetadata tuple
         in firstFailure
              [ fieldMismatch
                  "metadata[source]"
                  (Just SourceLoop)
                  (metadataSource actual)
              , fieldMismatch
                  "metadata[step]"
                  (Just 3)
                  (metadataStep actual)
              , fieldMismatch
                  "metadata[custom_key]"
                  (Just (MetaText "custom_value"))
                  (Map.lookup "custom_key" (metadataExtra actual))
              ]
    )

-- | The root namespace round-trips.
putRootNamespace :: CheckpointSaver v -> IO (Maybe Text)
putRootNamespace saver = do
  config <- generateConfig Nothing Nothing Nothing
  checkValues
    saver
    "put_root_namespace"
    config
    Nothing
    Nothing
    Nothing
    Nothing
    (generateMetadata Map.empty)
    Map.empty
    ( \tuple ->
        fieldMismatch
          "checkpoint_ns"
          (CheckpointNamespace "")
          (checkpointNamespace (tupleConfig tuple))
    )

-- | A child namespace round-trips.
putChildNamespace :: CheckpointSaver v -> IO (Maybe Text)
putChildNamespace saver = do
  let namespace = CheckpointNamespace "child:abc"
  config <- generateConfig Nothing (Just namespace) Nothing
  checkValues
    saver
    "put_child_namespace"
    config
    Nothing
    Nothing
    Nothing
    Nothing
    (generateMetadata Map.empty)
    Map.empty
    ( \tuple ->
        fieldMismatch
          "checkpoint_ns"
          namespace
          (checkpointNamespace (tupleConfig tuple))
    )

-- | A configuration without a namespace defaults to the root.
putDefaultNamespace :: CheckpointSaver v -> IO (Maybe Text)
putDefaultNamespace saver = do
  generated <- generateConfig Nothing Nothing Nothing
  let config = generated {configNamespace = Nothing}
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  stored <-
    storeCheckpoint
      saver
      "put_default_namespace"
      config
      checkpoint
      (generateMetadata Map.empty)
      Map.empty
  case stored of
    Left message -> pure (Just message)
    Right _ -> do
      result <- getTuple saver "put_default_namespace" config
      pure $ case result of
        Left message -> Just message
        Right tuple ->
          nameFailure
            "put_default_namespace"
            ( fieldMismatch
                "checkpoint_ns"
                (CheckpointNamespace "")
                (checkpointNamespace (tupleConfig tuple))
            )

-- | Three checkpoints on one thread are all retrievable.
putMultipleCheckpointsSameThread :: CheckpointSaver v -> IO (Maybe Text)
putMultipleCheckpointsSameThread saver = do
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <- storeChain thread Nothing 0 []
  case stored of
    Left message -> pure (Just message)
    Right checkpoints -> do
      tuples <- mapM readStored checkpoints
      pure $ case sequence tuples of
        Left message -> Just message
        Right values ->
          nameFailure
            "put_multiple_checkpoints_same_thread"
            ( firstFailure
                [ fieldMismatch
                    "checkpoint_id"
                    (Just identifier)
                    (configCheckpoint (tupleConfig tuple))
                | (identifier, tuple) <- values
                ]
            )
  where
    storeChain _ _ 3 stored = pure (Right (reverse stored))
    storeChain thread parent step stored = do
      config <-
        generateConfig
          (Just thread)
          Nothing
          (parent >>= configCheckpoint)
      checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
      result <-
        storeCheckpoint
          saver
          "put_multiple_checkpoints_same_thread"
          config
          checkpoint
          ((generateMetadata Map.empty) {metadataStep = Just step})
          Map.empty
      case result of
        Left message -> pure (Left message)
        Right storedConfig ->
          storeChain
            thread
            (Just storedConfig)
            (step + 1)
            ((checkpointId checkpoint, storedConfig) : stored)

    readStored (identifier, config) = do
      result <- getTuple saver "put_multiple_checkpoints_same_thread" config
      pure $ fmap ((,) identifier) result

-- | Two threads stay isolated.
putMultipleThreadsIsolated :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putMultipleThreadsIsolated saver = do
  config1 <- generateConfig Nothing Nothing Nothing
  config2 <- generateConfig Nothing Nothing Nothing
  let values1 = Map.singleton "x" (valueText "thread1")
      values2 = Map.singleton "x" (valueText "thread2")
      versions = Map.singleton "x" (VersionInt 1)
  checkpoint1 <- generateCheckpoint Nothing (Just values1) (Just versions) Nothing
  checkpoint2 <- generateCheckpoint Nothing (Just values2) (Just versions) Nothing
  first <-
    storeAndRead
      saver
      "put_multiple_threads_isolated"
      config1
      checkpoint1
      (generateMetadata Map.empty)
      versions
  second <-
    storeAndRead
      saver
      "put_multiple_threads_isolated"
      config2
      checkpoint2
      (generateMetadata Map.empty)
      versions
  pure $ case (first, second) of
    (Left message, _) -> Just message
    (_, Left message) -> Just message
    (Right tuple1, Right tuple2) ->
      nameFailure
        "put_multiple_threads_isolated"
        ( firstFailure
            [ fieldMismatch
                "thread1 channel_values[x]"
                (Just (valueText "thread1"))
                (Map.lookup "x" (checkpointValues (tupleCheckpoint tuple1)))
            , fieldMismatch
                "thread2 channel_values[x]"
                (Just (valueText "thread2"))
                (Map.lookup "x" (checkpointValues (tupleCheckpoint tuple2)))
            ]
        )

-- | A second checkpoint names the first as its parent.
putParentConfig :: CheckpointSaver v -> IO (Maybe Text)
putParentConfig saver = do
  config1 <- generateConfig Nothing Nothing Nothing
  checkpoint1 <- generateCheckpoint Nothing Nothing Nothing Nothing
  stored1 <-
    storeCheckpoint
      saver
      "put_parent_config"
      config1
      checkpoint1
      ((generateMetadata Map.empty) {metadataStep = Just 0})
      Map.empty
  case stored1 of
    Left message -> pure (Just message)
    Right firstConfig -> do
      config2 <-
        generateConfig
          (Just (configThreadId firstConfig))
          Nothing
          (configCheckpoint firstConfig)
      checkpoint2 <- generateCheckpoint Nothing Nothing Nothing Nothing
      stored2 <-
        storeCheckpoint
          saver
          "put_parent_config"
          config2
          checkpoint2
          ((generateMetadata Map.empty) {metadataStep = Just 1})
          Map.empty
      case stored2 of
        Left message -> pure (Just message)
        Right secondConfig -> do
          result <- getTuple saver "put_parent_config" secondConfig
          pure $ case result of
            Left message -> Just message
            Right tuple ->
              nameFailure
                "put_parent_config"
                ( fieldMismatch
                    "parent_config checkpoint_id"
                    (configCheckpoint firstConfig)
                    (tupleParentConfig tuple >>= configCheckpoint)
                )

-- | An incremental update keeps the unchanged channel and the first checkpoint.
putIncrementalChannelUpdate :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putIncrementalChannelUpdate saver = do
  seed <- generateConfig Nothing Nothing Nothing
  let values1 =
        Map.fromList
          [ ("a", valueText "v1")
          , ("b", valueText "v2")
          ]
      versions1 =
        Map.fromList
          [ ("a", VersionInt 1)
          , ("b", VersionInt 1)
          ]
      values2 =
        Map.fromList
          [ ("a", valueText "v1_updated")
          , ("b", valueText "v2")
          ]
      versions2 =
        Map.fromList
          [ ("a", VersionInt 2)
          , ("b", VersionInt 1)
          ]
  checkpoint1 <-
    generateCheckpoint
      (Just (CheckpointId "cp1"))
      (Just values1)
      (Just versions1)
      Nothing
  stored1 <-
    storeCheckpoint
      saver
      "put_incremental_channel_update"
      seed
      checkpoint1
      ((generateMetadata Map.empty) {metadataStep = Just 0})
      versions1
  case stored1 of
    Left message -> pure (Just message)
    Right firstConfig -> do
      checkpoint2 <-
        generateCheckpoint
          (Just (CheckpointId "cp2"))
          (Just values2)
          (Just versions2)
          Nothing
      stored2 <-
        storeCheckpoint
          saver
          "put_incremental_channel_update"
          firstConfig
          checkpoint2
          ((generateMetadata Map.empty) {metadataStep = Just 1})
          (Map.singleton "a" (VersionInt 2))
      case stored2 of
        Left message -> pure (Just message)
        Right secondConfig -> do
          second <- getTuple saver "put_incremental_channel_update" secondConfig
          first <- getTuple saver "put_incremental_channel_update" firstConfig
          pure $ case (second, first) of
            (Left message, _) -> Just message
            (_, Left message) -> Just message
            (Right secondTuple, Right firstTuple) ->
              nameFailure
                "put_incremental_channel_update"
                ( firstFailure
                    [ fieldMismatch
                        "channel_values[a] of the second checkpoint"
                        (Just (valueText "v1_updated"))
                        (Map.lookup "a" (checkpointValues (tupleCheckpoint secondTuple)))
                    , fieldMismatch
                        "channel_values[b] of the second checkpoint"
                        (Just (valueText "v2"))
                        (Map.lookup "b" (checkpointValues (tupleCheckpoint secondTuple)))
                    , fieldMismatch
                        "channel_values[a] of the first checkpoint"
                        (Just (valueText "v1"))
                        (Map.lookup "a" (checkpointValues (tupleCheckpoint firstTuple)))
                    ]
                )

-- | A new channel appears in a later checkpoint.
putNewChannelAdded :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putNewChannelAdded saver = do
  seed <- generateConfig Nothing Nothing Nothing
  let values1 = Map.singleton "a" (valueText "v1")
      versions1 = Map.singleton "a" (VersionInt 1)
      values2 =
        Map.fromList
          [ ("a", valueText "v1")
          , ("b", valueText "new_channel")
          ]
      versions2 =
        Map.fromList
          [ ("a", VersionInt 1)
          , ("b", VersionInt 1)
          ]
  checkpoint1 <-
    generateCheckpoint
      (Just (CheckpointId "cp1"))
      (Just values1)
      (Just versions1)
      Nothing
  stored1 <-
    storeCheckpoint
      saver
      "put_new_channel_added"
      seed
      checkpoint1
      ((generateMetadata Map.empty) {metadataStep = Just 0})
      versions1
  case stored1 of
    Left message -> pure (Just message)
    Right firstConfig -> do
      checkpoint2 <-
        generateCheckpoint
          (Just (CheckpointId "cp2"))
          (Just values2)
          (Just versions2)
          Nothing
      stored2 <-
        storeCheckpoint
          saver
          "put_new_channel_added"
          firstConfig
          checkpoint2
          ((generateMetadata Map.empty) {metadataStep = Just 1})
          (Map.singleton "b" (VersionInt 1))
      case stored2 of
        Left message -> pure (Just message)
        Right secondConfig -> do
          result <- getTuple saver "put_new_channel_added" secondConfig
          pure $ case result of
            Left message -> Just message
            Right tuple ->
              nameFailure
                "put_new_channel_added"
                ( firstFailure
                    [ fieldMismatch
                        "channel_values[a]"
                        (Just (valueText "v1"))
                        (Map.lookup "a" (checkpointValues (tupleCheckpoint tuple)))
                    , fieldMismatch
                        "channel_values[b]"
                        (Just (valueText "new_channel"))
                        (Map.lookup "b" (checkpointValues (tupleCheckpoint tuple)))
                    ]
                )

-- | A dropped channel is absent from the loaded values.
putChannelRemoved :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putChannelRemoved saver = do
  seed <- generateConfig Nothing Nothing Nothing
  let values1 =
        Map.fromList
          [ ("a", valueText "v1")
          , ("b", valueText "v2")
          ]
      versions1 =
        Map.fromList
          [ ("a", VersionInt 1)
          , ("b", VersionInt 1)
          ]
      values2 = Map.singleton "a" (valueText "v1_updated")
      versions2 = Map.singleton "a" (VersionInt 2)
  checkpoint1 <-
    generateCheckpoint
      (Just (CheckpointId "cp1"))
      (Just values1)
      (Just versions1)
      Nothing
  stored1 <-
    storeCheckpoint
      saver
      "put_channel_removed"
      seed
      checkpoint1
      ((generateMetadata Map.empty) {metadataStep = Just 0})
      versions1
  case stored1 of
    Left message -> pure (Just message)
    Right firstConfig -> do
      checkpoint2 <-
        generateCheckpoint
          (Just (CheckpointId "cp2"))
          (Just values2)
          (Just versions2)
          Nothing
      stored2 <-
        storeCheckpoint
          saver
          "put_channel_removed"
          firstConfig
          checkpoint2
          ((generateMetadata Map.empty) {metadataStep = Just 1})
          versions2
      case stored2 of
        Left message -> pure (Just message)
        Right secondConfig -> do
          result <- getTuple saver "put_channel_removed" secondConfig
          pure $ case result of
            Left message -> Just message
            Right tuple ->
              nameFailure
                "put_channel_removed"
                ( firstFailure
                    [ fieldMismatch
                        "channel_values[a]"
                        (Just (valueText "v1_updated"))
                        (Map.lookup "a" (checkpointValues (tupleCheckpoint tuple)))
                    , fieldMismatch
                        "channel_values[b]"
                        False
                        (Map.member "b" (checkpointValues (tupleCheckpoint tuple)))
                    ]
                )

-- | The run identifier survives a put and a read.
putPreservesRunId :: CheckpointSaver v -> IO (Maybe Text)
putPreservesRunId saver = do
  config <- generateConfig Nothing Nothing Nothing
  let runId = "put-run-id"
      metadata =
        generateMetadata
          (Map.singleton "run_id" (MetaText runId))
  checkValues
    saver
    "put_preserves_run_id"
    config
    Nothing
    Nothing
    Nothing
    Nothing
    metadata
    Map.empty
    ( \tuple ->
        fieldMismatch
          "metadata[run_id]"
          (Just runId)
          (metadataRunId (tupleMetadata tuple))
    )

-- | Versions seen values, not only keys, round-trip.
putPreservesVersionsSeenValues :: CheckpointSaver v -> IO (Maybe Text)
putPreservesVersionsSeenValues saver = do
  config <- generateConfig Nothing Nothing Nothing
  let versionsSeen =
        Map.fromList
          [ ( "node1"
            , Map.fromList
                [ ("ch_a", VersionInt 1)
                , ("ch_b", VersionInt 2)
                ]
            )
          , ("node2", Map.singleton "ch_a" (VersionInt 3))
          ]
  checkValues
    saver
    "put_preserves_versions_seen_values"
    config
    Nothing
    Nothing
    Nothing
    (Just versionsSeen)
    (generateMetadata Map.empty)
    Map.empty
    ( \tuple ->
        versionsSeenMismatch
          versionsSeen
          (checkpointVersionsSeen (tupleCheckpoint tuple))
    )

-- | Store a generated checkpoint and validate its read tuple.
checkValues ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  Maybe CheckpointId ->
  Maybe (Map Text v) ->
  Maybe ChannelVersions ->
  Maybe (Map Text ChannelVersions) ->
  CheckpointMetadata ->
  ChannelVersions ->
  (CheckpointTuple v -> Maybe Text) ->
  IO (Maybe Text)
checkValues
  saver
  name
  config
  identifier
  values
  versions
  versionsSeen
  metadata
  newVersions
  validate = do
    checkpoint <-
      generateCheckpoint identifier values versions versionsSeen
    checkStored saver name config checkpoint metadata newVersions validate

-- | Store a checkpoint and validate the tuple read back from its configuration.
checkStored ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  Checkpoint v ->
  CheckpointMetadata ->
  ChannelVersions ->
  (CheckpointTuple v -> Maybe Text) ->
  IO (Maybe Text)
checkStored saver name config checkpoint metadata newVersions validate = do
  result <- storeAndRead saver name config checkpoint metadata newVersions
  pure $ case result of
    Left message -> Just message
    Right tuple -> nameFailure name (validate tuple)

-- | Store a checkpoint and read the tuple its returned configuration names.
storeAndRead ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  Checkpoint v ->
  CheckpointMetadata ->
  ChannelVersions ->
  IO (Either Text (CheckpointTuple v))
storeAndRead saver name config checkpoint metadata newVersions = do
  stored <- storeCheckpoint saver name config checkpoint metadata newVersions
  case stored of
    Left message -> pure (Left message)
    Right storedConfig -> getTuple saver name storedConfig

-- | Store a checkpoint, naming the check in a failure.
storeCheckpoint ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  Checkpoint v ->
  CheckpointMetadata ->
  ChannelVersions ->
  IO (Either Text CheckpointConfig)
storeCheckpoint saver name config checkpoint metadata newVersions = do
  result <- saverPut saver config checkpoint metadata newVersions
  pure $ case result of
    Left failure ->
      Left (name <> ": put failed: " <> Text.pack (show failure))
    Right stored -> Right stored

-- | Read a checkpoint tuple, naming the check in a failure.
getTuple ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  IO (Either Text (CheckpointTuple v))
getTuple saver name config = do
  result <- saverGetTuple saver config
  pure $ case result of
    Left failure ->
      Left (name <> ": get_tuple failed: " <> Text.pack (show failure))
    Right Nothing -> Left (name <> ": expected a checkpoint tuple, got none")
    Right (Just tuple) -> Right tuple

-- | Report a differing field, with its expected and actual values.
fieldMismatch :: (Eq a, Show a) => Text -> a -> a -> Maybe Text
fieldMismatch field expected actual
  | expected == actual = Nothing
  | otherwise =
      Just
        ( field
            <> ": expected "
            <> Text.pack (show expected)
            <> ", got "
            <> Text.pack (show actual)
        )

-- | Report the first differing channel value.
channelValuesMismatch :: (Eq v, Show v) => Map Text v -> Map Text v -> Maybe Text
channelValuesMismatch expected actual =
  firstFailure
    [ case Map.lookup channel actual of
        Nothing -> Just ("channel_values[" <> channel <> "]: missing")
        Just actualValue
          | actualValue == expectedValue -> Nothing
          | otherwise ->
              Just
                ( "channel_values["
                    <> channel
                    <> "]: expected "
                    <> Text.pack (show expectedValue)
                    <> ", got "
                    <> Text.pack (show actualValue)
                )
    | (channel, expectedValue) <- Map.toList expected
    ]

-- | Report the first differing version of an expected channel-version map.
versionsMismatch :: Text -> ChannelVersions -> ChannelVersions -> Maybe Text
versionsMismatch field expected actual =
  firstFailure
    [ case Map.lookup channel actual of
        Nothing -> Just (field <> "[" <> channel <> "]: missing")
        Just actualVersion
          | sameVersion expectedVersion actualVersion -> Nothing
          | otherwise ->
              Just
                ( field
                    <> "["
                    <> channel
                    <> "]: expected "
                    <> Text.pack (show expectedVersion)
                    <> ", got "
                    <> Text.pack (show actualVersion)
                )
    | (channel, expectedVersion) <- Map.toList expected
    ]

-- | Report the first differing versions-seen entry.
versionsSeenMismatch ::
  Map Text ChannelVersions ->
  Map Text ChannelVersions ->
  Maybe Text
versionsSeenMismatch expected actual =
  firstFailure
    [ case Map.lookup node actual of
        Nothing -> Just ("versions_seen[" <> node <> "]: missing")
        Just actualVersions ->
          versionsMismatch
            ("versions_seen[" <> node <> "]")
            nodeVersions
            actualVersions
    | (node, nodeVersions) <- Map.toList expected
    ]

-- | Compare two versions the way the Python suite does: by the integer part
-- before a decimal point, so an integer stored as text still matches.
sameVersion :: ChannelVersion -> ChannelVersion -> Bool
sameVersion expected actual =
  versionIntegerPart expected == versionIntegerPart actual

-- | The integer part of a channel version.
versionIntegerPart :: ChannelVersion -> Text
versionIntegerPart version =
  Text.takeWhile (/= '.') $ case version of
    VersionInt number -> Text.pack (show number)
    VersionFloat number -> Text.pack (show number)
    VersionText text -> text

-- | Prefix a failure detail with the check name.
nameFailure :: Text -> Maybe Text -> Maybe Text
nameFailure name = fmap (\detail -> name <> ": " <> detail)

-- | The first failure in a list of comparisons.
firstFailure :: [Maybe Text] -> Maybe Text
firstFailure [] = Nothing
firstFailure (Nothing : rest) = firstFailure rest
firstFailure (failure : _) = failure
