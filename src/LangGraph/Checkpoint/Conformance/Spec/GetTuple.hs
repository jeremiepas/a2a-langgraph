-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the @get_tuple@ capability.
module LangGraph.Checkpoint.Conformance.Spec.GetTuple
  ( getTupleChecks
  ) where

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
  , PendingWrite (..)
  , ThreadId
  , checkpointNamespace
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapGetTuple)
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

-- | The 11 checks of the @get_tuple@ capability, in the order of the Python
-- suite.
getTupleChecks :: ConformanceValue v => [Check (CheckpointSaver v)]
getTupleChecks =
  [ Check
      "get_tuple_nonexistent_returns_none"
      CapGetTuple
      getTupleNonexistentReturnsNone
  , Check
      "get_tuple_latest_when_no_checkpoint_id"
      CapGetTuple
      getTupleLatestWhenNoCheckpointId
  , Check
      "get_tuple_specific_checkpoint_id"
      CapGetTuple
      getTupleSpecificCheckpointId
  , Check "get_tuple_config_structure" CapGetTuple getTupleConfigStructure
  , Check "get_tuple_checkpoint_fields" CapGetTuple getTupleCheckpointFields
  , Check "get_tuple_metadata" CapGetTuple getTupleMetadata
  , Check "get_tuple_parent_config" CapGetTuple getTupleParentConfig
  , Check "get_tuple_pending_writes" CapGetTuple getTuplePendingWrites
  , Check
      "get_tuple_pending_writes_in_writes_sort_key_order"
      CapGetTuple
      getTuplePendingWritesInWritesSortKeyOrder
  , Check "get_tuple_respects_namespace" CapGetTuple getTupleRespectsNamespace
  , Check
      "get_tuple_nonexistent_checkpoint_id"
      CapGetTuple
      getTupleNonexistentCheckpointId
  ]

-- | A missing thread returns no tuple.
getTupleNonexistentReturnsNone ::
  CheckpointSaver v -> IO (Maybe Text)
getTupleNonexistentReturnsNone saver = do
  let name = "get_tuple_nonexistent_returns_none"
  config <- generateConfig Nothing Nothing Nothing
  result <- saverGetTuple saver config
  pure $ case result of
    Left failure ->
      Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
    Right Nothing -> Nothing
    Right (Just _) -> Just (name <> ": expected no tuple for a missing thread")

-- | Without a checkpoint identifier the newest checkpoint is returned.
getTupleLatestWhenNoCheckpointId ::
  CheckpointSaver v -> IO (Maybe Text)
getTupleLatestWhenNoCheckpointId saver = do
  let name = "get_tuple_latest_when_no_checkpoint_id"
  seed <- generateConfig Nothing Nothing Nothing
  stored <- storeChain saver name (configThreadId seed) 3
  case stored of
    Left message -> pure (Just message)
    Right configs -> do
      latest <- generateConfig (Just (configThreadId seed)) Nothing Nothing
      result <- saverGetTuple saver latest
      pure $ case result of
        Left failure ->
          Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
        Right Nothing ->
          Just (name <> ": expected the latest checkpoint, got none")
        Right (Just tuple) ->
          nameFailure
            name
            ( firstFailure
                [ fieldMismatch
                    "checkpoint_id"
                    (configCheckpoint (last configs))
                    (configCheckpoint (tupleConfig tuple))
                , fieldMismatch
                    "metadata[step]"
                    (Just 2)
                    (metadataStep (tupleMetadata tuple))
                ]
            )

-- | An identifier returns that exact checkpoint.
getTupleSpecificCheckpointId ::
  CheckpointSaver v -> IO (Maybe Text)
getTupleSpecificCheckpointId saver = do
  let name = "get_tuple_specific_checkpoint_id"
  config1 <- generateConfig Nothing Nothing Nothing
  checkpoint1 <- generateCheckpoint Nothing Nothing Nothing Nothing
  stored1 <-
    storeCheckpoint
      saver
      name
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
          (configNamespace firstConfig)
          (configCheckpoint firstConfig)
      checkpoint2 <- generateCheckpoint Nothing Nothing Nothing Nothing
      stored2 <-
        storeCheckpoint
          saver
          name
          config2
          checkpoint2
          ((generateMetadata Map.empty) {metadataStep = Just 1})
          Map.empty
      case stored2 of
        Left message -> pure (Just message)
        Right _ -> do
          result <- saverGetTuple saver firstConfig
          pure $ case result of
            Left failure ->
              Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
            Right Nothing ->
              Just (name <> ": expected the requested checkpoint, got none")
            Right (Just tuple) ->
              nameFailure
                name
                ( fieldMismatch
                    "checkpoint_id"
                    (Just (checkpointId checkpoint1))
                    (configCheckpoint (tupleConfig tuple))
                )

-- | The tuple configuration names the thread, namespace and checkpoint.
getTupleConfigStructure ::
  CheckpointSaver v -> IO (Maybe Text)
getTupleConfigStructure saver = do
  let name = "get_tuple_config_structure"
  config <- generateConfig Nothing Nothing Nothing
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  stored <-
    storeCheckpoint
      saver
      name
      config
      checkpoint
      (generateMetadata Map.empty)
      Map.empty
  case stored of
    Left message -> pure (Just message)
    Right storedConfig -> do
      result <- saverGetTuple saver storedConfig
      pure $ case result of
        Left failure ->
          Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
        Right Nothing ->
          Just (name <> ": expected a checkpoint tuple, got none")
        Right (Just tuple) ->
          nameFailure
            name
            ( firstFailure
                [ fieldMismatch
                    "thread_id"
                    (configThreadId config)
                    (configThreadId (tupleConfig tuple))
                , fieldMismatch
                    "checkpoint_ns"
                    (CheckpointNamespace "")
                    (checkpointNamespace (tupleConfig tuple))
                , fieldMismatch
                    "checkpoint_id"
                    (Just (checkpointId checkpoint))
                    (configCheckpoint (tupleConfig tuple))
                ]
            )

-- | The checkpoint carries version 1, a timestamp, values, channel versions
-- and versions seen.
getTupleCheckpointFields ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
getTupleCheckpointFields saver = do
  let name = "get_tuple_checkpoint_fields"
      values = Map.singleton "k" (valueText "v")
      versions = Map.singleton "k" (VersionInt 1)
  config <- generateConfig Nothing Nothing Nothing
  checkpoint <-
    generateCheckpoint
      (Just (CheckpointId "cp-fields"))
      (Just values)
      (Just versions)
      Nothing
  stored <-
    storeCheckpoint
      saver
      name
      config
      checkpoint
      (generateMetadata Map.empty)
      versions
  case stored of
    Left message -> pure (Just message)
    Right storedConfig -> do
      result <- saverGetTuple saver storedConfig
      pure $ case result of
        Left failure ->
          Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
        Right Nothing ->
          Just (name <> ": expected a checkpoint tuple, got none")
        Right (Just tuple) ->
          let loaded = tupleCheckpoint tuple
              timestamp = Text.pack (show (checkpointTimestamp loaded))
           in nameFailure
                name
                ( firstFailure
                    [ fieldMismatch
                        "checkpoint_id"
                        (Just (checkpointId checkpoint))
                        (Just (checkpointId loaded))
                    , fieldMismatch "version" 1 (checkpointVersion loaded)
                    , fieldMismatch
                        "timestamp non-empty"
                        True
                        (not (Text.null timestamp))
                    , fieldMismatch
                        "channel_values"
                        values
                        (checkpointValues loaded)
                    , fieldMismatch
                        "channel_versions"
                        versions
                        (checkpointChannelVersions loaded)
                    , fieldMismatch
                        "versions_seen"
                        Map.empty
                        (checkpointVersionsSeen loaded)
                    ]
                )

-- | The metadata is returned with its source and step.
getTupleMetadata ::
  CheckpointSaver v -> IO (Maybe Text)
getTupleMetadata saver = do
  let name = "get_tuple_metadata"
      metadata =
        (generateMetadata Map.empty)
          { metadataSource = Just SourceInput
          , metadataStep = Just (-1)
          }
  config <- generateConfig Nothing Nothing Nothing
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  stored <-
    storeCheckpoint saver name config checkpoint metadata Map.empty
  case stored of
    Left message -> pure (Just message)
    Right storedConfig -> do
      result <- saverGetTuple saver storedConfig
      pure $ case result of
        Left failure ->
          Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
        Right Nothing ->
          Just (name <> ": expected a checkpoint tuple, got none")
        Right (Just tuple) ->
          nameFailure
            name
            ( firstFailure
                [ fieldMismatch
                    "metadata[source]"
                    (Just SourceInput)
                    (metadataSource (tupleMetadata tuple))
                , fieldMismatch
                    "metadata[step]"
                    (Just (-1))
                    (metadataStep (tupleMetadata tuple))
                ]
            )

-- | The parent link is present only for a checkpoint written with a parent.
getTupleParentConfig ::
  CheckpointSaver v -> IO (Maybe Text)
getTupleParentConfig saver = do
  let name = "get_tuple_parent_config"
  seed <- generateConfig Nothing Nothing Nothing
  stored <- storeChain saver name (configThreadId seed) 2
  case stored of
    Left message -> pure (Just message)
    Right configs -> do
      first <- getTuple saver name (configs !! 0)
      second <- getTuple saver name (configs !! 1)
      pure $ case (first, second) of
        (Left message, _) -> Just message
        (_, Left message) -> Just message
        (Right firstTuple, Right secondTuple) ->
          nameFailure
            name
            ( firstFailure
                [ fieldMismatch
                    "first parent_config"
                    Nothing
                    (tupleParentConfig firstTuple >>= configCheckpoint)
                , fieldMismatch
                    "second parent_config"
                    (configCheckpoint (configs !! 0))
                    (tupleParentConfig secondTuple >>= configCheckpoint)
                ]
            )

-- | The pending writes are returned with their task identifier, channel and
-- value.
getTuplePendingWrites ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
getTuplePendingWrites saver = do
  let name = "get_tuple_pending_writes"
      taskId = "task-get-tuple"
      expected = valueText "val"
  stored <- storeFreshCheckpoint saver name
  case stored of
    Left message -> pure (Just message)
    Right config -> do
      written <-
        writePending saver name config [("ch", expected)] taskId ""
      case written of
        Left message -> pure (Just message)
        Right () -> do
          result <- saverGetTuple saver config
          pure $ case result of
            Left failure ->
              Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
            Right Nothing ->
              Just (name <> ": expected a checkpoint tuple, got none")
            Right (Just tuple) ->
              let writes = maybe [] id (tuplePendingWrites tuple)
               in nameFailure
                    name
                    (case writes of
                      [] ->
                        Just "pending_writes: expected 1, got 0"
                      [write] ->
                        firstFailure
                          [ fieldMismatch
                              "pending_task_id"
                              taskId
                              (pendingTaskId write)
                          , fieldMismatch
                              "pending_channel"
                              "ch"
                              (pendingChannel write)
                          , fieldMismatch
                              "pending_value"
                              expected
                              (pendingValue write)
                          ]
                      _ ->
                        Just
                          ( "pending_writes: expected 1, got "
                              <> Text.pack (show (length writes))
                          )
                    )

-- | Pending writes are ordered by task path, not by writing order or task
-- identifier.
getTuplePendingWritesInWritesSortKeyOrder ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
getTuplePendingWritesInWritesSortKeyOrder saver = do
  let name = "get_tuple_pending_writes_in_writes_sort_key_order"
      requests =
        [ ([("ch", valueText "b")], "00000000-0000-0000-0000-000000000000", "~pull, 02")
        , ( [("ch", valueText "a1"), ("ch", valueText "a2")]
          , "ffffffff-ffff-ffff-ffff-ffffffffffff"
          , "~pull, 01"
          )
        , ( [("ch", valueText "input")]
          , "88888888-8888-8888-8888-888888888888"
          , ""
          )
        ]
      expected = map valueText ["input", "a1", "a2", "b"]
  stored <- storeFreshCheckpoint saver name
  case stored of
    Left message -> pure (Just message)
    Right config -> do
      written <- writeAll saver name config requests
      case written of
        Left message -> pure (Just message)
        Right () -> do
          result <- saverGetTuple saver config
          pure $ case result of
            Left failure ->
              Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
            Right Nothing ->
              Just (name <> ": expected a checkpoint tuple, got none")
            Right (Just tuple) ->
              nameFailure
                name
                ( fieldMismatch
                    "pending_writes"
                    expected
                    ( map pendingValue
                        (maybe [] id (tuplePendingWrites tuple))
                    )
                )

-- | The namespace of the configuration is respected.
getTupleRespectsNamespace ::
  CheckpointSaver v -> IO (Maybe Text)
getTupleRespectsNamespace saver = do
  let name = "get_tuple_respects_namespace"
      childNamespace = CheckpointNamespace "child:1"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  rootConfig <-
    generateConfig (Just thread) (Just (CheckpointNamespace "")) Nothing
  childConfig <- generateConfig (Just thread) (Just childNamespace) Nothing
  rootCheckpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  childCheckpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  rootStored <-
    storeCheckpoint
      saver
      name
      rootConfig
      rootCheckpoint
      (generateMetadata Map.empty)
      Map.empty
  case rootStored of
    Left message -> pure (Just message)
    Right storedRoot -> do
      childStored <-
        storeCheckpoint
          saver
          name
          childConfig
          childCheckpoint
          (generateMetadata Map.empty)
          Map.empty
      case childStored of
        Left message -> pure (Just message)
        Right storedChild -> do
          rootResult <- saverGetTuple saver storedRoot
          childResult <- saverGetTuple saver storedChild
          pure $ case (rootResult, childResult) of
            (Left failure, _) ->
              Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
            (_, Left failure) ->
              Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
            (Right Nothing, _) ->
              Just (name <> ": expected the root checkpoint, got none")
            (_, Right Nothing) ->
              Just (name <> ": expected the child checkpoint, got none")
            (Right (Just rootTuple), Right (Just childTuple)) ->
              nameFailure
                name
                ( firstFailure
                    [ fieldMismatch
                        "root checkpoint_id"
                        (Just (checkpointId rootCheckpoint))
                        (configCheckpoint (tupleConfig rootTuple))
                    , fieldMismatch
                        "root checkpoint_ns"
                        (CheckpointNamespace "")
                        (checkpointNamespace (tupleConfig rootTuple))
                    , fieldMismatch
                        "child checkpoint_id"
                        (Just (checkpointId childCheckpoint))
                        (configCheckpoint (tupleConfig childTuple))
                    , fieldMismatch
                        "child checkpoint_ns"
                        childNamespace
                        (checkpointNamespace (tupleConfig childTuple))
                    ]
                )

-- | A missing checkpoint identifier returns no tuple.
getTupleNonexistentCheckpointId ::
  CheckpointSaver v -> IO (Maybe Text)
getTupleNonexistentCheckpointId saver = do
  let name = "get_tuple_nonexistent_checkpoint_id"
  stored <- storeFreshCheckpoint saver name
  case stored of
    Left message -> pure (Just message)
    Right config -> do
      missing <-
        generateConfig
          (Just (configThreadId config))
          (configNamespace config)
          (Just (CheckpointId "missing"))
      result <- saverGetTuple saver missing
      pure $ case result of
        Left failure ->
          Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
        Right Nothing -> Nothing
        Right (Just _) ->
          Just (name <> ": expected no tuple for a missing identifier")

-- | Store a fresh checkpoint with default metadata.
storeFreshCheckpoint ::
  CheckpointSaver v -> Text -> IO (Either Text CheckpointConfig)
storeFreshCheckpoint saver name = do
  config <- generateConfig Nothing Nothing Nothing
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  storeCheckpoint
    saver
    name
    config
    checkpoint
    (generateMetadata Map.empty)
    Map.empty

-- | Store a chain of checkpoints on one thread, each naming its predecessor as
-- parent.
storeChain ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  Int ->
  IO (Either Text [CheckpointConfig])
storeChain saver name thread steps =
  go Nothing 0 []
  where
    go parent step stored
      | step >= steps = pure (Right (reverse stored))
      | otherwise = do
          config <-
            generateConfig
              (Just thread)
              Nothing
              (parent >>= configCheckpoint)
          checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
          result <-
            storeCheckpoint
              saver
              name
              config
              checkpoint
              ((generateMetadata Map.empty) {metadataStep = Just step})
              Map.empty
          case result of
            Left message -> pure (Left message)
            Right storedConfig ->
              go (Just storedConfig) (step + 1) (storedConfig : stored)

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

-- | Store the pending writes of one call.
writePending ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  [(Text, v)] ->
  Text ->
  Text ->
  IO (Either Text ())
writePending saver name config writes taskId taskPath = do
  result <- saverPutWrites saver config writes taskId taskPath
  pure $ case result of
    Left failure ->
      Left (name <> ": put_writes failed: " <> Text.pack (show failure))
    Right () -> Right ()

-- | Store the pending writes of several calls in order.
writeAll ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  [([(Text, v)], Text, Text)] ->
  IO (Either Text ())
writeAll _ _ _ [] = pure (Right ())
writeAll saver name config ((writes, taskId, taskPath) : rest) = do
  written <- writePending saver name config writes taskId taskPath
  case written of
    Left message -> pure (Left message)
    Right () -> writeAll saver name config rest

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

-- | Prefix a failure detail with the check name.
nameFailure :: Text -> Maybe Text -> Maybe Text
nameFailure name = fmap (\detail -> name <> ": " <> detail)

-- | The first failure in a list of comparisons.
firstFailure :: [Maybe Text] -> Maybe Text
firstFailure [] = Nothing
firstFailure (Nothing : rest) = firstFailure rest
firstFailure (failure : _) = failure
