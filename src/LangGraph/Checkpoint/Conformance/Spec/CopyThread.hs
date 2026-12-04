-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the @copy_thread@ capability.
module LangGraph.Checkpoint.Conformance.Spec.CopyThread
  ( copyThreadChecks
  ) where

import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( ChannelVersion (VersionInt)
  , Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointTuple (..)
  , PendingWrite (..)
  , ThreadId
  , rootConfig
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapCopyThread)
  )
import LangGraph.Checkpoint.Conformance.Check
  ( Check (..)
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( compareTuple
  , generateConfig
  , generateMetadata
  , putTestCheckpoint
  )
import LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue (valueText)
  )

-- | The 8 checks of the @copy_thread@ capability, in the order of the Python
-- suite.
copyThreadChecks :: ConformanceValue v => [Check (CheckpointSaver v)]
copyThreadChecks =
  [ Check "copy_thread_basic" CapCopyThread copyThreadBasic
  , Check
      "copy_thread_all_checkpoints"
      CapCopyThread
      copyThreadAllCheckpoints
  , Check
      "copy_thread_preserves_metadata"
      CapCopyThread
      copyThreadPreservesMetadata
  , Check
      "copy_thread_preserves_namespaces"
      CapCopyThread
      copyThreadPreservesNamespaces
  , Check
      "copy_thread_preserves_writes"
      CapCopyThread
      copyThreadPreservesWrites
  , Check
      "copy_thread_preserves_ordering"
      CapCopyThread
      copyThreadPreservesOrdering
  , Check
      "copy_thread_source_unchanged"
      CapCopyThread
      copyThreadSourceUnchanged
  , Check
      "copy_thread_nonexistent_source"
      CapCopyThread
      copyThreadNonexistentSource
  ]

-- | A copy creates three checkpoints on the target thread.
copyThreadBasic :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
copyThreadBasic saver = do
  let name = "copy_thread_basic"
  prepared <- setupSourceThread saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right source -> do
      copied <-
        copyThread saver name (sourceThreadId source) (sourceTargetId source)
      case copied of
        Just failure -> pure (Just failure)
        Nothing -> do
          listed <- listTuples saver name (rootConfig (sourceTargetId source))
          pure
            ( either
                Just
                (nameFailure name . expectCount "checkpoints" 3)
                listed
            )

-- | Every checkpoint is copied, not only the newest.
copyThreadAllCheckpoints ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
copyThreadAllCheckpoints saver = do
  let name = "copy_thread_all_checkpoints"
  prepared <- setupSourceThread saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right source -> do
      before <- listTuples saver name (rootConfig (sourceThreadId source))
      case before of
        Left failure -> pure (Just failure)
        Right expected -> do
          copied <-
            copyThread saver name (sourceThreadId source) (sourceTargetId source)
          case copied of
            Just failure -> pure (Just failure)
            Nothing -> do
              after <- listTuples saver name (rootConfig (sourceTargetId source))
              pure
                ( either
                    Just
                    (nameFailure name . expectCopiedCheckpoints expected)
                    after
                )

-- | The metadata of every checkpoint is preserved.
copyThreadPreservesMetadata ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
copyThreadPreservesMetadata saver = do
  let name = "copy_thread_preserves_metadata"
  prepared <- setupSourceThread saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right source -> do
      before <- listTuples saver name (rootConfig (sourceThreadId source))
      case before of
        Left failure -> pure (Just failure)
        Right expected -> do
          copied <-
            copyThread saver name (sourceThreadId source) (sourceTargetId source)
          case copied of
            Just failure -> pure (Just failure)
            Nothing -> do
              after <- listTuples saver name (rootConfig (sourceTargetId source))
              pure
                ( either
                    Just
                    (nameFailure name . expectCopiedMetadata expected)
                    after
                )

-- | The root namespace and the child namespace are preserved.
copyThreadPreservesNamespaces ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
copyThreadPreservesNamespaces saver = do
  let name = "copy_thread_preserves_namespaces"
      childNamespace = CheckpointNamespace "child:1"
  seed <- generateConfig Nothing Nothing Nothing
  targetSeed <- generateConfig Nothing Nothing Nothing
  let sourceThread = configThreadId seed
      targetThread = configThreadId targetSeed
  rootStored <-
    storeCopyCheckpoint saver name sourceThread Nothing 0
  case rootStored of
    Left failure -> pure (Just failure)
    Right rootConfig' -> do
      childStored <-
        storeCopyCheckpoint saver name sourceThread (Just childNamespace) 1
      case childStored of
        Left failure -> pure (Just failure)
        Right childConfig' -> do
          copied <- copyThread saver name sourceThread targetThread
          case copied of
            Just failure -> pure (Just failure)
            Nothing -> do
              rootListConfig <-
                generateConfig
                  (Just targetThread)
                  (Just (CheckpointNamespace ""))
                  Nothing
              childListConfig <-
                generateConfig
                  (Just targetThread)
                  (Just childNamespace)
                  Nothing
              rootListed <- listTuples saver name rootListConfig
              childListed <- listTuples saver name childListConfig
              pure $ case (rootListed, childListed) of
                (Left failure, _) -> Just failure
                (_, Left failure) -> Just failure
                (Right roots, Right children) ->
                  nameFailure
                    name
                    ( firstFailure
                        [ expectCount "root checkpoints" 1 roots
                        , expectCount "child checkpoints" 1 children
                        , expectIds
                            [configCheckpoint rootConfig']
                            (map (configCheckpoint . tupleConfig) roots)
                        , expectIds
                            [configCheckpoint childConfig']
                            (map (configCheckpoint . tupleConfig) children)
                        ]
                    )

-- | The pending writes of the newest checkpoint are copied.
copyThreadPreservesWrites ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
copyThreadPreservesWrites saver = do
  let name = "copy_thread_preserves_writes"
      taskId = "copy-thread-task"
      channel = "ch"
      value = valueText "pending"
  prepared <- setupSourceThread saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right source ->
      case reverse (sourceConfigs source) of
        [] -> pure (Just (name <> ": expected a stored source checkpoint"))
        newest : _ -> do
          written <-
            saverPutWrites saver newest [(channel, value)] taskId ""
          case written of
            Left failure ->
              pure
                ( Just
                    (name <> ": put_writes failed: " <> Text.pack (show failure))
                )
            Right () -> do
              copied <-
                copyThread
                  saver
                  name
                  (sourceThreadId source)
                  (sourceTargetId source)
              case copied of
                Just failure -> pure (Just failure)
                Nothing -> do
                  target <- generateConfig (Just (sourceTargetId source)) Nothing Nothing
                  result <- saverGetTuple saver target
                  pure $ case result of
                    Left failure ->
                      Just
                        (name <> ": get_tuple failed: " <> Text.pack (show failure))
                    Right Nothing ->
                      Just (name <> ": expected the copied checkpoint, got none")
                    Right (Just tuple) ->
                      nameFailure
                        name
                        (expectSingleWrite taskId channel value tuple)

-- | The newest-first order is preserved.
copyThreadPreservesOrdering ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
copyThreadPreservesOrdering saver = do
  let name = "copy_thread_preserves_ordering"
  prepared <- setupSourceThread saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right source -> do
      before <- listTuples saver name (rootConfig (sourceThreadId source))
      case before of
        Left failure -> pure (Just failure)
        Right expected -> do
          copied <-
            copyThread saver name (sourceThreadId source) (sourceTargetId source)
          case copied of
            Just failure -> pure (Just failure)
            Nothing -> do
              after <- listTuples saver name (rootConfig (sourceTargetId source))
              pure
                ( either
                    Just
                    ( \actual ->
                        nameFailure
                          name
                          ( firstFailure
                              [ expectCount "checkpoints" (length expected) actual
                              , expectIds
                                  (map (configCheckpoint . tupleConfig) expected)
                                  (map (configCheckpoint . tupleConfig) actual)
                              ]
                          )
                    )
                    after
                )

-- | The source thread is unchanged by the copy.
copyThreadSourceUnchanged ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
copyThreadSourceUnchanged saver = do
  let name = "copy_thread_source_unchanged"
  prepared <- setupSourceThread saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right source -> do
      before <- listTuples saver name (rootConfig (sourceThreadId source))
      case before of
        Left failure -> pure (Just failure)
        Right expected -> do
          copied <-
            copyThread saver name (sourceThreadId source) (sourceTargetId source)
          case copied of
            Just failure -> pure (Just failure)
            Nothing -> do
              after <- listTuples saver name (rootConfig (sourceThreadId source))
              pure
                ( either
                    Just
                    ( \actual ->
                        nameFailure
                          name
                          ( firstFailure
                              [ expectCount "checkpoints" (length expected) actual
                              , expectSameTuples expected actual
                              ]
                          )
                    )
                    after
                )

-- | A source thread that does not exist leaves the target empty.
copyThreadNonexistentSource ::
  CheckpointSaver v -> IO (Maybe Text)
copyThreadNonexistentSource saver = do
  let name = "copy_thread_nonexistent_source"
  source <- generateConfig Nothing Nothing Nothing
  targetSeed <- generateConfig Nothing Nothing Nothing
  let targetThread = configThreadId targetSeed
  -- The Python suite accepts either a successful copy or a known error; the
  -- target must be empty either way.
  _ <-
    saverCopyThread
      saver
      (configThreadId source)
      targetThread
  listed <- listTuples saver name (rootConfig targetThread)
  pure
    ( either
        Just
        (nameFailure name . expectCount "checkpoints" 0)
        listed
    )

-- | A source thread prepared by the copy checks.
data SourceThread = SourceThread
  { -- | The thread that holds the checkpoints to copy.
    sourceThreadId :: ThreadId
  , -- | The empty thread that receives the copy.
    sourceTargetId :: ThreadId
  , -- | The configurations of the source checkpoints, oldest first.
    sourceConfigs :: [CheckpointConfig]
  }

-- | Store three chained checkpoints on a fresh source thread.
setupSourceThread ::
  ConformanceValue v =>
  CheckpointSaver v ->
  Text ->
  IO (Either Text SourceThread)
setupSourceThread saver name = do
  seed <- generateConfig Nothing Nothing Nothing
  targetSeed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
      targetThread = configThreadId targetSeed
  stored <- go thread Nothing 0 []
  pure
    ( fmap
        (\configs -> SourceThread thread targetThread configs)
        stored
    )
  where
    go thread parent step stored
      | step >= 3 = pure (Right (reverse stored))
      | otherwise = do
          let values =
                Map.singleton
                  "ch"
                  (valueText ("value-" <> Text.pack (show step)))
              versions = Map.singleton "ch" (VersionInt (step + 1))
              metadata =
                (generateMetadata Map.empty) {metadataStep = Just step}
          result <-
            putTestCheckpoint
              saver
              (Just thread)
              Nothing
              parent
              (Just values)
              (Just versions)
              (Just metadata)
              (Just versions)
          case result of
            Left failure ->
              pure
                ( Left
                    (name <> ": put failed: " <> Text.pack (show failure))
                )
            Right config ->
              go thread (Just config) (step + 1) (config : stored)

-- | Store one checkpoint for the namespace check.
storeCopyCheckpoint ::
  ConformanceValue v =>
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  Maybe CheckpointNamespace ->
  Int ->
  IO (Either Text CheckpointConfig)
storeCopyCheckpoint saver name thread namespace step = do
  let values =
        Map.singleton "ch" (valueText ("namespace-" <> Text.pack (show step)))
      versions = Map.singleton "ch" (VersionInt 1)
      metadata = (generateMetadata Map.empty) {metadataStep = Just step}
  result <-
    putTestCheckpoint
      saver
      (Just thread)
      namespace
      Nothing
      (Just values)
      (Just versions)
      (Just metadata)
      (Just versions)
  pure $ case result of
    Left failure ->
      Left (name <> ": put failed: " <> Text.pack (show failure))
    Right config -> Right config

-- | Copy every checkpoint of a source thread to a target thread.
copyThread ::
  CheckpointSaver v -> Text -> ThreadId -> ThreadId -> IO (Maybe Text)
copyThread saver name source target = do
  result <- saverCopyThread saver source target
  pure $ case result of
    Left failure ->
      Just (name <> ": copy_thread failed: " <> Text.pack (show failure))
    Right () -> Nothing

-- | List the checkpoint tuples addressed by a configuration.
listTuples ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  IO (Either Text [CheckpointTuple v])
listTuples saver name config = do
  result <- saverList saver (Just config) Map.empty Nothing Nothing
  pure $ case result of
    Left failure ->
      Left (name <> ": list failed: " <> Text.pack (show failure))
    Right tuples -> Right tuples

-- | Expect a copied listing to agree with the source in identifier, values and
-- metadata.
expectCopiedCheckpoints ::
  (Eq v, Show v) =>
  [CheckpointTuple v] ->
  [CheckpointTuple v] ->
  Maybe Text
expectCopiedCheckpoints expected actual =
  firstFailure
    [ expectCount "checkpoints" (length expected) actual
    , if length expected == length actual
        then firstFailure (zipWith compareOne expected actual)
        else Nothing
    ]
  where
    compareOne source target =
      firstFailure
        [ fieldMismatch
            "checkpoint_id"
            (checkpointId (tupleCheckpoint source))
            (checkpointId (tupleCheckpoint target))
        , fieldMismatch
            "channel_values"
            (checkpointValues (tupleCheckpoint source))
            (checkpointValues (tupleCheckpoint target))
        , fieldMismatch
            "metadata"
            (tupleMetadata source)
            (tupleMetadata target)
        ]

-- | Expect copied metadata to agree with the source in order.
expectCopiedMetadata ::
  [CheckpointTuple v] -> [CheckpointTuple v] -> Maybe Text
expectCopiedMetadata expected actual =
  firstFailure
    [ expectCount "checkpoints" (length expected) actual
    , if length expected == length actual
        then
          firstFailure
            ( zipWith
                ( \source target ->
                    fieldMismatch
                      "metadata"
                      (tupleMetadata source)
                      (tupleMetadata target)
                )
                expected
                actual
            )
        else Nothing
    ]

-- | Expect the target tuples to agree with the source tuples field by field.
expectSameTuples ::
  Eq v => [CheckpointTuple v] -> [CheckpointTuple v] -> Maybe Text
expectSameTuples expected actual
  | length expected /= length actual =
      expectCount "checkpoints" (length expected) actual
  | otherwise =
      firstFailure
        ( zipWith
            (compareTuple True True [])
            expected
            actual
        )

-- | Expect exactly one pending write with the given task, channel and value.
expectSingleWrite ::
  (Eq v, Show v) =>
  Text ->
  Text ->
  v ->
  CheckpointTuple v ->
  Maybe Text
expectSingleWrite taskId channel value tuple =
  case maybe [] id (tuplePendingWrites tuple) of
    [] -> Just "pending_writes: expected 1, got 0"
    [write] ->
      firstFailure
        [ fieldMismatch "pending_task_id" taskId (pendingTaskId write)
        , fieldMismatch "pending_channel" channel (pendingChannel write)
        , fieldMismatch "pending_value" value (pendingValue write)
        ]
    writes ->
      Just
        ( "pending_writes: expected 1, got "
            <> Text.pack (show (length writes))
        )

-- | Expect a given number of checkpoints.
expectCount :: Text -> Int -> [a] -> Maybe Text
expectCount field expected values
  | length values == expected = Nothing
  | otherwise =
      Just
        ( field
            <> ": expected "
            <> Text.pack (show expected)
            <> ", got "
            <> Text.pack (show (length values))
        )

-- | Expect checkpoint identifiers in the given order.
expectIds :: (Eq a, Show a) => [Maybe a] -> [Maybe a] -> Maybe Text
expectIds expected actual
  | expected == actual = Nothing
  | otherwise =
      Just
        ( "checkpoint_ids: expected "
            <> Text.pack (show expected)
            <> ", got "
            <> Text.pack (show actual)
        )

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
