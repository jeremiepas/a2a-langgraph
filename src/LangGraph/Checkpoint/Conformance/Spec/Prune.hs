-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the @prune@ capability.
module LangGraph.Checkpoint.Conformance.Spec.Prune
  ( pruneChecks
  ) where

import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointTuple (..)
  , PendingWrite (..)
  , PruneStrategy (..)
  , ThreadId
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapPrune)
  )
import LangGraph.Checkpoint.Conformance.Check
  ( Check (..)
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( generateConfig
  , generateMetadata
  , putTestCheckpoint
  )
import LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue (valueText)
  )

-- | The 8 checks of the @prune@ capability, in the order of the Python suite.
pruneChecks :: ConformanceValue v => [Check (CheckpointSaver v)]
pruneChecks =
  [ Check
      "prune_keep_latest_single_thread"
      CapPrune
      pruneKeepLatestSingleThread
  , Check
      "prune_keep_latest_multiple_threads"
      CapPrune
      pruneKeepLatestMultipleThreads
  , Check
      "prune_keep_latest_across_namespaces"
      CapPrune
      pruneKeepLatestAcrossNamespaces
  , Check
      "prune_keep_latest_preserves_writes"
      CapPrune
      pruneKeepLatestPreservesWrites
  , Check
      "prune_delete_all"
      CapPrune
      pruneDeleteAll
  , Check
      "prune_preserves_other_threads"
      CapPrune
      prunePreservesOtherThreads
  , Check
      "prune_empty_list_noop"
      CapPrune
      pruneEmptyListNoop
  , Check
      "prune_nonexistent_noop"
      CapPrune
      pruneNonexistentNoop
  ]

-- | The root namespace.
rootNamespace :: CheckpointNamespace
rootNamespace = CheckpointNamespace ""

-- | The child namespace used by the namespace check.
childNamespace :: CheckpointNamespace
childNamespace = CheckpointNamespace "child:1"

-- | The @keep_latest@ strategy keeps only the newest checkpoint of a thread.
pruneKeepLatestSingleThread ::
  CheckpointSaver v -> IO (Maybe Text)
pruneKeepLatestSingleThread saver = do
  let name = "prune_keep_latest_single_thread"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <- setupThread saver name thread rootNamespace 4
  case stored of
    Left failure -> pure (Just failure)
    Right configs -> do
      pruned <- pruneThreads saver name [thread] KeepLatest
      case pruned of
        Just failure -> pure (Just failure)
        Nothing ->
          expectNamespaceLatest saver name thread rootNamespace configs

-- | @keep_latest@ keeps the newest checkpoint of each of two threads.
pruneKeepLatestMultipleThreads ::
  CheckpointSaver v -> IO (Maybe Text)
pruneKeepLatestMultipleThreads saver = do
  let name = "prune_keep_latest_multiple_threads"
  firstSeed <- generateConfig Nothing Nothing Nothing
  secondSeed <- generateConfig Nothing Nothing Nothing
  let firstThread = configThreadId firstSeed
      secondThread = configThreadId secondSeed
  first <- setupThread saver name firstThread rootNamespace 3
  second <- setupThread saver name secondThread rootNamespace 2
  case (first, second) of
    (Left failure, _) -> pure (Just failure)
    (_, Left failure) -> pure (Just failure)
    (Right firstConfigs, Right secondConfigs) -> do
      pruned <-
        pruneThreads saver name [firstThread, secondThread] KeepLatest
      case pruned of
        Just failure -> pure (Just failure)
        Nothing -> do
          firstResult <-
            expectNamespaceLatest
              saver
              name
              firstThread
              rootNamespace
              firstConfigs
          secondResult <-
            expectNamespaceLatest
              saver
              name
              secondThread
              rootNamespace
              secondConfigs
          pure (firstFailure [firstResult, secondResult])

-- | @keep_latest@ keeps the newest checkpoint of each namespace.
pruneKeepLatestAcrossNamespaces ::
  CheckpointSaver v -> IO (Maybe Text)
pruneKeepLatestAcrossNamespaces saver = do
  let name = "prune_keep_latest_across_namespaces"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  rootStored <- setupThread saver name thread rootNamespace 3
  childStored <- setupThread saver name thread childNamespace 2
  case (rootStored, childStored) of
    (Left failure, _) -> pure (Just failure)
    (_, Left failure) -> pure (Just failure)
    (Right rootConfigs, Right childConfigs) -> do
      pruned <- pruneThreads saver name [thread] KeepLatest
      case pruned of
        Just failure -> pure (Just failure)
        Nothing -> do
          rootResult <-
            expectNamespaceLatest
              saver
              name
              thread
              rootNamespace
              rootConfigs
          childResult <-
            expectNamespaceLatest
              saver
              name
              thread
              childNamespace
              childConfigs
          pure (firstFailure [rootResult, childResult])

-- | @keep_latest@ keeps the newest checkpoint's pending writes.
pruneKeepLatestPreservesWrites ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
pruneKeepLatestPreservesWrites saver = do
  let name = "prune_keep_latest_preserves_writes"
      taskId = "prune-write-task"
      channel = "ch"
      value = valueText "val"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <- setupThread saver name thread rootNamespace 3
  case stored of
    Left failure -> pure (Just failure)
    Right configs ->
      case reverse configs of
        [] -> pure (Just (name <> ": expected a stored checkpoint, got none"))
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
              pruned <- pruneThreads saver name [thread] KeepLatest
              case pruned of
                Just failure -> pure (Just failure)
                Nothing -> do
                  result <- getThreadTuple saver name thread rootNamespace
                  pure $ case result of
                    Left failure -> Just failure
                    Right Nothing ->
                      Just (name <> ": expected the kept checkpoint, got none")
                    Right (Just tuple) ->
                      nameFailure name (expectSingleWrite channel value tuple)

-- | The @delete@ strategy removes every checkpoint of a thread.
pruneDeleteAll :: CheckpointSaver v -> IO (Maybe Text)
pruneDeleteAll saver = do
  let name = "prune_delete_all"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <- setupThread saver name thread rootNamespace 3
  case stored of
    Left failure -> pure (Just failure)
    Right _ -> do
      pruned <- pruneThreads saver name [thread] DeleteAll
      case pruned of
        Just failure -> pure (Just failure)
        Nothing -> do
          listed <- listThread saver name thread rootNamespace
          pure $ case listed of
            Left failure -> Just failure
            Right tuples ->
              nameFailure name (expectCount "checkpoints" 0 tuples)

-- | Threads that are not listed are untouched.
prunePreservesOtherThreads :: CheckpointSaver v -> IO (Maybe Text)
prunePreservesOtherThreads saver = do
  let name = "prune_preserves_other_threads"
  firstSeed <- generateConfig Nothing Nothing Nothing
  secondSeed <- generateConfig Nothing Nothing Nothing
  let firstThread = configThreadId firstSeed
      secondThread = configThreadId secondSeed
  first <- setupThread saver name firstThread rootNamespace 3
  second <- setupThread saver name secondThread rootNamespace 2
  case (first, second) of
    (Left failure, _) -> pure (Just failure)
    (_, Left failure) -> pure (Just failure)
    (Right _, Right _) -> do
      before <- listThread saver name secondThread rootNamespace
      case before of
        Left failure -> pure (Just failure)
        Right expected -> do
          pruned <- pruneThreads saver name [firstThread] KeepLatest
          case pruned of
            Just failure -> pure (Just failure)
            Nothing -> do
              after <- listThread saver name secondThread rootNamespace
              pure $ case after of
                Left failure -> Just failure
                Right actual ->
                  nameFailure
                    name
                    ( expectIds
                        (map (configCheckpoint . tupleConfig) expected)
                        (map (configCheckpoint . tupleConfig) actual)
                    )

-- | An empty thread list is a no-operation.
pruneEmptyListNoop :: CheckpointSaver v -> IO (Maybe Text)
pruneEmptyListNoop saver =
  pruneThreads saver "prune_empty_list_noop" [] KeepLatest

-- | An unknown thread is a no-operation.
pruneNonexistentNoop :: CheckpointSaver v -> IO (Maybe Text)
pruneNonexistentNoop saver = do
  let name = "prune_nonexistent_noop"
  seed <- generateConfig Nothing Nothing Nothing
  pruneThreads saver name [configThreadId seed] KeepLatest

-- | Store a chain of checkpoints on one thread and namespace, returning the
-- stored configurations oldest first.
setupThread ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  CheckpointNamespace ->
  Int ->
  IO (Either Text [CheckpointConfig])
setupThread saver name thread namespace count =
  go Nothing 0 []
  where
    go parent step stored
      | step >= count = pure (Right (reverse stored))
      | otherwise = do
          let metadata =
                (generateMetadata Map.empty) {metadataStep = Just step}
          result <-
            putTestCheckpoint
              saver
              (Just thread)
              (Just namespace)
              parent
              Nothing
              Nothing
              (Just metadata)
              Nothing
          case result of
            Left failure ->
              pure
                (Left (name <> ": put failed: " <> Text.pack (show failure)))
            Right config ->
              go (Just config) (step + 1) (config : stored)

-- | Prune the given threads and name the check in a failure.
pruneThreads ::
  CheckpointSaver v ->
  Text ->
  [ThreadId] ->
  PruneStrategy ->
  IO (Maybe Text)
pruneThreads saver name threads strategy = do
  result <- saverPrune saver threads strategy
  pure $ case result of
    Left failure ->
      Just (name <> ": prune failed: " <> Text.pack (show failure))
    Right () -> Nothing

-- | List the checkpoint tuples of a thread and namespace.
listThread ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  CheckpointNamespace ->
  IO (Either Text [CheckpointTuple v])
listThread saver name thread namespace = do
  config <- generateConfig (Just thread) (Just namespace) Nothing
  result <- saverList saver (Just config) Map.empty Nothing Nothing
  pure $ case result of
    Left failure ->
      Left (name <> ": list failed: " <> Text.pack (show failure))
    Right tuples -> Right tuples

-- | Read the newest checkpoint tuple of a thread and namespace.
getThreadTuple ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  CheckpointNamespace ->
  IO (Either Text (Maybe (CheckpointTuple v)))
getThreadTuple saver name thread namespace = do
  config <- generateConfig (Just thread) (Just namespace) Nothing
  result <- saverGetTuple saver config
  pure $ case result of
    Left failure ->
      Left (name <> ": get_tuple failed: " <> Text.pack (show failure))
    Right maybeTuple -> Right maybeTuple

-- | Expect a namespace listing to hold exactly the newest stored checkpoint.
expectNamespaceLatest ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  CheckpointNamespace ->
  [CheckpointConfig] ->
  IO (Maybe Text)
expectNamespaceLatest saver name thread namespace stored = do
  listed <- listThread saver name thread namespace
  pure $ case listed of
    Left failure -> Just failure
    Right tuples ->
      case reverse stored of
        [] -> Just (name <> ": expected a stored checkpoint, got none")
        newest : _ -> nameFailure name (expectLatest newest tuples)

-- | Expect exactly one checkpoint with the given configuration.
expectLatest :: CheckpointConfig -> [CheckpointTuple v] -> Maybe Text
expectLatest expected tuples =
  case tuples of
    [tuple] ->
      fieldMismatch
        "checkpoint_id"
        (configCheckpoint expected)
        (configCheckpoint (tupleConfig tuple))
    [] -> Just "checkpoints: expected 1, got 0"
    _ ->
      Just
        ( "checkpoints: expected 1, got "
            <> Text.pack (show (length tuples))
        )

-- | Expect exactly one pending write with the given channel and value.
expectSingleWrite ::
  (Eq v, Show v) => Text -> v -> CheckpointTuple v -> Maybe Text
expectSingleWrite channel value tuple =
  case maybe [] id (tuplePendingWrites tuple) of
    [] -> Just "pending_writes: expected 1, got 0"
    [write] ->
      firstFailure
        [ fieldMismatch "pending_channel" channel (pendingChannel write)
        , fieldMismatch "pending_value" value (pendingValue write)
        ]
    writes ->
      Just
        ( "pending_writes: expected 1, got "
            <> Text.pack (show (length writes))
        )

-- | Expect a given number of values.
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
