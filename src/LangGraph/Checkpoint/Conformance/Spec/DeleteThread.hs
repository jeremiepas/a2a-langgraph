-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the @delete_thread@ capability.
module LangGraph.Checkpoint.Conformance.Spec.DeleteThread
  ( deleteThreadChecks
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
  , ThreadId
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapDeleteThread)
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
  ( ConformanceValue (valueText)
  )

-- | The 5 checks of the @delete_thread@ capability, in the order of the Python
-- suite.
deleteThreadChecks :: ConformanceValue v => [Check (CheckpointSaver v)]
deleteThreadChecks =
  [ Check
      "delete_thread_removes_checkpoints"
      CapDeleteThread
      deleteThreadRemovesCheckpoints
  , Check
      "delete_thread_removes_writes"
      CapDeleteThread
      deleteThreadRemovesWrites
  , Check
      "delete_thread_removes_all_namespaces"
      CapDeleteThread
      deleteThreadRemovesAllNamespaces
  , Check
      "delete_thread_preserves_other_threads"
      CapDeleteThread
      deleteThreadPreservesOtherThreads
  , Check
      "delete_thread_nonexistent_noop"
      CapDeleteThread
      deleteThreadNonexistentNoop
  ]

-- | Every checkpoint of a thread is gone after deleting the thread.
deleteThreadRemovesCheckpoints :: CheckpointSaver v -> IO (Maybe Text)
deleteThreadRemovesCheckpoints saver = do
  let name = "delete_thread_removes_checkpoints"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <- storeChain saver name thread 3
  case stored of
    Left failure -> pure (Just failure)
    Right _ -> do
      present <- expectTuplePresent saver name seed
      case present of
        Just failure -> pure (Just failure)
        Nothing -> do
          deleted <- deleteThread saver name thread
          case deleted of
            Just failure -> pure (Just failure)
            Nothing -> do
              results <-
                sequence
                  [ expectTupleAbsent saver name seed
                  , expectListCount saver name seed 0
                  ]
              pure (firstFailure results)

-- | The pending writes of a thread are gone after deleting the thread.
deleteThreadRemovesWrites ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
deleteThreadRemovesWrites saver = do
  let name = "delete_thread_removes_writes"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <- storeCheckpoint saver name (Just thread) Nothing Nothing (Just 0)
  case stored of
    Left failure -> pure (Just failure)
    Right config -> do
      written <-
        writePending
          saver
          name
          config
          [("ch", valueText "val")]
          "task-delete-thread"
          ""
      case written of
        Just failure -> pure (Just failure)
        Nothing -> do
          present <- expectPendingWriteCount saver name config 1
          case present of
            Just failure -> pure (Just failure)
            Nothing -> do
              deleted <- deleteThread saver name thread
              case deleted of
                Just failure -> pure (Just failure)
                Nothing -> do
                  results <-
                    sequence
                      [ expectTupleAbsent saver name config
                      , expectListCount saver name seed 0
                      ]
                  pure (firstFailure results)

-- | Deleting a thread removes its root namespace and its child namespaces.
deleteThreadRemovesAllNamespaces :: CheckpointSaver v -> IO (Maybe Text)
deleteThreadRemovesAllNamespaces saver = do
  let name = "delete_thread_removes_all_namespaces"
      childNamespace = CheckpointNamespace "child:1"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  rootStored <- storeChain saver name thread 3
  case rootStored of
    Left failure -> pure (Just failure)
    Right _ -> do
      childStored <-
        storeCheckpoint
          saver
          name
          (Just thread)
          (Just childNamespace)
          Nothing
          (Just 0)
      case childStored of
        Left failure -> pure (Just failure)
        Right _ -> do
          rootConfig <- generateConfig (Just thread) Nothing Nothing
          childConfig <-
            generateConfig (Just thread) (Just childNamespace) Nothing
          beforeRoot <- expectTuplePresent saver name rootConfig
          case beforeRoot of
            Just failure -> pure (Just failure)
            Nothing -> do
              beforeChild <- expectTuplePresent saver name childConfig
              case beforeChild of
                Just failure -> pure (Just failure)
                Nothing -> do
                  deleted <- deleteThread saver name thread
                  case deleted of
                    Just failure -> pure (Just failure)
                    Nothing -> do
                      results <-
                        sequence
                          [ expectTupleAbsent saver name rootConfig
                          , expectTupleAbsent saver name childConfig
                          , expectListCount saver name rootConfig 0
                          , expectListCount saver name childConfig 0
                          ]
                      pure (firstFailure results)

-- | Deleting one thread leaves another thread untouched.
deleteThreadPreservesOtherThreads :: CheckpointSaver v -> IO (Maybe Text)
deleteThreadPreservesOtherThreads saver = do
  let name = "delete_thread_preserves_other_threads"
  firstSeed <- generateConfig Nothing Nothing Nothing
  secondSeed <- generateConfig Nothing Nothing Nothing
  let firstThread = configThreadId firstSeed
      secondThread = configThreadId secondSeed
  firstStored <-
    storeCheckpoint saver name (Just firstThread) Nothing Nothing (Just 0)
  case firstStored of
    Left failure -> pure (Just failure)
    Right _ -> do
      secondStored <-
        storeCheckpoint saver name (Just secondThread) Nothing Nothing (Just 0)
      case secondStored of
        Left failure -> pure (Just failure)
        Right secondConfig -> do
          deleted <- deleteThread saver name firstThread
          case deleted of
            Just failure -> pure (Just failure)
            Nothing -> do
              results <-
                sequence
                  [ expectTupleAbsent saver name firstSeed
                  , expectTupleFor saver name secondSeed secondConfig
                  ]
              pure (firstFailure results)

-- | Deleting a thread that was never written succeeds without an error.
deleteThreadNonexistentNoop :: CheckpointSaver v -> IO (Maybe Text)
deleteThreadNonexistentNoop saver = do
  let name = "delete_thread_nonexistent_noop"
  seed <- generateConfig Nothing Nothing Nothing
  deleted <- deleteThread saver name (configThreadId seed)
  case deleted of
    Just failure -> pure (Just failure)
    Nothing -> do
      results <-
        sequence
          [ expectTupleAbsent saver name seed
          , expectListCount saver name seed 0
          ]
      pure (firstFailure results)

-- | Store a checkpoint, optionally naming its parent and step.
storeCheckpoint ::
  CheckpointSaver v ->
  Text ->
  Maybe ThreadId ->
  Maybe CheckpointNamespace ->
  Maybe CheckpointConfig ->
  Maybe Int ->
  IO (Either Text CheckpointConfig)
storeCheckpoint saver name thread namespace parent step = do
  config <-
    generateConfig thread namespace (parent >>= configCheckpoint)
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  let metadata = (generateMetadata Map.empty) {metadataStep = step}
  result <- saverPut saver config checkpoint metadata Map.empty
  pure $ case result of
    Left failure ->
      Left (name <> ": put failed: " <> Text.pack (show failure))
    Right stored -> Right stored

-- | Store a chain of checkpoints, each naming its predecessor as parent.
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
          result <-
            storeCheckpoint
              saver
              name
              (Just thread)
              Nothing
              parent
              (Just step)
          case result of
            Left failure -> pure (Left failure)
            Right config ->
              go (Just config) (step + 1) (config : stored)

-- | Delete a thread, naming the check in a failure.
deleteThread ::
  CheckpointSaver v -> Text -> ThreadId -> IO (Maybe Text)
deleteThread saver name thread = do
  result <- saverDeleteThread saver thread
  pure $ case result of
    Left failure ->
      Just
        (name <> ": delete_thread failed: " <> Text.pack (show failure))
    Right () -> Nothing

-- | Store the pending writes of one call, naming the check in a failure.
writePending ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  [(Text, v)] ->
  Text ->
  Text ->
  IO (Maybe Text)
writePending saver name config writes taskId taskPath = do
  result <- saverPutWrites saver config writes taskId taskPath
  pure $ case result of
    Left failure ->
      Just (name <> ": put_writes failed: " <> Text.pack (show failure))
    Right () -> Nothing

-- | Expect a checkpoint tuple before the deletion.
expectTuplePresent ::
  CheckpointSaver v -> Text -> CheckpointConfig -> IO (Maybe Text)
expectTuplePresent saver name config = do
  result <- saverGetTuple saver config
  pure $ case result of
    Left failure ->
      Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
    Right Nothing ->
      Just (name <> ": expected a checkpoint before deletion, got none")
    Right (Just _) -> Nothing

-- | Expect no checkpoint tuple after the deletion.
expectTupleAbsent ::
  CheckpointSaver v -> Text -> CheckpointConfig -> IO (Maybe Text)
expectTupleAbsent saver name config = do
  result <- saverGetTuple saver config
  pure $ case result of
    Left failure ->
      Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
    Right Nothing -> Nothing
    Right (Just _) ->
      Just (name <> ": expected no checkpoint after deletion, got one")

-- | Expect the tuple to address the given stored checkpoint.
expectTupleFor ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  CheckpointConfig ->
  IO (Maybe Text)
expectTupleFor saver name config expected = do
  result <- saverGetTuple saver config
  pure $ case result of
    Left failure ->
      Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
    Right Nothing ->
      Just
        ( name
            <> ": expected the untouched thread's checkpoint, got none"
        )
    Right (Just tuple) ->
      nameFailure
        name
        ( fieldMismatch
            "checkpoint_id"
            (configCheckpoint expected)
            (configCheckpoint (tupleConfig tuple))
        )

-- | Expect a checkpoint to have the given number of pending writes.
expectPendingWriteCount ::
  CheckpointSaver v -> Text -> CheckpointConfig -> Int -> IO (Maybe Text)
expectPendingWriteCount saver name config expected = do
  result <- saverGetTuple saver config
  pure $ case result of
    Left failure ->
      Just (name <> ": get_tuple failed: " <> Text.pack (show failure))
    Right Nothing ->
      Just (name <> ": expected a checkpoint before deletion, got none")
    Right (Just tuple) ->
      let actual = length (maybe [] id (tuplePendingWrites tuple))
       in if actual == expected
            then Nothing
            else
              Just
                ( name
                    <> ": pending_writes: expected "
                    <> Text.pack (show expected)
                    <> ", got "
                    <> Text.pack (show actual)
                )

-- | Expect the list operation to return the given number of checkpoints.
expectListCount ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  Int ->
  IO (Maybe Text)
expectListCount saver name config expected = do
  result <- saverList saver (Just config) Map.empty Nothing Nothing
  pure $ case result of
    Left failure ->
      Just (name <> ": list failed: " <> Text.pack (show failure))
    Right tuples
      | length tuples == expected -> Nothing
      | otherwise ->
          Just
            ( name
                <> ": expected "
                <> Text.pack (show expected)
                <> " listed checkpoints, got "
                <> Text.pack (show (length tuples))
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
