-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the @delete_for_runs@ capability.
module LangGraph.Checkpoint.Conformance.Spec.DeleteForRuns
  ( deleteForRunsChecks
  ) where

import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointTuple (..)
  , MetadataValue (..)
  , ThreadId
  , rootConfig
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapDeleteForRuns)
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
import LangGraph.Checkpoint.Id (newCheckpointId)

-- | The 7 checks of the @delete_for_runs@ capability, in the order of the
-- Python suite.
deleteForRunsChecks :: ConformanceValue v => [Check (CheckpointSaver v)]
deleteForRunsChecks =
  [ Check
      "delete_for_runs_single"
      CapDeleteForRuns
      deleteForRunsSingle
  , Check
      "delete_for_runs_multiple"
      CapDeleteForRuns
      deleteForRunsMultiple
  , Check
      "delete_for_runs_preserves_other_runs"
      CapDeleteForRuns
      deleteForRunsPreservesOtherRuns
  , Check
      "delete_for_runs_removes_writes"
      CapDeleteForRuns
      deleteForRunsRemovesWrites
  , Check
      "delete_for_runs_empty_list_noop"
      CapDeleteForRuns
      deleteForRunsEmptyListNoop
  , Check
      "delete_for_runs_nonexistent_noop"
      CapDeleteForRuns
      deleteForRunsNonexistentNoop
  , Check
      "delete_for_runs_across_namespaces"
      CapDeleteForRuns
      deleteForRunsAcrossNamespaces
  ]

-- | One run identifier is removed while another run remains.
deleteForRunsSingle :: CheckpointSaver v -> IO (Maybe Text)
deleteForRunsSingle saver = do
  let name = "delete_for_runs_single"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  run1 <- newRunId
  run2 <- newRunId
  first <- putWithRunId saver name thread run1 Nothing Nothing
  withStored first $ \parent -> do
    second <- putWithRunId saver name thread run2 Nothing (Just parent)
    withStored second $ \_ -> do
      before <- listRunIds saver name (rootConfig thread)
      withStored before $ \runs ->
        case
          firstFailure
            [ expectRunPresent name run1 runs
            , expectRunPresent name run2 runs
            ]
        of
          Just failure -> pure (Just failure)
          Nothing -> do
            deleted <- deleteForRuns saver name [run1]
            case deleted of
              Just failure -> pure (Just failure)
              Nothing -> do
                after <- listRunIds saver name (rootConfig thread)
                withStored after $ \remaining ->
                  pure
                    ( firstFailure
                        [ expectRunAbsent name run1 remaining
                        , expectRunPresent name run2 remaining
                        ]
                    )

-- | Several run identifiers are removed together.
deleteForRunsMultiple :: CheckpointSaver v -> IO (Maybe Text)
deleteForRunsMultiple saver = do
  let name = "delete_for_runs_multiple"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  run1 <- newRunId
  run2 <- newRunId
  run3 <- newRunId
  first <- putWithRunId saver name thread run1 Nothing Nothing
  withStored first $ \firstStored -> do
    second <- putWithRunId saver name thread run2 Nothing (Just firstStored)
    withStored second $ \secondStored -> do
      third <- putWithRunId saver name thread run3 Nothing (Just secondStored)
      withStored third $ \_ -> do
        before <- listRunIds saver name (rootConfig thread)
        withStored before $ \runs ->
          case
            firstFailure
              [ expectRunPresent name run1 runs
              , expectRunPresent name run2 runs
              , expectRunPresent name run3 runs
              ]
          of
            Just failure -> pure (Just failure)
            Nothing -> do
              deleted <- deleteForRuns saver name [run1, run2]
              case deleted of
                Just failure -> pure (Just failure)
                Nothing -> do
                  after <- listRunIds saver name (rootConfig thread)
                  withStored after $ \remaining ->
                    pure
                      ( firstFailure
                          [ expectRunAbsent name run1 remaining
                          , expectRunAbsent name run2 remaining
                          , expectRunPresent name run3 remaining
                          ]
                      )

-- | Deleting one run leaves an unrelated run of the same thread untouched.
deleteForRunsPreservesOtherRuns :: CheckpointSaver v -> IO (Maybe Text)
deleteForRunsPreservesOtherRuns saver = do
  let name = "delete_for_runs_preserves_other_runs"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  keptRun <- newRunId
  deletedRun <- newRunId
  kept <- putWithRunId saver name thread keptRun Nothing Nothing
  withStored kept $ \_ -> do
    removed <- putWithRunId saver name thread deletedRun Nothing Nothing
    withStored removed $ \_ -> do
      before <- listRunIds saver name (rootConfig thread)
      withStored before $ \runs ->
        case
          firstFailure
            [ expectRunPresent name keptRun runs
            , expectRunPresent name deletedRun runs
            ]
        of
          Just failure -> pure (Just failure)
          Nothing -> do
            deleted <- deleteForRuns saver name [deletedRun]
            case deleted of
              Just failure -> pure (Just failure)
              Nothing -> do
                after <- listRunIds saver name (rootConfig thread)
                withStored after $ \remaining ->
                  pure
                    ( firstFailure
                        [ expectRunPresent name keptRun remaining
                        , expectRunAbsent name deletedRun remaining
                        ]
                    )

-- | The pending writes of the removed run are removed with it.
deleteForRunsRemovesWrites ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
deleteForRunsRemovesWrites saver = do
  let name = "delete_for_runs_removes_writes"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  runId <- newRunId
  stored <- putWithRunId saver name thread runId Nothing Nothing
  withStored stored $ \config -> do
    taskId <- newRunId
    written <- saverPutWrites saver config [("ch", valueText "val")] taskId ""
    case written of
      Left failure ->
        pure
          (Just (name <> ": put_writes failed: " <> Text.pack (show failure)))
      Right () -> do
        before <- saverGetTuple saver config
        case before of
          Left failure ->
            pure
              (Just (name <> ": get_tuple failed: " <> Text.pack (show failure)))
          Right Nothing ->
            pure (Just (name <> ": expected a checkpoint before deletion, got none"))
          Right (Just tuple)
            | length (maybe [] id (tuplePendingWrites tuple)) == 1 -> do
                deleted <- deleteForRuns saver name [runId]
                case deleted of
                  Just failure -> pure (Just failure)
                  Nothing -> do
                    after <- saverGetTuple saver config
                    pure $ case after of
                      Left failure ->
                        Just
                          ( name
                              <> ": get_tuple failed: "
                              <> Text.pack (show failure)
                          )
                      Right Nothing -> Nothing
                      Right (Just _) ->
                        Just
                          ( name
                              <> ": expected no checkpoint after deletion, got one"
                          )
            | otherwise ->
                pure
                  ( Just
                      ( name
                          <> ": expected 1 pending write before deletion, got "
                          <> Text.pack
                            (show (length (maybe [] id (tuplePendingWrites tuple))))
                      )
                  )

-- | An empty run list is a no-operation.
deleteForRunsEmptyListNoop :: CheckpointSaver v -> IO (Maybe Text)
deleteForRunsEmptyListNoop saver =
  deleteForRuns saver "delete_for_runs_empty_list_noop" []

-- | An unknown run identifier is a no-operation.
deleteForRunsNonexistentNoop :: CheckpointSaver v -> IO (Maybe Text)
deleteForRunsNonexistentNoop saver = do
  let name = "delete_for_runs_nonexistent_noop"
  runId <- newRunId
  deleteForRuns saver name [runId]

-- | A run is removed in every namespace of its thread.
deleteForRunsAcrossNamespaces :: CheckpointSaver v -> IO (Maybe Text)
deleteForRunsAcrossNamespaces saver = do
  let name = "delete_for_runs_across_namespaces"
      rootNamespace = CheckpointNamespace ""
      childNamespace = CheckpointNamespace "child:1"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  runId <- newRunId
  rootStored <-
    putWithRunId saver name thread runId (Just rootNamespace) Nothing
  withStored rootStored $ \_ -> do
    childStored <-
      putWithRunId saver name thread runId (Just childNamespace) Nothing
    withStored childStored $ \_ -> do
      childConfig <- generateConfig (Just thread) (Just childNamespace) Nothing
      beforeRoot <- listRunIds saver name (rootConfig thread)
      withStored beforeRoot $ \rootRuns -> do
        beforeChild <- listRunIds saver name childConfig
        withStored beforeChild $ \childRuns ->
          case
            firstFailure
              [ expectRunPresent name runId rootRuns
              , expectRunPresent name runId childRuns
              ]
          of
            Just failure -> pure (Just failure)
            Nothing -> do
              deleted <- deleteForRuns saver name [runId]
              case deleted of
                Just failure -> pure (Just failure)
                Nothing -> do
                  afterRoot <- listRunIds saver name (rootConfig thread)
                  withStored afterRoot $ \remainingRoot -> do
                    afterChild <- listRunIds saver name childConfig
                    withStored afterChild $ \remainingChild ->
                      pure
                        ( firstFailure
                            [ expectRunAbsent name runId remainingRoot
                            , expectRunAbsent name runId remainingChild
                            ]
                        )

-- | Generate a fresh run identifier.
newRunId :: IO Text
newRunId = do
  CheckpointId identifier <- newCheckpointId Nothing
  pure identifier

-- | Store a checkpoint whose metadata names a run identifier and return the
-- configuration that addresses it.
putWithRunId ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  Text ->
  Maybe CheckpointNamespace ->
  Maybe CheckpointConfig ->
  IO (Either Text CheckpointConfig)
putWithRunId saver name thread runId namespace parent = do
  config <-
    generateConfig (Just thread) namespace (parent >>= configCheckpoint)
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  let metadata = generateMetadata (Map.singleton "run_id" (MetaText runId))
  result <- saverPut saver config checkpoint metadata Map.empty
  pure $ case result of
    Left failure ->
      Left (name <> ": put failed: " <> Text.pack (show failure))
    Right stored -> Right stored

-- | List the run identifiers stored on a thread and namespace.
listRunIds ::
  CheckpointSaver v -> Text -> CheckpointConfig -> IO (Either Text [Text])
listRunIds saver name config = do
  result <- saverList saver (Just config) Map.empty Nothing Nothing
  pure $ case result of
    Left failure ->
      Left (name <> ": list failed: " <> Text.pack (show failure))
    Right tuples ->
      Right (mapMaybe (metadataRunId . tupleMetadata) tuples)

-- | Delete a list of run identifiers, naming the check in a failure.
deleteForRuns :: CheckpointSaver v -> Text -> [Text] -> IO (Maybe Text)
deleteForRuns saver name runs = do
  result <- saverDeleteForRuns saver runs
  pure $ case result of
    Left failure ->
      Just (name <> ": delete_for_runs failed: " <> Text.pack (show failure))
    Right () -> Nothing

-- | Continue with a successful result and keep a failure as the check result.
withStored :: Either Text a -> (a -> IO (Maybe Text)) -> IO (Maybe Text)
withStored (Left failure) _ = pure (Just failure)
withStored (Right value) next = next value

-- | Expect a run identifier to be present in a listing.
expectRunPresent :: Text -> Text -> [Text] -> Maybe Text
expectRunPresent name runId runs
  | runId `elem` runs = Nothing
  | otherwise =
      Just (name <> ": expected run_id " <> runId <> " to be present")

-- | Expect a run identifier to be absent from a listing.
expectRunAbsent :: Text -> Text -> [Text] -> Maybe Text
expectRunAbsent name runId runs
  | runId `elem` runs =
      Just (name <> ": expected run_id " <> runId <> " to be absent")
  | otherwise = Nothing

-- | The first failure in a list of comparisons.
firstFailure :: [Maybe Text] -> Maybe Text
firstFailure [] = Nothing
firstFailure (Nothing : rest) = firstFailure rest
firstFailure (failure : _) = failure
