-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the @list@ capability.
module LangGraph.Checkpoint.Conformance.Spec.List
  ( listChecks
  ) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , MetadataValue (..)
  , PendingWrite (..)
  , ThreadId
  , rootConfig
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapList)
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

-- | The 16 checks of the @list@ capability, in the order of the Python suite.
listChecks :: ConformanceValue v => [Check (CheckpointSaver v)]
listChecks =
  [ Check "list_all" CapList listAll
  , Check "list_by_thread" CapList listByThread
  , Check "list_by_namespace" CapList listByNamespace
  , Check "list_ordering" CapList listOrdering
  , Check
      "list_metadata_filter_single_key"
      CapList
      listMetadataFilterSingleKey
  , Check "list_metadata_filter_step" CapList listMetadataFilterStep
  , Check
      "list_metadata_filter_multiple_keys"
      CapList
      listMetadataFilterMultipleKeys
  , Check
      "list_metadata_filter_no_match"
      CapList
      listMetadataFilterNoMatch
  , Check "list_metadata_custom_keys" CapList listMetadataCustomKeys
  , Check "list_before" CapList listBefore
  , Check "list_limit" CapList listLimit
  , Check "list_limit_plus_before" CapList listLimitPlusBefore
  , Check
      "list_combined_thread_and_filter"
      CapList
      listCombinedThreadAndFilter
  , Check "list_empty_result" CapList listEmptyResult
  , Check
      "list_includes_pending_writes"
      CapList
      listIncludesPendingWrites
  , Check "list_multiple_namespaces" CapList listMultipleNamespaces
  ]

-- | No filters return every checkpoint of the thread.
listAll :: CheckpointSaver v -> IO (Maybe Text)
listAll saver = do
  let name = "list_all"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData ->
      listCheck
        saver
        name
        (Just (rootConfig (listDataThread listData)))
        Map.empty
        Nothing
        Nothing
        (expectCount "checkpoints" 4)

-- | Another thread returns none while the stored thread returns four.
listByThread :: CheckpointSaver v -> IO (Maybe Text)
listByThread saver = do
  let name = "list_by_thread"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData -> do
      other <- generateConfig Nothing Nothing Nothing
      missing <-
        listCheck
          saver
          name
          (Just (rootConfig (configThreadId other)))
          Map.empty
          Nothing
          Nothing
          (expectCount "checkpoints" 0)
      case missing of
        Just failure -> pure (Just failure)
        Nothing ->
          listCheck
            saver
            name
            (Just (rootConfig (listDataThread listData)))
            Map.empty
            Nothing
            Nothing
            (expectCount "checkpoints" 4)

-- | The namespace filter keeps the root and the child namespace apart.
listByNamespace :: CheckpointSaver v -> IO (Maybe Text)
listByNamespace saver = do
  let name = "list_by_namespace"
      rootNamespace = CheckpointNamespace ""
      childNamespace = CheckpointNamespace "child:1"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <-
    storeListCheckpoints
      saver
      name
      thread
      [ (Just rootNamespace, Just SourceLoop, Just 0, Map.empty)
      , (Just childNamespace, Just SourceLoop, Just 0, Map.empty)
      ]
  case stored of
    Left failure -> pure (Just failure)
    Right _ -> do
      rootList <- generateConfig (Just thread) (Just rootNamespace) Nothing
      childList <- generateConfig (Just thread) (Just childNamespace) Nothing
      rootResult <-
        listCheck
          saver
          name
          (Just rootList)
          Map.empty
          Nothing
          Nothing
          (expectCount "checkpoints" 1)
      case rootResult of
        Just failure -> pure (Just failure)
        Nothing ->
          listCheck
            saver
            name
            (Just childList)
            Map.empty
            Nothing
            Nothing
            (expectCount "checkpoints" 1)

-- | The order is newest first.
listOrdering :: CheckpointSaver v -> IO (Maybe Text)
listOrdering saver = do
  let name = "list_ordering"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData ->
      listCheck
        saver
        name
        (Just (rootConfig (listDataThread listData)))
        Map.empty
        Nothing
        Nothing
        ( \tuples ->
            let expected = reverse (storedIds (listDataConfigs listData))
             in firstFailure
                  [ expectCount "checkpoints" 4 tuples
                  , expectIds expected tuples
                  ]
        )

-- | A metadata filter on one key keeps the matching checkpoints.
listMetadataFilterSingleKey :: CheckpointSaver v -> IO (Maybe Text)
listMetadataFilterSingleKey saver = do
  let name = "list_metadata_filter_single_key"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData ->
      listCheck
        saver
        name
        (Just (rootConfig (listDataThread listData)))
        (Map.singleton "source" (MetaText "input"))
        Nothing
        Nothing
        ( \tuples ->
            firstFailure
              [ expectCount "checkpoints" 2 tuples
              , expectSources [Just SourceInput, Just SourceInput] tuples
              , expectSteps [Just 2, Just 0] tuples
              ]
        )

-- | A filter on the step keeps one checkpoint.
listMetadataFilterStep :: CheckpointSaver v -> IO (Maybe Text)
listMetadataFilterStep saver = do
  let name = "list_metadata_filter_step"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData ->
      listCheck
        saver
        name
        (Just (rootConfig (listDataThread listData)))
        (Map.singleton "step" (MetaInt 1))
        Nothing
        Nothing
        ( \tuples ->
            firstFailure
              [ expectCount "checkpoints" 1 tuples
              , expectSteps [Just 1] tuples
              ]
        )

-- | A filter on two keys requires both to match.
listMetadataFilterMultipleKeys :: CheckpointSaver v -> IO (Maybe Text)
listMetadataFilterMultipleKeys saver = do
  let name = "list_metadata_filter_multiple_keys"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <-
    storeListCheckpoints
      saver
      name
      thread
      [ (Nothing, Just SourceInput, Just 1, Map.empty)
      , (Nothing, Just SourceLoop, Just 1, Map.empty)
      , (Nothing, Just SourceInput, Just 2, Map.empty)
      ]
  case stored of
    Left failure -> pure (Just failure)
    Right _ -> do
      listConfig <- generateConfig (Just thread) Nothing Nothing
      listCheck
        saver
        name
        (Just listConfig)
        ( Map.fromList
            [ ("source", MetaText "input")
            , ("step", MetaInt 2)
            ]
        )
        Nothing
        Nothing
        ( \tuples ->
            firstFailure
              [ expectCount "checkpoints" 1 tuples
              , expectSources [Just SourceInput] tuples
              , expectSteps [Just 2] tuples
              ]
        )

-- | A filter that matches nothing returns none.
listMetadataFilterNoMatch :: CheckpointSaver v -> IO (Maybe Text)
listMetadataFilterNoMatch saver = do
  let name = "list_metadata_filter_no_match"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData ->
      listCheck
        saver
        name
        (Just (rootConfig (listDataThread listData)))
        ( Map.fromList
            [ ("source", MetaText "update")
            , ("step", MetaInt 99)
            ]
        )
        Nothing
        Nothing
        (expectCount "checkpoints" 0)

-- | A custom metadata key is filterable.
listMetadataCustomKeys :: CheckpointSaver v -> IO (Maybe Text)
listMetadataCustomKeys saver = do
  let name = "list_metadata_custom_keys"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <-
    storeListCheckpoints
      saver
      name
      thread
      [ ( Nothing
        , Just SourceLoop
        , Just 0
        , Map.fromList
            [ ("score", MetaInt 42)
            , ("run_id", MetaText "run-abc")
            ]
        )
      , ( Nothing
        , Just SourceLoop
        , Just 0
        , Map.fromList
            [ ("score", MetaInt 99)
            , ("run_id", MetaText "run-xyz")
            ]
        )
      ]
  case stored of
    Left failure -> pure (Just failure)
    Right _ -> do
      listConfig <- generateConfig (Just thread) Nothing Nothing
      listCheck
        saver
        name
        (Just listConfig)
        (Map.singleton "score" (MetaInt 42))
        Nothing
        Nothing
        ( \tuples ->
            firstFailure
              [ expectCount "checkpoints" 1 tuples
              , case tuples of
                  [tuple] ->
                    firstFailure
                      [ fieldMismatch
                          "metadata[score]"
                          (Just (MetaInt 42))
                          (Map.lookup "score" (metadataExtra (tupleMetadata tuple)))
                      , fieldMismatch
                          "metadata[run_id]"
                          (Just "run-abc")
                          (metadataRunId (tupleMetadata tuple))
                      ]
                  _ -> Nothing
              ]
        )

-- | A @before@ cursor excludes the named checkpoint and everything newer.
listBefore :: CheckpointSaver v -> IO (Maybe Text)
listBefore saver = do
  let name = "list_before"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData ->
      case storedIds (listDataConfigs listData) of
        [firstId, secondId, cursorId, _] -> do
          before <-
            generateConfig
              (Just (listDataThread listData))
              Nothing
              (Just cursorId)
          listCheck
            saver
            name
            (Just (rootConfig (listDataThread listData)))
            Map.empty
            (Just before)
            Nothing
            ( \tuples ->
                firstFailure
                  [ expectCount "checkpoints" 2 tuples
                  , expectIds [secondId, firstId] tuples
                  ]
            )
        _ -> pure (Just (name <> ": expected four stored checkpoints"))

-- | A limit caps the result.
listLimit :: CheckpointSaver v -> IO (Maybe Text)
listLimit saver = do
  let name = "list_limit"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData -> do
      one <-
        listCheck
          saver
          name
          (Just (rootConfig (listDataThread listData)))
          Map.empty
          Nothing
          (Just 1)
          (expectCount "checkpoints" 1)
      case one of
        Just failure -> pure (Just failure)
        Nothing ->
          listCheck
            saver
            name
            (Just (rootConfig (listDataThread listData)))
            Map.empty
            Nothing
            (Just 2)
            (expectCount "checkpoints" 2)

-- | A limit combines with a @before@ cursor.
listLimitPlusBefore :: CheckpointSaver v -> IO (Maybe Text)
listLimitPlusBefore saver = do
  let name = "list_limit_plus_before"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData ->
      case storedIds (listDataConfigs listData) of
        [_, _, expectedId, cursorId] -> do
          before <-
            generateConfig
              (Just (listDataThread listData))
              Nothing
              (Just cursorId)
          listCheck
            saver
            name
            (Just (rootConfig (listDataThread listData)))
            Map.empty
            (Just before)
            (Just 1)
            ( \tuples ->
                firstFailure
                  [ expectCount "checkpoints" 1 tuples
                  , expectIds [expectedId] tuples
                  ]
            )
        _ -> pure (Just (name <> ": expected four stored checkpoints"))

-- | A thread and a metadata filter combine.
listCombinedThreadAndFilter :: CheckpointSaver v -> IO (Maybe Text)
listCombinedThreadAndFilter saver = do
  let name = "list_combined_thread_and_filter"
  prepared <- setupListData saver name
  case prepared of
    Left failure -> pure (Just failure)
    Right listData ->
      listCheck
        saver
        name
        (Just (rootConfig (listDataThread listData)))
        (Map.singleton "source" (MetaText "loop"))
        Nothing
        Nothing
        ( \tuples ->
            firstFailure
              [ expectCount "checkpoints" 2 tuples
              , expectSources [Just SourceLoop, Just SourceLoop] tuples
              , expectSteps [Just 3, Just 1] tuples
              ]
        )

-- | An empty result is an empty list.
listEmptyResult :: CheckpointSaver v -> IO (Maybe Text)
listEmptyResult saver = do
  let name = "list_empty_result"
  other <- generateConfig Nothing Nothing Nothing
  listCheck
    saver
    name
    (Just (rootConfig (configThreadId other)))
    (Map.singleton "source" (MetaText "nonexistent"))
    Nothing
    Nothing
    (expectCount "checkpoints" 0)

-- | Pending writes appear in the listed tuples.
listIncludesPendingWrites ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
listIncludesPendingWrites saver = do
  let name = "list_includes_pending_writes"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <-
    storeListCheckpoint
      saver
      name
      thread
      Nothing
      Nothing
      (Just SourceLoop)
      (Just 0)
      Map.empty
  case stored of
    Left failure -> pure (Just failure)
    Right config -> do
      written <-
        saverPutWrites
          saver
          config
          [("ch", valueText "val")]
          "task-list-pending"
          ""
      case written of
        Left failure ->
          pure
            ( Just
                (name <> ": put_writes failed: " <> Text.pack (show failure))
            )
        Right () ->
          listCheck
            saver
            name
            (Just (rootConfig thread))
            Map.empty
            Nothing
            Nothing
            ( \tuples ->
                firstFailure
                  [ expectCount "checkpoints" 1 tuples
                  , case tuples of
                      [tuple] ->
                        case maybe [] id (tuplePendingWrites tuple) of
                          [write] ->
                            firstFailure
                              [ fieldMismatch
                                  "pending_channel"
                                  "ch"
                                  (pendingChannel write)
                              , fieldMismatch
                                  "pending_value"
                                  (valueText "val")
                                  (pendingValue write)
                              ]
                          writes ->
                            Just
                              ( "pending_writes: expected 1, got "
                                  <> Text.pack (show (length writes))
                              )
                      _ -> Nothing
                  ]
            )

-- | Three namespaces keep one root checkpoint.
listMultipleNamespaces :: CheckpointSaver v -> IO (Maybe Text)
listMultipleNamespaces saver = do
  let name = "list_multiple_namespaces"
      rootNamespace = CheckpointNamespace ""
      childOne = CheckpointNamespace "child:1"
      childTwo = CheckpointNamespace "child:2"
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  stored <-
    storeListCheckpoints
      saver
      name
      thread
      [ (Just rootNamespace, Just SourceLoop, Just 0, Map.empty)
      , (Just childOne, Just SourceLoop, Just 0, Map.empty)
      , (Just childTwo, Just SourceLoop, Just 0, Map.empty)
      ]
  case stored of
    Left failure -> pure (Just failure)
    Right _ -> do
      rootList <- generateConfig (Just thread) (Just rootNamespace) Nothing
      listCheck
        saver
        name
        (Just rootList)
        Map.empty
        Nothing
        Nothing
        (expectCount "checkpoints" 1)

-- | The data the alternating-source list checks share.
data ListData = ListData
  { -- | The thread that holds the four checkpoints.
    listDataThread :: ThreadId
  , -- | The configurations of the four checkpoints, oldest first.
    listDataConfigs :: [CheckpointConfig]
  }

-- | Store four chained checkpoints with alternating source and increasing step.
setupListData ::
  CheckpointSaver v -> Text -> IO (Either Text ListData)
setupListData saver name = do
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
  go thread Nothing 0 []
  where
    go thread parent step stored
      | step >= 4 =
          pure (Right (ListData thread (reverse stored)))
      | otherwise = do
          let source = if even step then SourceInput else SourceLoop
          result <-
            storeListCheckpoint
              saver
              name
              thread
              Nothing
              parent
              (Just source)
              (Just step)
              Map.empty
          case result of
            Left failure -> pure (Left failure)
            Right config ->
              go thread (Just config) (step + 1) (config : stored)

-- | Store one checkpoint for the list checks.
storeListCheckpoint ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  Maybe CheckpointNamespace ->
  Maybe CheckpointConfig ->
  Maybe CheckpointSource ->
  Maybe Int ->
  Map Text MetadataValue ->
  IO (Either Text CheckpointConfig)
storeListCheckpoint saver name thread namespace parent source step extra = do
  config <-
    generateConfig (Just thread) namespace (parent >>= configCheckpoint)
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  let metadata =
        (generateMetadata extra)
          { metadataSource = source
          , metadataStep = step
          }
  result <- saverPut saver config checkpoint metadata Map.empty
  pure $ case result of
    Left failure ->
      Left (name <> ": put failed: " <> Text.pack (show failure))
    Right stored -> Right stored

-- | Store several checkpoints for one thread, in order.
storeListCheckpoints ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  [ ( Maybe CheckpointNamespace
    , Maybe CheckpointSource
    , Maybe Int
    , Map Text MetadataValue
    )
  ] ->
  IO (Either Text [CheckpointConfig])
storeListCheckpoints saver name thread = go []
  where
    go stored [] = pure (Right (reverse stored))
    go stored ((namespace, source, step, extra) : rest) = do
      result <-
        storeListCheckpoint
          saver
          name
          thread
          namespace
          Nothing
          source
          step
          extra
      case result of
        Left failure -> pure (Left failure)
        Right config -> go (config : stored) rest

-- | List checkpoint tuples, naming the check in a failure.
listCheck ::
  CheckpointSaver v ->
  Text ->
  Maybe CheckpointConfig ->
  Map Text MetadataValue ->
  Maybe CheckpointConfig ->
  Maybe Int ->
  ([CheckpointTuple v] -> Maybe Text) ->
  IO (Maybe Text)
listCheck saver name config metadataFilter before limit assertion = do
  result <- saverList saver config metadataFilter before limit
  pure $ case result of
    Left failure ->
      Just (name <> ": list failed: " <> Text.pack (show failure))
    Right tuples -> nameFailure name (assertion tuples)

-- | The checkpoint identifiers of the stored configurations.
storedIds :: [CheckpointConfig] -> [CheckpointId]
storedIds = mapMaybe configCheckpoint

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

-- | Expect the listed checkpoints to have the given identifiers in order.
expectIds :: [CheckpointId] -> [CheckpointTuple v] -> Maybe Text
expectIds expected tuples =
  let actual = map (checkpointId . tupleCheckpoint) tuples
   in if actual == expected
        then Nothing
        else
          Just
            ( "checkpoint_ids: expected "
                <> Text.pack (show expected)
                <> ", got "
                <> Text.pack (show actual)
            )

-- | Expect the listed checkpoints to have the given metadata sources in order.
expectSources ::
  [Maybe CheckpointSource] -> [CheckpointTuple v] -> Maybe Text
expectSources expected tuples =
  let actual = map (metadataSource . tupleMetadata) tuples
   in if actual == expected
        then Nothing
        else
          Just
            ( "metadata[source]: expected "
                <> Text.pack (show expected)
                <> ", got "
                <> Text.pack (show actual)
            )

-- | Expect the listed checkpoints to have the given metadata steps in order.
expectSteps :: [Maybe Int] -> [CheckpointTuple v] -> Maybe Text
expectSteps expected tuples =
  let actual = map (metadataStep . tupleMetadata) tuples
   in if actual == expected
        then Nothing
        else
          Just
            ( "metadata[step]: expected "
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
