-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the @delta_channel_history@ capability.
module LangGraph.Checkpoint.Conformance.Spec.DeltaChannelHistory
  ( deltaChannelHistoryChecks
  ) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( ChannelVersion (VersionInt)
  , CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointSaver (..)
  , DeltaChannelHistory (..)
  , PendingWrite (..)
  , ThreadId
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapDeltaChannelHistory)
  )
import LangGraph.Checkpoint.Conformance.Check
  ( Check (..)
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( buildDeltaChain
  , generateConfig
  , generateMetadata
  , putTestCheckpoint
  )
import LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue (valueInt, valueList, valueText)
  )

-- | The 10 checks of the @delta_channel_history@ capability, in the order of
-- the Python suite.
deltaChannelHistoryChecks ::
  ConformanceValue v => [Check (CheckpointSaver v)]
deltaChannelHistoryChecks =
  [ Check
      "history_returns_writes_oldest_first"
      CapDeltaChannelHistory
      historyReturnsWritesOldestFirst
  , Check
      "history_seed_is_nearest_snapshot"
      CapDeltaChannelHistory
      historySeedIsNearestSnapshot
  , Check
      "history_excludes_target_pending_writes"
      CapDeltaChannelHistory
      historyExcludesTargetPendingWrites
  , Check
      "history_multi_channel"
      CapDeltaChannelHistory
      historyMultiChannel
  , Check
      "history_empty_channels_returns_empty"
      CapDeltaChannelHistory
      historyEmptyChannelsReturnsEmpty
  , Check
      "history_walk_to_root_no_seed"
      CapDeltaChannelHistory
      historyWalkToRootNoSeed
  , Check
      "history_migration_plain_value_as_seed"
      CapDeltaChannelHistory
      historyMigrationPlainValueAsSeed
  , Check
      "history_seed_ancestor_own_writes_are_replayed"
      CapDeltaChannelHistory
      historySeedAncestorOwnWritesAreReplayed
  , Check
      "history_orders_parallel_writes_by_task_path"
      CapDeltaChannelHistory
      historyOrdersParallelWritesByTaskPath
  , Check
      "history_orders_pathless_writes_first"
      CapDeltaChannelHistory
      historyOrdersPathlessWritesFirst
  ]

-- | Writes are returned oldest first, excluding the target's own writes.
historyReturnsWritesOldestFirst ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historyReturnsWritesOldestFirst saver = do
  let name = "history_returns_writes_oldest_first"
  thread <- freshThread
  stored <- buildDeltaChain saver (Just thread) Nothing "ch" [0] 5
  case stored of
    Left failure -> pure (Just (chainFailure name failure))
    Right configs -> do
      target <- pure (targetConfig name configs)
      case target of
        Left failure -> pure (Just failure)
        Right config ->
          withChannelHistory saver name config "ch" (expectWrites [valueInt 1, valueInt 2, valueInt 3])

-- | The seed is the value of the nearest ancestor that has the channel.
historySeedIsNearestSnapshot ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historySeedIsNearestSnapshot saver = do
  let name = "history_seed_is_nearest_snapshot"
  thread <- freshThread
  stored <- buildDeltaChain saver (Just thread) Nothing "ch" [0, 3] 6
  case stored of
    Left failure -> pure (Just (chainFailure name failure))
    Right configs ->
      case targetConfig name configs of
        Left failure -> pure (Just failure)
        Right config ->
          withChannelHistory saver name config "ch" $ \history ->
            firstFailure
              [ expectSeed (valueInt 3) history
              , expectWrites [valueInt 4] history
              ]

-- | The target checkpoint's own pending writes are not part of the history.
historyExcludesTargetPendingWrites ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historyExcludesTargetPendingWrites saver = do
  let name = "history_excludes_target_pending_writes"
  thread <- freshThread
  stored <- buildDeltaChain saver (Just thread) Nothing "ch" [0] 3
  case stored of
    Left failure -> pure (Just (chainFailure name failure))
    Right configs ->
      case targetConfig name configs of
        Left failure -> pure (Just failure)
        Right config -> do
          written <-
            saverPutWrites
              saver
              config
              [("ch", valueText "extra")]
              "target-extra-task"
              ""
          case written of
            Left failure ->
              pure (Just (writesFailure name failure))
            Right () ->
              withChannelHistory saver name config "ch" (expectWrites [valueInt 1])

-- | Two channels are walked independently and stop at their own stored value.
historyMultiChannel ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historyMultiChannel saver = do
  let name = "history_multi_channel"
  thread <- freshThread
  stored <- storeCustomChain saver name thread 4 multiChannelStep
  case stored of
    Left failure -> pure (Just failure)
    Right configs ->
      case targetConfig name configs of
        Left failure -> pure (Just failure)
        Right config ->
          withHistories saver name config ["a", "b"] $ \histories ->
            firstFailure
              [ expectChannelWrites
                  "a"
                  [valueInt 1, valueInt 2, valueInt 3]
                  histories
              , expectChannelWrites "b" [valueInt 3] histories
              ]

-- | An empty channel list returns an empty map.
historyEmptyChannelsReturnsEmpty ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historyEmptyChannelsReturnsEmpty saver = do
  let name = "history_empty_channels_returns_empty"
  thread <- freshThread
  stored <- buildDeltaChain saver (Just thread) Nothing "ch" [0] 3
  case stored of
    Left failure -> pure (Just (chainFailure name failure))
    Right configs ->
      case targetConfig name configs of
        Left failure -> pure (Just failure)
        Right config -> do
          histories <- deltaHistories saver name config []
          pure $ case histories of
            Left failure -> Just failure
            Right found
              | Map.null found -> Nothing
              | otherwise ->
                  nameFailure
                    name
                    ( Just
                        ( "channels: expected an empty map, got "
                            <> Text.pack (show (Map.keys found))
                        )
                    )

-- | A walk that reaches the root without a stored value has no seed.
historyWalkToRootNoSeed ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historyWalkToRootNoSeed saver = do
  let name = "history_walk_to_root_no_seed"
  thread <- freshThread
  stored <- buildDeltaChain saver (Just thread) Nothing "ch" [] 4
  case stored of
    Left failure -> pure (Just (chainFailure name failure))
    Right configs ->
      case targetConfig name configs of
        Left failure -> pure (Just failure)
        Right config ->
          withChannelHistory saver name config "ch" expectNoSeed

-- | A plain value written before the delta channel works as the seed.
historyMigrationPlainValueAsSeed ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historyMigrationPlainValueAsSeed saver = do
  let name = "history_migration_plain_value_as_seed"
  thread <- freshThread
  stored <- storeCustomChain saver name thread 3 migrationStep
  case stored of
    Left failure -> pure (Just failure)
    Right configs ->
      case targetConfig name configs of
        Left failure -> pure (Just failure)
        Right config ->
          withChannelHistory saver name config "ch" $ \history ->
            firstFailure
              [ expectSeed (valueList [10, 20, 30]) history
              , expectWrites [valueInt 2] history
              ]

-- | The writes stored at the seed ancestor are replayed, older writes are not.
historySeedAncestorOwnWritesAreReplayed ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historySeedAncestorOwnWritesAreReplayed saver = do
  let name = "history_seed_ancestor_own_writes_are_replayed"
  thread <- freshThread
  stored <- storeCustomChain saver name thread 3 seedAncestorStep
  case stored of
    Left failure -> pure (Just failure)
    Right configs ->
      case targetConfig name configs of
        Left failure -> pure (Just failure)
        Right config ->
          withChannelHistory saver name config "ch" $ \history ->
            firstFailure
              [ expectSeed (valueList [10, 20]) history
              , expectWrites
                  [valueText "at-seed", valueText "after-seed"]
                  history
              ]

-- | Parallel writes are replayed in task-path order, not task-identifier order.
historyOrdersParallelWritesByTaskPath ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historyOrdersParallelWritesByTaskPath saver = do
  let name = "history_orders_parallel_writes_by_task_path"
  thread <- freshThread
  stored <- buildDeltaChain saver (Just thread) Nothing "ch" [0] 3
  case stored of
    Left failure -> pure (Just (chainFailure name failure))
    Right configs ->
      case configs of
        _ : stepOne : target : _ -> do
          secondWrite <-
            saverPutWrites
              saver
              stepOne
              [("ch", valueText "second")]
              taskIdSortsFirst
              "~pull, 02"
          case secondWrite of
            Left failure -> pure (Just (writesFailure name failure))
            Right () -> do
              firstWrite <-
                saverPutWrites
                  saver
                  stepOne
                  [("ch", valueText "first")]
                  taskIdSortsLast
                  "~pull, 01"
              case firstWrite of
                Left failure -> pure (Just (writesFailure name failure))
                Right () ->
                  withChannelHistory saver name target "ch" $ \history ->
                    expectWrites
                      [valueInt 1, valueText "first", valueText "second"]
                      history
        _ -> pure (Just (missingTarget name))

-- | A write stored without a task path is replayed before a task write.
historyOrdersPathlessWritesFirst ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
historyOrdersPathlessWritesFirst saver = do
  let name = "history_orders_pathless_writes_first"
  thread <- freshThread
  stored <- buildDeltaChain saver (Just thread) Nothing "ch" [0] 3
  case stored of
    Left failure -> pure (Just (chainFailure name failure))
    Right configs ->
      case configs of
        _ : stepOne : target : _ -> do
          nodeWrite <-
            saverPutWrites
              saver
              stepOne
              [("ch", valueText "from_node")]
              taskIdSortsFirst
              "~pull, a"
          case nodeWrite of
            Left failure -> pure (Just (writesFailure name failure))
            Right () -> do
              inputWrite <-
                saverPutWrites
                  saver
                  stepOne
                  [("ch", valueText "from_input")]
                  taskIdSortsLast
                  ""
              case inputWrite of
                Left failure -> pure (Just (writesFailure name failure))
                Right () ->
                  withChannelHistory saver name target "ch" $ \history ->
                    expectWrites
                      [valueInt 1, valueText "from_input", valueText "from_node"]
                      history
        _ -> pure (Just (missingTarget name))

-- | The channel values and writes of every step of the two-channel chain.
multiChannelStep :: ConformanceValue v => Int -> (Map Text v, [(Text, v)])
multiChannelStep step =
  ( Map.fromList
      ( [("a", valueInt step) | step == 1]
          <> [("b", valueInt step) | step == 3]
      )
  , [("a", valueInt step), ("b", valueInt step)]
  )

-- | The values and writes of every step of the plain-value seed chain.
migrationStep :: ConformanceValue v => Int -> (Map Text v, [(Text, v)])
migrationStep step =
  ( if step == 1
      then Map.singleton "ch" (valueList [10, 20, 30])
      else Map.empty
  , if step == 1 then [] else [("ch", valueInt step)]
  )

-- | The values and labelled writes of every step of the seed-ancestor chain.
seedAncestorStep :: ConformanceValue v => Int -> (Map Text v, [(Text, v)])
seedAncestorStep step =
  ( Map.fromList
      ( maybe
          []
          (\value -> [("ch", value)])
          (Map.lookup step valuesByStep)
      )
  , [("ch", writeAt step)]
  )
  where
    valuesByStep = Map.fromList [(0, valueList [10]), (1, valueList [10, 20])]
    writeAt 0 = valueText "older-than-seed"
    writeAt 1 = valueText "at-seed"
    writeAt 2 = valueText "after-seed"
    writeAt _ = valueText "pending-at-head"

-- | Store a custom chain of checkpoints and return their configurations, oldest
-- first.
storeCustomChain ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  Int ->
  (Int -> (Map Text v, [(Text, v)])) ->
  IO (Either Text [CheckpointConfig])
storeCustomChain saver name thread lastStep plan =
  go Nothing 0 []
  where
    go parent step stored
      | step > lastStep = pure (Right (reverse stored))
      | otherwise = do
          let (values, writes) = plan step
          result <- storeStep saver name thread parent step values writes
          case result of
            Left failure -> pure (Left failure)
            Right config -> go (Just config) (step + 1) (config : stored)

-- | Store one checkpoint of a custom chain with its optional values and writes.
storeStep ::
  CheckpointSaver v ->
  Text ->
  ThreadId ->
  Maybe CheckpointConfig ->
  Int ->
  Map Text v ->
  [(Text, v)] ->
  IO (Either Text CheckpointConfig)
storeStep saver name thread parent step values writes = do
  let versions = Map.map (const (VersionInt (step + 1))) values
      metadata = (generateMetadata Map.empty) {metadataStep = Just step}
  stored <-
    putTestCheckpoint
      saver
      (Just thread)
      Nothing
      parent
      (if Map.null values then Nothing else Just values)
      (if Map.null versions then Nothing else Just versions)
      (Just metadata)
      (if Map.null versions then Nothing else Just versions)
  case stored of
    Left failure ->
      pure (Left (name <> ": put failed: " <> Text.pack (show failure)))
    Right config ->
      case writes of
        [] -> pure (Right config)
        _ -> do
          written <-
            saverPutWrites
              saver
              config
              writes
              (stepTaskId step)
              ""
          case written of
            Left failure -> pure (Left (writesFailure name failure))
            Right () -> pure (Right config)

-- | The history of one channel, with the check name in an error.
channelHistory ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  Text ->
  IO (Either Text (DeltaChannelHistory v))
channelHistory saver name config channel = do
  histories <- deltaHistories saver name config [channel]
  pure $ case histories of
    Left failure -> Left failure
    Right found ->
      case Map.lookup channel found of
        Just history -> Right history
        Nothing ->
          Left
            ( name
                <> ": expected a history entry for channel "
                <> channel
            )

-- | The history map of a target checkpoint, with the check name in an error.
deltaHistories ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  [Text] ->
  IO (Either Text (Map Text (DeltaChannelHistory v)))
deltaHistories saver name config channels = do
  result <- saverDeltaHistory saver config channels
  pure $ case result of
    Left failure ->
      Left
        (name <> ": delta history failed: " <> Text.pack (show failure))
    Right histories -> Right histories

-- | Run a channel-history comparison and prefix its failure with the check name.
withChannelHistory ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  Text ->
  (DeltaChannelHistory v -> Maybe Text) ->
  IO (Maybe Text)
withChannelHistory saver name config channel comparison = do
  history <- channelHistory saver name config channel
  pure $ case history of
    Left failure -> Just failure
    Right found -> nameFailure name (comparison found)

-- | Run a multi-channel comparison and prefix its failure with the check name.
withHistories ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  [Text] ->
  (Map Text (DeltaChannelHistory v) -> Maybe Text) ->
  IO (Maybe Text)
withHistories saver name config channels comparison = do
  histories <- deltaHistories saver name config channels
  pure $ case histories of
    Left failure -> Just failure
    Right found -> nameFailure name (comparison found)

-- | Expect the history's writes to hold the given values in order.
expectWrites :: (Eq v, Show v) => [v] -> DeltaChannelHistory v -> Maybe Text
expectWrites expected history =
  fieldMismatch
    "writes"
    expected
    (map pendingValue (deltaHistoryWrites history))

-- | Expect the history's seed to be the given value.
expectSeed :: (Eq v, Show v) => v -> DeltaChannelHistory v -> Maybe Text
expectSeed expected history =
  fieldMismatch "seed" (Just expected) (deltaHistorySeed history)

-- | Expect the history to have no seed.
expectNoSeed :: Show v => DeltaChannelHistory v -> Maybe Text
expectNoSeed history =
  case deltaHistorySeed history of
    Nothing -> Nothing
    Just value ->
      Just ("seed: expected no seed, got " <> Text.pack (show value))

-- | Expect one channel's writes in a history map.
expectChannelWrites ::
  (Eq v, Show v) =>
  Text ->
  [v] ->
  Map Text (DeltaChannelHistory v) ->
  Maybe Text
expectChannelWrites channel expected histories =
  case Map.lookup channel histories of
    Nothing ->
      Just ("channel " <> channel <> ": expected a history entry")
    Just history -> expectWrites expected history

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

-- | The first failure in a list of comparisons.
firstFailure :: [Maybe Text] -> Maybe Text
firstFailure [] = Nothing
firstFailure (Nothing : rest) = firstFailure rest
firstFailure (failure : _) = failure

-- | Prefix a failure detail with the check name.
nameFailure :: Text -> Maybe Text -> Maybe Text
nameFailure name = fmap (\detail -> name <> ": " <> detail)

-- | Name a delta-chain build failure.
chainFailure :: Show e => Text -> e -> Text
chainFailure name failure =
  name <> ": build delta chain failed: " <> Text.pack (show failure)

-- | Name a put-writes failure.
writesFailure :: Show e => Text -> e -> Text
writesFailure name failure =
  name <> ": put_writes failed: " <> Text.pack (show failure)

-- | The target checkpoint of a stored chain.
targetConfig :: Text -> [CheckpointConfig] -> Either Text CheckpointConfig
targetConfig name configs =
  case reverse configs of
    target : _ -> Right target
    [] -> Left (missingTarget name)

-- | Name a missing target checkpoint.
missingTarget :: Text -> Text
missingTarget name = name <> ": expected a target checkpoint, got none"

-- | Generate a fresh thread identifier.
freshThread :: IO ThreadId
freshThread = configThreadId <$> generateConfig Nothing Nothing Nothing

-- | The task identifier of a custom-chain step.
stepTaskId :: Int -> Text
stepTaskId step = Text.pack ("delta-step-" <> show step)

-- | A task identifier that sorts before every generated one.
taskIdSortsFirst :: Text
taskIdSortsFirst = "00000000-0000-0000-0000-000000000000"

-- | A task identifier that sorts after every generated one.
taskIdSortsLast :: Text
taskIdSortsLast = "ffffffff-ffff-ffff-ffff-ffffffffffff"
