-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the @put_writes@ capability.
module LangGraph.Checkpoint.Conformance.Spec.PutWrites
  ( putWritesChecks
  ) where

import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointTuple (..)
  , PendingWrite (..)
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapPutWrites)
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
import LangGraph.Checkpoint.Serde.Types
  ( errorChannel
  , interruptChannel
  )

-- | The 10 checks of the @put_writes@ capability, in the order of the Python
-- suite.
putWritesChecks :: ConformanceValue v => [Check (CheckpointSaver v)]
putWritesChecks =
  [ Check "put_writes_basic" CapPutWrites putWritesBasic
  , Check
      "put_writes_multiple_writes_same_task"
      CapPutWrites
      putWritesMultipleWritesSameTask
  , Check "put_writes_multiple_tasks" CapPutWrites putWritesMultipleTasks
  , Check
      "put_writes_preserves_task_id"
      CapPutWrites
      putWritesPreservesTaskId
  , Check
      "put_writes_preserves_channel_and_value"
      CapPutWrites
      putWritesPreservesChannelAndValue
  , Check "put_writes_task_path" CapPutWrites putWritesTaskPath
  , Check "put_writes_idempotent" CapPutWrites putWritesIdempotent
  , Check
      "put_writes_special_channels"
      CapPutWrites
      putWritesSpecialChannels
  , Check
      "put_writes_across_namespaces"
      CapPutWrites
      putWritesAcrossNamespaces
  , Check
      "put_writes_cleared_on_next_checkpoint"
      CapPutWrites
      putWritesClearedOnNextCheckpoint
  ]

-- | A stored write is visible with its task identifier, channel and value.
putWritesBasic :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesBasic saver =
  runWriteCheck
    saver
    "put_writes_basic"
    [([("channel1", valueText "value1")], "task-basic", "")]
    ( \writes ->
        firstFailure
          [ expectWriteCount "pending_writes" 1 writes
          , expectSingleWrite
              "task-basic"
              "channel1"
              (valueText "value1")
              writes
          ]
    )

-- | Several writes in one call all appear.
putWritesMultipleWritesSameTask ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesMultipleWritesSameTask saver =
  runWriteCheck
    saver
    "put_writes_multiple_writes_same_task"
    [ ( [ ("ch1", valueText "v1")
        , ("ch2", valueText "v2")
        , ("ch3", valueText "v3")
        ]
      , "task-multiple-writes"
      , ""
      )
    ]
    ( \writes ->
        firstFailure
          [ expectWriteCount "pending_writes" 3 writes
          , expectSingleWrite "task-multiple-writes" "ch1" (valueText "v1") writes
          , expectSingleWrite "task-multiple-writes" "ch2" (valueText "v2") writes
          , expectSingleWrite "task-multiple-writes" "ch3" (valueText "v3") writes
          ]
    )

-- | Writes of two task identifiers stay separate.
putWritesMultipleTasks :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesMultipleTasks saver =
  runWriteCheck
    saver
    "put_writes_multiple_tasks"
    [ ([("ch", valueText "from_t1")], "task-t1", "")
    , ([("ch", valueText "from_t2")], "task-t2", "")
    ]
    ( \writes ->
        firstFailure
          [ expectWriteCount "pending_writes" 2 writes
          , expectSingleWrite "task-t1" "ch" (valueText "from_t1") writes
          , expectSingleWrite "task-t2" "ch" (valueText "from_t2") writes
          ]
    )

-- | The task identifier round-trips.
putWritesPreservesTaskId :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesPreservesTaskId saver =
  runWriteCheck
    saver
    "put_writes_preserves_task_id"
    [([("ch", valueText "val")], "task-preserved", "")]
    ( \writes ->
        if any ((== "task-preserved") . pendingTaskId) writes
          then Nothing
          else Just "pending_task_id: expected task-preserved"
    )

-- | The channel and value round-trip.
putWritesPreservesChannelAndValue ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesPreservesChannelAndValue saver =
  runWriteCheck
    saver
    "put_writes_preserves_channel_and_value"
    [([("my_channel", valueRecord [("data", 123)])], "task-channel", "")]
    (expectSingleWrite "task-channel" "my_channel" (valueRecord [("data", 123)]))

-- | A task path is accepted and the write is stored once.
putWritesTaskPath :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesTaskPath saver =
  runWriteCheck
    saver
    "put_writes_task_path"
    [([("ch", valueText "v")], "task-path", "a:b:c")]
    ( \writes ->
        firstFailure
          [ expectWriteCount "pending_writes" 1 writes
          , expectSingleWrite "task-path" "ch" (valueText "v") writes
          ]
    )

-- | A repeated write is not duplicated.
putWritesIdempotent :: ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesIdempotent saver =
  runWriteCheck
    saver
    "put_writes_idempotent"
    [ ([("ch", valueText "val")], "task-idempotent", "")
    , ([("ch", valueText "val")], "task-idempotent", "")
    ]
    ( \writes ->
        firstFailure
          [ expectWriteCount "pending_writes" 1 writes
          , expectSingleWrite "task-idempotent" "ch" (valueText "val") writes
          ]
    )

-- | The @__error__@ and @__interrupt__@ channels keep their values.
putWritesSpecialChannels ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesSpecialChannels saver =
  runWriteCheck
    saver
    "put_writes_special_channels"
    [ ( [ (errorChannel, valueText "something went wrong")
        , (interruptChannel, valueRecord [("reason", 1)])
        ]
      , "task-special"
      , ""
      )
    ]
    ( \writes ->
        firstFailure
          [ expectWriteCount "pending_writes" 2 writes
          , expectSingleWrite
              "task-special"
              errorChannel
              (valueText "something went wrong")
              writes
          , expectSingleWrite
              "task-special"
              interruptChannel
              (valueRecord [("reason", 1)])
              writes
          ]
    )

-- | Writes in the root and child namespaces stay isolated.
putWritesAcrossNamespaces ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesAcrossNamespaces saver = do
  seed <- generateConfig Nothing Nothing Nothing
  let thread = configThreadId seed
      name = "put_writes_across_namespaces"
  rootConfig <- generateConfig (Just thread) (Just (CheckpointNamespace "")) Nothing
  childConfig <-
    generateConfig (Just thread) (Just (CheckpointNamespace "child:1")) Nothing
  rootStored <- storeCheckpoint saver name rootConfig
  case rootStored of
    Left message -> pure (Just message)
    Right root -> do
      childStored <- storeCheckpoint saver name childConfig
      case childStored of
        Left message -> pure (Just message)
        Right child -> do
          rootWritten <-
            writePending
              saver
              name
              root
              [("ch", valueText "root_val")]
              "task-root"
              ""
          case rootWritten of
            Left message -> pure (Just message)
            Right () -> do
              childWritten <-
                writePending
                  saver
                  name
                  child
                  [("ch", valueText "child_val")]
                  "task-child"
                  ""
              case childWritten of
                Left message -> pure (Just message)
                Right () -> do
                  rootPending <- readWrites saver name root
                  childPending <- readWrites saver name child
                  pure $ case (rootPending, childPending) of
                    (Left message, _) -> Just message
                    (_, Left message) -> Just message
                    (Right rootWrites, Right childWrites) ->
                      nameFailure
                        name
                        ( firstFailure
                            [ expectWriteCount "root pending_writes" 1 rootWrites
                            , expectSingleWrite
                                "task-root"
                                "ch"
                                (valueText "root_val")
                                rootWrites
                            , expectWriteCount "child pending_writes" 1 childWrites
                            , expectSingleWrite
                                "task-child"
                                "ch"
                                (valueText "child_val")
                                childWrites
                            ]
                        )

-- | A new checkpoint starts with no pending write.
putWritesClearedOnNextCheckpoint ::
  ConformanceValue v => CheckpointSaver v -> IO (Maybe Text)
putWritesClearedOnNextCheckpoint saver = do
  let name = "put_writes_cleared_on_next_checkpoint"
  seed <- generateConfig Nothing Nothing Nothing
  firstStored <- storeCheckpoint saver name seed
  case firstStored of
    Left message -> pure (Just message)
    Right first -> do
      written <-
        writePending
          saver
          name
          first
          [("ch", valueText "old_write")]
          "task-old"
          ""
      case written of
        Left message -> pure (Just message)
        Right () -> do
          secondConfig <-
            generateConfig
              (Just (configThreadId first))
              (configNamespace first)
              (configCheckpoint first)
          secondStored <- storeCheckpoint saver name secondConfig
          case secondStored of
            Left message -> pure (Just message)
            Right second -> do
              pending <- readWrites saver name second
              pure $ case pending of
                Left message -> Just message
                Right writes ->
                  nameFailure
                    name
                    (expectWriteCount "pending_writes" 0 writes)

-- | Store, write and read the pending writes for a check with simple writes.
runWriteCheck ::
  CheckpointSaver v ->
  Text ->
  [([(Text, v)], Text, Text)] ->
  ([PendingWrite v] -> Maybe Text) ->
  IO (Maybe Text)
runWriteCheck saver name requests validate = do
  stored <- storeFreshCheckpoint saver name
  case stored of
    Left message -> pure (Just message)
    Right config -> do
      written <- writeAll saver name config requests
      case written of
        Left message -> pure (Just message)
        Right () -> do
          pending <- readWrites saver name config
          pure $ case pending of
            Left message -> Just message
            Right writes -> nameFailure name (validate writes)

-- | Store a fresh checkpoint with default metadata.
storeFreshCheckpoint ::
  CheckpointSaver v -> Text -> IO (Either Text CheckpointConfig)
storeFreshCheckpoint saver name = do
  config <- generateConfig Nothing Nothing Nothing
  storeCheckpoint saver name config

-- | Store a freshly generated checkpoint in the given configuration.
storeCheckpoint ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  IO (Either Text CheckpointConfig)
storeCheckpoint saver name config = do
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  result <-
    saverPut
      saver
      config
      checkpoint
      (generateMetadata Map.empty)
      Map.empty
  pure $ case result of
    Left failure ->
      Left (name <> ": put failed: " <> Text.pack (show failure))
    Right stored -> Right stored

-- | Store every write request in order.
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

-- | Read the pending writes of a stored checkpoint.
readWrites ::
  CheckpointSaver v ->
  Text ->
  CheckpointConfig ->
  IO (Either Text [PendingWrite v])
readWrites saver name config = do
  result <- saverGetTuple saver config
  pure $ case result of
    Left failure ->
      Left (name <> ": get_tuple failed: " <> Text.pack (show failure))
    Right Nothing -> Left (name <> ": expected a checkpoint tuple, got none")
    Right (Just tuple) -> Right (maybe [] id (tuplePendingWrites tuple))

-- | Report a differing pending-write count.
expectWriteCount :: Text -> Int -> [PendingWrite v] -> Maybe Text
expectWriteCount field expected actual
  | length actual == expected = Nothing
  | otherwise =
      Just
        ( field
            <> ": expected "
            <> Text.pack (show expected)
            <> ", got "
            <> Text.pack (show (length actual))
        )

-- | Report the single write expected for a task identifier and channel.
expectSingleWrite ::
  (Eq v, Show v) =>
  Text ->
  Text ->
  v ->
  [PendingWrite v] ->
  Maybe Text
expectSingleWrite taskId channel expected writes =
  case matchingWrites taskId channel writes of
    [] -> Just ("expected one write for " <> channel <> ", got none")
    [write] ->
      fieldMismatch
        ("pending_value[" <> channel <> "]")
        expected
        (pendingValue write)
    matches ->
      Just
        ( "expected one write for "
            <> channel
            <> ", got "
            <> Text.pack (show (length matches))
        )

-- | The writes of a task identifier on a channel.
matchingWrites :: Text -> Text -> [PendingWrite v] -> [PendingWrite v]
matchingWrites taskId channel =
  filter
    (\write -> pendingTaskId write == taskId && pendingChannel write == channel)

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
