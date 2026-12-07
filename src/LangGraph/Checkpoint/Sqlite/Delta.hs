-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | SQLite storage of the deltas that describe how a checkpoint's channels
-- changed between saves.
module LangGraph.Checkpoint.Sqlite.Delta
  ( stage1Sql
  , stage2Sql
  , DeltaWalkState (..)
  , initialDeltaWalk
  , stepWalkWithRow
  , DeltaWriteRow
  , assembleDeltaHistories
  ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Int (Int64)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , DeltaChannelHistory (..)
  , PendingWrite (..)
  , SaverError (..)
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeError (DecodeFailed)
  , SerdeType
  , TypeTag (..)
  , TypedValue (..)
  , loadsTyped
  )
import LangGraph.Checkpoint.Sqlite.Utils (writeRowSortKey)

-- | The stage-1 statement: a recursive common table expression that starts at
-- the target checkpoint and follows @parent_checkpoint_id@ through a
-- @CROSS JOIN@ against the checkpoint primary key.
--
-- The first row is the target itself, so the walk can skip its seed and
-- writes. Each later row is one ancestor, nearest first. Following the parent
-- link rather than a range of identifiers reaches a parent whose identifier
-- sorts above its child. The @CROSS JOIN@ pins the recursive relation as the
-- outer loop, so every step is one primary-key lookup.
stage1Sql :: Text
stage1Sql =
  "WITH RECURSIVE ancestors(checkpoint_id, parent_checkpoint_id, type, checkpoint) AS ("
    <> "SELECT checkpoint_id, parent_checkpoint_id, type, checkpoint FROM checkpoints "
    <> "WHERE thread_id = ? AND checkpoint_ns = ? AND checkpoint_id = ? "
    <> "UNION ALL "
    <> "SELECT c.checkpoint_id, c.parent_checkpoint_id, c.type, c.checkpoint "
    <> "FROM ancestors a CROSS JOIN checkpoints c "
    <> "ON c.checkpoint_id = a.parent_checkpoint_id "
    <> "WHERE c.thread_id = ? AND c.checkpoint_ns = ?"
    <> ") "
    <> "SELECT checkpoint_id, type, checkpoint FROM ancestors"

-- | The stage-2 statement: one @UNION ALL@ branch per channel whose ancestor
-- chain is non-empty.
--
-- Each branch takes @thread_id@, @checkpoint_ns@, @channel@ and then the
-- identifiers of that chain, in that order. When the database is a legacy one
-- opened read-only, the @task_path@ column could not be added; 'False' makes
-- every branch select the empty string in its place.
stage2Sql :: [Int] -> Bool -> Text
stage2Sql chainLens hasTaskPath =
  T.intercalate " UNION ALL " (map branch (filter (> 0) chainLens))
  where
    taskPath = if hasTaskPath then "task_path" else "''"
    branch size =
      "SELECT checkpoint_id, channel, task_id, idx, type, value, "
        <> taskPath
        <> " FROM writes "
        <> "WHERE thread_id = ? AND checkpoint_ns = ? AND channel = ? "
        <> "AND checkpoint_id IN ("
        <> T.intercalate "," (replicate size "?")
        <> ")"

-- | The state of the merged ancestor walk over the streamed stage-1 rows.
--
-- The chains are newest-first, one per requested channel. The active set holds
-- the channels that have not found their seed yet, and the visited set holds
-- every identifier the walk has seen, so a parent chain made into a loop by a
-- re-put terminates.
data DeltaWalkState v = DeltaWalkState
  { -- | Whether the target row has been seen and the walk has started.
    deltaWalkStarted :: !Bool
  , -- | The requested channels that have not found a seed yet.
    deltaWalkActive :: !(Set Text)
  , -- | Every checkpoint identifier the walk has visited, including the target.
    deltaWalkVisited :: !(Set Text)
  , -- | The ancestor identifiers of each channel, newest first.
    deltaWalkChains :: !(Map Text [Text])
  , -- | The nearest stored value of each channel that has found a seed.
    deltaWalkSeeds :: !(Map Text v)
  }

-- | The walk before any row is read: no target, every requested channel
-- active and an empty chain for each of them.
initialDeltaWalk :: [Text] -> DeltaWalkState v
initialDeltaWalk channels =
  DeltaWalkState
    { deltaWalkStarted = False
    , deltaWalkActive = Set.fromList channels
    , deltaWalkVisited = Set.empty
    , deltaWalkChains = Map.fromList [(channel, []) | channel <- channels]
    , deltaWalkSeeds = Map.empty
    }

-- | Process one streamed stage-1 row and report whether the caller can stop
-- reading.
--
-- The first row is the target: it is recorded as visited and skipped, so the
-- target's own writes and seed are excluded. Every later row is an ancestor:
-- its identifier is appended to the chain of every still-active channel, its
-- checkpoint is deserialized once, and each channel present in its
-- @channel_values@ is seeded and deactivated. The walk stops when every channel
-- is seeded or when the row revisits an identifier.
stepWalkWithRow ::
  SerdeType v =>
  SerdeConfig ->
  Text ->
  Text ->
  Maybe Text ->
  Maybe ByteString ->
  DeltaWalkState v ->
  Either SaverError (DeltaWalkState v, Bool)
stepWalkWithRow serde target checkpointText storedType storedCheckpoint state
  | not (deltaWalkStarted state) =
      Right
        ( if checkpointText == target
            then
              state
                { deltaWalkStarted = True
                , deltaWalkVisited = Set.singleton checkpointText
                }
            else state
        , False
        )
  | Set.null (deltaWalkActive state) = Right (state, True)
  | Set.member checkpointText (deltaWalkVisited state) = Right (state, True)
  | otherwise = do
      checkpoint <- decodeWalkCheckpoint serde storedType storedCheckpoint
      let active = deltaWalkActive state
          values = checkpointValues checkpoint
          seeded = Set.filter (`Map.member` values) active
          seeds =
            Map.union
              ( Map.fromList
                  [ (channel, value)
                  | channel <- Set.toList seeded
                  , Just value <- [Map.lookup channel values]
                  ]
              )
              (deltaWalkSeeds state)
          chains =
            Set.foldl'
              (\found channel -> Map.adjust (<> [checkpointText]) channel found)
              (deltaWalkChains state)
              active
          advanced =
            state
              { deltaWalkActive = Set.difference active seeded
              , deltaWalkVisited = Set.insert checkpointText (deltaWalkVisited state)
              , deltaWalkChains = chains
              , deltaWalkSeeds = seeds
              }
      Right (advanced, Set.null (deltaWalkActive advanced))

-- | Decode the checkpoint blob of one stage-1 row, naming the serializer tag
-- when the row has no type or payload.
decodeWalkCheckpoint ::
  SerdeType v =>
  SerdeConfig ->
  Maybe Text ->
  Maybe ByteString ->
  Either SaverError (Checkpoint v)
decodeWalkCheckpoint serde (Just tag) (Just payload) =
  first SaverDecode (loadsTyped serde (TypedValue (TypeTag tag) payload))
decodeWalkCheckpoint _ _ _ =
  Left
    ( SaverDecode
        (DecodeFailed (TypeTag "checkpoint") "stage-1 row has no type or checkpoint")
    )

-- | One stage-2 write row in the order the union selects it: checkpoint
-- identifier, channel, task identifier, index, optional type tag, optional
-- payload and task path.
type DeltaWriteRow =
  (Text, Text, Text, Int64, Maybe Text, Maybe ByteString, Text)

-- | Demux stage-2 rows into one history per requested channel.
--
-- The chain is newest-first, so it is reversed to collect the writes oldest
-- first. Inside one checkpoint the writes follow the write-row sort key: task
-- path, then task identifier, then index. A channel that never found a seed has
-- no seed, and a channel with an empty chain has an empty write list.
assembleDeltaHistories ::
  SerdeType v =>
  SerdeConfig ->
  [Text] ->
  Map Text [Text] ->
  Map Text v ->
  [DeltaWriteRow] ->
  Either SaverError (Map Text (DeltaChannelHistory v))
assembleDeltaHistories serde channels chains seeds rows =
  Map.fromList <$> traverse (buildHistory byChannel) channels
  where
    byChannel = List.foldl' addRow Map.empty rows

    addRow indexed (checkpointText, channel, taskId, idx, storedType, storedValue, taskPath) =
      Map.insertWith
        (Map.unionWith (<>))
        channel
        (Map.singleton checkpointText [(taskId, idx, storedType, storedValue, taskPath)])
        indexed

    buildHistory indexed channel = do
      let chain = Map.findWithDefault [] channel chains
          perCheckpoint = Map.findWithDefault Map.empty channel indexed
          seed = Map.lookup channel seeds
      writes <-
        concat
          <$> traverse
            (checkpointWrites perCheckpoint channel)
            (reverse chain)
      pure
        ( channel
        , DeltaChannelHistory
            { deltaHistoryWrites = writes
            , deltaHistorySeed = seed
            }
        )

    checkpointWrites perCheckpoint channel checkpointText =
      traverse
        (decodeWrite channel)
        ( List.sortOn
            writeSortKey
            (Map.findWithDefault [] checkpointText perCheckpoint)
        )

    writeSortKey (taskId, idx, _storedType, _storedValue, taskPath) =
      writeRowSortKey taskPath taskId idx

    decodeWrite channel (taskId, _idx, storedType, storedValue, _taskPath) =
      case (storedType, storedValue) of
        (Just tag, Just payload) -> do
          value <-
            first SaverDecode (loadsTyped serde (TypedValue (TypeTag tag) payload))
          pure
            PendingWrite
              { pendingTaskId = taskId
              , pendingChannel = channel
              , pendingValue = value
              }
        _ ->
          Left
            ( SaverDecode
                (DecodeFailed (TypeTag "pending write") "write row has no type or value")
            )
