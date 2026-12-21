-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The shared types of the LangGraph graph.
module LangGraph.Types (
    Value,
    StreamMode (..),
    Durability (..),
    defaultDurability,
    Interrupt (..),
    Overwrite (..),
    StateUpdate (..),
    ChannelUpdate (..),
    Send (..),
    TimeoutKind (..),
    RefreshMode (..),
    TimeoutPolicy (..),
    mkTimeoutPolicy,
    Goto (..),
    ResumeValue (..),
    CommandTarget (..),
    Command (..),
    GraphError (..),
    overwriteUpdate,
    PathSegment (..),
    TaskState (..),
    PregelTask (..),
    StateSnapshot (..),
    eqTask,
    RetryPolicy (..),
    CachePolicy (..),
    CacheKey (..),
    RecursionLimit (..),
    ConfigValue (..),
    RunConfig (..)
  ) where

import Control.Exception (Exception, SomeException)
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import Data.Map (Map)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import LangGraph.Checkpoint.Base (CheckpointMetadata, MetadataValue)
import LangGraph.Checkpoint.Serde.Base (TypedValue)
import LangGraph.Store.Base (Store)

-- | A JSON value carried by the graph. An alias of Data.Aeson.Value.
type Value = Aeson.Value

-- | How the stream method should emit outputs.
--
-- This is the only stream-mode type of the library: the stream layer reuses it
-- rather than declaring a second one. A run streams one typed part per mode, and
-- the modes a run asks the graph for are the union of the modes its stream
-- transformers declare; a mode whose transformer is not registered is not
-- requested and its events never reach the consumer.
data StreamMode
  = -- | Emit all values in the state after each step, including interrupts.
    StreamValues
  | -- | Emit only the node or task names and the updates returned by the nodes or
    --   tasks after each step, emitting separately the updates of each node or task.
    StreamUpdates
  | -- | Emit an event when a checkpoint is created, in the same format as returned
    --   by @get_state()@.
    StreamCheckpoints
  | -- | Emit events when tasks start and finish, including their results and errors.
    StreamTasks
  | -- | Emit the @checkpoints@ and @tasks@ events for debugging purposes.
    StreamDebug
  | -- | Emit LLM messages token-by-token together with metadata for any LLM
    --   invocations inside nodes or tasks.
    StreamMessages
  | -- | Emit custom data using @StreamWriter@ from inside nodes or tasks.
    StreamCustom
  | -- | Emit events when tool calls start, stream partial output, finish, and fail.
    StreamTools
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The durability mode for the graph execution.
data Durability
  = -- | Changes are persisted synchronously before the next step starts.
    DurabilitySync
  | -- | Changes are persisted asynchronously while the next step executes.
    DurabilityAsync
  | -- | Changes are persisted only when the graph exits.
    DurabilityExit
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The default durability mode for the graph execution: changes are persisted asynchronously
--   while the next step executes.
defaultDurability :: Durability
defaultDurability = DurabilityAsync

-- | Information about an interrupt that occurred in a node.
--
-- The interrupt carries the value surfaced to the client, an optional
-- identifier that can be used to resume the interrupt directly, and an
-- optional schema for the value expected when resuming the interrupt.
data Interrupt = Interrupt
  { -- | The value associated with the interrupt.
    interruptValue :: Value
  , -- | The ID of the interrupt, or 'Nothing' when no ID was given.
    interruptId :: Maybe Text
  , -- | The schema for the value expected when resuming this interrupt, as a
    --   JSON schema object, or 'Nothing' when the graph provided none.
    interruptResponseSchema :: Maybe (Map Text Value)
  }
  deriving stock (Eq, Show)

-- | A value that bypasses a reducer and is written directly to a channel.
--
-- Receiving multiple 'Overwrite' values for the same channel in a single
-- super-step is an invalid update.
data Overwrite = Overwrite
  { -- | The value to write directly to the channel, bypassing any reducer.
    overwriteValue :: Value
  }
  deriving stock (Eq, Show)

-- | An update to the graph state, optionally attributed to a node or a task.
data StateUpdate = StateUpdate
  { -- | The values to update, or 'Nothing' when there are none.
    stateUpdateValues :: Maybe (Map Text Value)
  , -- | The name of the node the update is attributed to, if any.
    stateUpdateAsNode :: Maybe Text
  , -- | The identifier of the task the update is attributed to, if any.
    stateUpdateTaskId :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | A value written to a channel in one superstep.
--
-- A plain value is reduced with the channel operator; an overwrite replaces
-- the channel value.
data ChannelUpdate a
  = -- | A plain value, reduced with the channel operator.
    ChannelUpdateValue a
  | -- | An overwrite of the channel value.
    ChannelUpdateOverwrite a
  deriving stock (Eq, Show)

-- | The kind of timeout that triggered a node timeout error.
data TimeoutKind
  = -- | The timeout expired while the node was running.
    TimeoutRun
  | -- | The timeout expired while the node was idle.
    TimeoutIdle
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Which signals refresh the idle timeout of a node attempt.
data RefreshMode
  = -- | Refresh on standard graph progress signals and explicit heartbeats.
    RefreshAuto
  | -- | Refresh only on explicit heartbeats.
    RefreshHeartbeat
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | A policy for the timeouts of a node attempt.
--
-- The run timeout is a hard wall-clock cap for a single node attempt, never
-- refreshed by progress signals; the idle timeout expires when the attempt
-- makes no observable progress. Both timeouts are optional.
data TimeoutPolicy = TimeoutPolicy
  { -- | The run timeout, or 'Nothing' when the attempt has no run timeout.
    timeoutPolicyRunTimeout :: Maybe NominalDiffTime
  , -- | The idle timeout, or 'Nothing' when the attempt has no idle timeout.
    timeoutPolicyIdleTimeout :: Maybe NominalDiffTime
  , -- | Which signals refresh the idle timeout.
    timeoutPolicyRefreshMode :: RefreshMode
  }
  deriving stock (Eq, Ord, Show)

-- | Build a timeout policy from optional run and idle timeouts.
--
-- A timeout must be greater than zero; a zero or negative run or idle
-- timeout is rejected with an 'InvalidUpdateError' naming the offending
-- field, matching the Python source. The refresh mode defaults to
-- 'RefreshAuto'.
mkTimeoutPolicy :: Maybe NominalDiffTime -> Maybe NominalDiffTime -> Either GraphError TimeoutPolicy
mkTimeoutPolicy runTimeout idleTimeout =
  case (coerce runTimeout ("run_timeout must be greater than 0" :: Text), coerce idleTimeout ("idle_timeout must be greater than 0" :: Text)) of
    (Right run, Right idle) ->
      Right
        ( TimeoutPolicy
            { timeoutPolicyRunTimeout = run
            , timeoutPolicyIdleTimeout = idle
            , timeoutPolicyRefreshMode = RefreshAuto
            } )
    (Left err, _) -> Left err
    (_, Left err) -> Left err
  where
    coerce :: Maybe NominalDiffTime -> Text -> Either GraphError (Maybe NominalDiffTime)
    coerce timeout message =
      case timeout of
        Just t | t <= 0 -> Left (InvalidUpdateError message)
        _ -> Right timeout

-- | The configuration for retrying nodes.
--
-- After a failed attempt the engine waits for the initial interval, multiplies
-- the interval by the back-off factor after each retry and caps the delay at
-- the maximum interval; the predicate decides which failures are retried.
data RetryPolicy = RetryPolicy
  { -- | Amount of time that must elapse before the first retry occurs. In
    --   seconds.
    retryInitialInterval :: NominalDiffTime
  , -- | Multiplier by which the interval increases after each retry.
    retryBackoffFactor :: Double
  , -- | Maximum amount of time that may elapse between retries. In seconds.
    retryMaxInterval :: NominalDiffTime
  , -- | Maximum number of attempts to make before giving up, including the
    --   first.
    retryMaxAttempts :: Int
  , -- | Whether to add random jitter to the interval between retries.
    retryJitter :: Bool
  , -- | A predicate returning 'True' for the exceptions that should trigger a
    --   retry. The class and class-list forms of the Python @retry_on@ are
    --   converted to a predicate before they are stored.
    retryOn :: SomeException -> Bool
  }

-- | The configuration for caching nodes.
--
-- The key function generates a cache key from the node's input; the optional
-- time to live of an entry is in seconds and a 'Nothing' time to live means
-- the entry never expires.
data CachePolicy = CachePolicy
  { -- | The function generating a cache key from the node's input.
    cacheKeyFunc :: Value -> CacheKey
  , -- | The time to live of a cache entry in seconds, or 'Nothing' when the
    --   entry never expires.
    cacheTtl :: Maybe Int
  }

-- | The bytes of a cache key produced by the key function of a 'CachePolicy'.
--
-- Two equal inputs give the same key bytes; the bytes become the text part of
-- a cache entry's full key after a base64 encoding.
newtype CacheKey = CacheKey
  { -- | The bytes of a cache key produced by the key function of a 'CachePolicy'.
    unCacheKey :: ByteString
  }
  deriving stock (Eq, Ord, Show)

-- | A value sent to a node: the node name, the argument it receives and an
-- optional timeout policy for the node attempt.
--
-- A @Send@ is stored in the @__pregel_tasks@ channel so the runtime knows which nodes to call in
-- the next superstep. The timeout policy is written as an extra field only when present, so a
-- payload written without it decodes with 'Nothing' as the timeout policy.
data Send a
  = -- | Send an argument to a node.
    Send
  { -- | The name of the node the value is sent to.
    sendNode :: Text
  , -- | The argument passed to the node.
    sendArg :: a
  , -- | The timeout policy of the node attempt, or 'Nothing' when the attempt
    --   has none.
    sendTimeout :: Maybe TimeoutPolicy
  }
  deriving stock (Eq, Ord, Show)

-- | Where a command returned by a node is applied: the current graph or the
--   closest parent graph.
--
-- The Python source names the parent graph with the @__parent__@ sentinel
-- (@Command.PARENT@).
data CommandTarget
  = -- | Apply the command to the current graph.
    CurrentGraph
  | -- | Apply the command to the closest parent graph.
    ParentGraph
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The goto target of a command: the nodes or pushed tasks to run next.
--
-- The Python @goto@ accepts a node name, a sequence of node names, a @Send@,
-- or a sequence of @Send@ and node names; a sequence mixing node names and
-- sends is stored as 'GotoSends' after the node names are converted to sends.
data Goto
  = -- | Navigate to one or more node names of the target graph.
    GotoNodes [Text]
  | -- | Navigate to one or more @Send@ instructions of the target graph.
    GotoSends [Send Value]
  deriving stock (Eq, Show)

-- | The value a caller resumes a paused graph with, supplied through a
--   'Command'.
--
-- A single value is matched to the next interrupt in call order; a map from
-- interrupt identifier to value matches each interrupt by its identifier.
data ResumeValue
  = -- | Resume the next interrupt with one value.
    ResumeOne Value
  | -- | Resume interrupts by identifier, with one value per identifier.
    ResumeById (Map Text Value)
  deriving stock (Eq, Show)

-- | One or more commands to update the graph's state and route to nodes,
--   returned by a node instead of a plain state update.
--
-- All four fields are optional (@graph@, @update@, @resume@ and @goto@); a
-- command returned by a node applies its update and routes to its goto target
-- in the same step.
data Command = Command
  { -- | The graph the command is applied to, or 'Nothing' for the current
    --   graph.
    commandGraph :: Maybe CommandTarget
  , -- | The update to apply to the graph's state, or 'Nothing' when the
    --   command changes no state.
    commandUpdate :: Maybe Value
  , -- | The value to resume execution with, or 'Nothing' when the command
    --   resumes nothing.
    commandResume :: Maybe ResumeValue
  , -- | The nodes or sends to navigate to next, 'GotoNodes []' when the
    --   command routes nowhere.
    commandGoto :: Goto
  }
  deriving stock (Eq, Show)

-- | An error of the graph.
--
-- The errors are thrown by the graph; they can be caught with 'catch' from the
-- 'Exceptions' module. The channel layer and the loop also raise errors built
-- on this type; @LangGraph.Errors@ re-exports this type and provides the
-- channel and loop error values.
data GraphError
  = -- | The graph exceeded its recursion limit.
    GraphRecursionError !Int
  | -- | A node interrupted the graph, with the list of interrupts.
    GraphInterrupt [Interrupt]
  | -- | A node timed out after the given duration, of the given kind.
    NodeTimeoutError !Text !NominalDiffTime TimeoutKind
  | -- | A failure to update a channel with an invalid set of updates.
    InvalidUpdateError !Text
  deriving stock (Eq)

-- | Show the Python message of a graph error.
instance Show GraphError where
  show (GraphRecursionError limit) =
    "Maximum recursion limit of " ++ show limit ++ " exceeded."
  show (GraphInterrupt interrupts) =
    "Interrupted with " ++ show (length interrupts) ++ " interrupt(s)"
  show (NodeTimeoutError name timeout kind) =
    show name ++ " timed out after " ++ show timeout ++ " (" ++ show kind ++ ")"
  show (InvalidUpdateError message) = show message

-- | A graph error can abort a run.
instance Exception GraphError

-- | Reduce the values written to one channel in one superstep.
--
-- The values are reduced in order with the channel operator. A single overwrite
-- replaces the channel value and the later plain values of the same superstep
-- are skipped; two overwrites in one superstep return a 'GraphError', matching
-- the reducer of the Python binary operator channels.
overwriteUpdate ::
  (a -> a -> a) ->
  a ->
  [ChannelUpdate a] ->
  Either GraphError a
overwriteUpdate operator current updates = go current updates False
  where
    go value [] _ = Right value
    go value (update:rest) seenOverwrite
      | seenOverwrite =
          case update of
            ChannelUpdateOverwrite _ ->
              Left
                (InvalidUpdateError "Can receive only one Overwrite value per super-step.")
            ChannelUpdateValue _ -> go value rest seenOverwrite
      | otherwise =
          case update of
            ChannelUpdateValue v -> go (operator value v) rest False
            ChannelUpdateOverwrite v -> go v rest True

-- | The recursion limit of a run configuration.
--
-- 'RecursionLimitDefault' resolves to the library default, overridable by the
-- @LANGGRAPH_DEFAULT_RECURSION_LIMIT@ environment variable; an explicit limit
-- always wins, even when it equals the default.
data RecursionLimit
  = -- | Resolve to the default recursion limit.
    RecursionLimitDefault
  | -- | Use the given recursion limit.
    RecursionLimitExplicit Int
  deriving stock (Eq, Show)

-- | A value of the @configurable@ map of a run configuration.
--
-- The four scalar kinds mirror the Python JSON scalars; 'ConfigOpaque'
-- carries a serialized value for a type the graph does not decode here.
data ConfigValue
  = -- | A text value.
    ConfigText Text
  | -- | An integer value.
    ConfigInt Int
  | -- | A boolean value.
    ConfigBool Bool
  | -- | A floating-point value.
    ConfigDouble Double
  | -- | An opaque serialized value.
    ConfigOpaque TypedValue
  deriving stock (Eq, Show)

-- | The configuration of a run: the tags, the metadata, the recursion limit,
-- the @configurable@ values, the optional run name and run identifier, the
-- maximum concurrency, the durability, the store and the stream writer.
--
-- The record is not 'Eq' or 'Show': the stream writer is a function and the
-- store carries blocking operations.
data RunConfig = RunConfig
  { -- | The tags of the run, in order.
    configTags :: [Text]
  , -- | The metadata of the run, keyed by key name.
    configMetadata :: Map Text MetadataValue
  , -- | The recursion limit of the run.
    configRecursionLimit :: RecursionLimit
  , -- | The @configurable@ values of the run, keyed by key name.
    configConfigurable :: Map Text ConfigValue
  , -- | The name of the run, or 'Nothing' when the run is unnamed.
    configRunName :: Maybe Text
  , -- | The identifier of the run, or 'Nothing' when the run has none.
    configRunId :: Maybe Text
  , -- | The maximum concurrency of the run, or 'Nothing' when it is not set.
    configMaxConcurrency :: Maybe Int
  , -- | The durability mode of the run, or 'Nothing' when it is not set.
    configDurability :: Maybe Durability
  , -- | The store of the run, or 'Nothing' when the run has no store.
    configStore :: Maybe Store
  , -- | The writer of the streamed events of the run, called with each event.
    configStreamWriter :: Value -> IO ()
  }

-- | One segment of a task's path.
--
-- The path of a task mirrors the Python @path@ of @PregelTask@, a sequence of
-- segments that are either a node name (text), an index into a list of nodes
-- (integer), or a nested path (tuple).
data PathSegment
  = -- | A text segment, the name of a node in the path.
    PathText Text
  | -- | An integer segment, the index of a node in a list of nodes.
    PathInt Int
  | -- | A tuple segment, a nested path made of its own segments.
    PathTuple [PathSegment]
  deriving stock (Eq, Show)

-- | The state carried by a task.
--
-- A task may carry either the run configuration of the graph it runs in
-- (@TaskConfig@) or the state snapshot of the subgraph it runs
-- (@TaskSnapshot@). This mirrors the Python @state@ field of @PregelTask@,
-- @None | RunnableConfig | StateSnapshot@.
data TaskState
  = -- | The task carries the run configuration of the graph it runs in.
    TaskConfig RunConfig
  | -- | The task carries the state snapshot of the subgraph it runs.
    TaskSnapshot StateSnapshot

-- | A task of a step of the graph.
--
-- This mirrors the Python @PregelTask@ named tuple: the identifier, the node
-- name, the path of the task, an optional error (a failed task carries its
-- error), the interrupts the task raised, an optional state and an optional
-- result (a successful task carries its result).
data PregelTask = PregelTask
  { -- | The identifier of the task.
    pregelTaskId :: Text
  , -- | The name of the node the task runs.
    pregelTaskName :: Text
  , -- | The path of the task in the graph, as a sequence of path segments.
    pregelTaskPath :: [PathSegment]
  , -- | The error of the task, or 'Nothing' when the task did not fail. A
    --   failed task carries its error.
    pregelTaskError :: Maybe SomeException
  , -- | The interrupts the task raised, in call order.
    pregelTaskInterrupts :: [Interrupt]
  , -- | The state the task carries, or 'Nothing' when it carries none.
    pregelTaskState :: Maybe TaskState
  , -- | The result of the task, or 'Nothing' when the task did not produce
    --   one. A successful task carries its result.
    pregelTaskResult :: Maybe Value
  }

-- | A snapshot of the state of the graph at the beginning of a step.
--
-- This mirrors the Python @StateSnapshot@ named tuple: the current values of
-- the channels, the names of the nodes to run next, the configuration that
-- identifies the snapshot, optional checkpoint metadata, an optional creation
-- time, an optional parent configuration, the tasks of the step and the
-- interrupts waiting for an answer.
data StateSnapshot = StateSnapshot
  { -- | The current values of the channels.
    stateSnapshotValues :: Value
  , -- | The names of the nodes to execute in each task for this step.
    stateSnapshotNext :: [Text]
  , -- | The configuration used to fetch this snapshot.
    stateSnapshotConfig :: RunConfig
  , -- | The metadata associated with this snapshot, if any.
    stateSnapshotMetadata :: Maybe CheckpointMetadata
  , -- | The timestamp of snapshot creation, or 'Nothing' when unknown.
    stateSnapshotCreatedAt :: Maybe Text
  , -- | The configuration used to fetch the parent snapshot, if any.
    stateSnapshotParentConfig :: Maybe RunConfig
  , -- | The tasks to execute in this step. If already attempted, a task may
    --   contain an error.
    stateSnapshotTasks :: [PregelTask]
  , -- | The interrupts that occurred in this step and are waiting for an
    --   answer.
    stateSnapshotInterrupts :: [Interrupt]
  }

-- | Compare two tasks, ignoring the identity of the exception.
--
-- The fields are compared structurally. The error field, which is an
-- exception that does not implement 'Eq', is compared by its message, so two
-- tasks that failed with the same error compare as equal even when the
-- exceptions are different instances. The state field is compared by presence
-- and kind, because the run configuration and the state snapshot carry
-- functions and stores and are not comparable.
eqTask :: PregelTask -> PregelTask -> Bool
eqTask task1 task2 =
  pregelTaskId task1 == pregelTaskId task2
  && pregelTaskName task1 == pregelTaskName task2
  && pregelTaskPath task1 == pregelTaskPath task2
  && taskErrorEq (pregelTaskError task1) (pregelTaskError task2)
  && pregelTaskInterrupts task1 == pregelTaskInterrupts task2
  && taskStateEq (pregelTaskState task1) (pregelTaskState task2)
  && pregelTaskResult task1 == pregelTaskResult task2
  where
    -- | Whether two task errors are the same, ignoring the identity of the
    --   exception and comparing by its message.
    taskErrorEq taskError taskOther =
      case (taskError, taskOther) of
        (Nothing, Nothing) -> True
        (Just err, Just otherErr) -> show err == show otherErr
        _ -> False
    -- | Whether two task states are the same kind, ignoring their payload,
    --   which is not comparable.
    taskStateEq state1 state2 =
      case (state1, state2) of
        (Nothing, Nothing) -> True
        (Just (TaskConfig _), Just (TaskConfig _)) -> True
        (Just (TaskSnapshot _), Just (TaskSnapshot _)) -> True
        _ -> False
