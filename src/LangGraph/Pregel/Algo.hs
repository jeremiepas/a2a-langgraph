-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | The step planner and the write application of the Pregel engine.
module LangGraph.Pregel.Algo
  ( PregelTaskWrites (..)
  , WritesOwner (..)
  , WritesSource (..)
  , TaskKey (..)
  , taskIdentifier
  , taskPathText
  , pullPath
  , pushPath
  , taskNamespace
  , PlanInput (..)
  , PlannedTask (..)
  , checkpointNullVersion
  , increment
  , ApplyResult (..)
  , applyWrites
  , prepareNextTasks
  , TaskPacket (..)
  , preparePushTask
  , prepareExecutableTasks
  , PrepareContext (..)
  , ScheduleSpec (..)
  , ScheduleResult (..)
  , scheduleTask
  , BreakpointSelector (..)
  , shouldInterrupt
  , LocalChannels (..)
  , localRead
  , sanitizeUntrackedInSend
  , taskResumeValues
  , taskResumeById
  , taskNullResume
  , isResumeIdMap
  , nullResumes
  , interruptIdsOf
  , taskScratchpad
  ) where

import Crypto.Hash.SHA256 (hash)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Control.Monad (foldM)
import Data.List (sort, sortOn)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Set (Set)
import Data.UUID qualified as UUID
import Data.Word (Word32)
import LangGraph.Pregel.Constants
  ( hiddenTag
  , interruptChannel
  , namespaceEnd
  , namespaceSeparator
  , nullTaskId
  , pullChannel
  , pushChannel
  , reservedNames
  , resumeChannel
  , returnChannel
  , tasksChannel
  )
import LangGraph.Checkpoint.Base (ChannelVersion (..), ChannelVersions, PendingWrite (..))
import Data.Foldable (toList)
import LangGraph.Channels.Base (Channel, channelAvailable, channelConsume, channelFinish, channelUpdate)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Errors (LangGraphError)
import LangGraph.Managed.Base (ManagedValueMapping, ManagedValueSpec (..))
import LangGraph.Pregel.IO (ChannelSelector, ChannelValues, readChannels)
import LangGraph.Scratchpad (PregelScratchpad, newScratchpad)
import LangGraph.Cache.Base (Cache, Namespace)
import LangGraph.Cache.Key (cacheLookup, cacheStore)
import LangGraph.Retry (RetryHooks, runWithRetry)
import LangGraph.Types (CacheKey, CachePolicy, PathSegment (..), RetryPolicy, Send (..), Value)

-- | The writes of a task, as 'applyWrites' reads them: the path, the node name,
-- the writes and the channels that triggered the task. It mirrors the Python
-- @PregelTaskWrites@.
data PregelTaskWrites = PregelTaskWrites
  { -- | The path of the task in the graph.
    twPath :: [PathSegment]
  , -- | The name of the node the task runs.
    twName :: Text
  , -- | The writes of the task, in order.
    twWrites :: [(Text, Value)]
  , -- | The channels that triggered the task.
    twTriggers :: [Text]
  }
  deriving stock (Eq, Show)

-- | A value that owns the writes of one task. It mirrors the Python
-- @WritesProtocol@.
class WritesOwner a where
  -- | The path of the task.
  ownerPath :: a -> [PathSegment]

  -- | The name of the node.
  ownerName :: a -> Text

  -- | The writes of the task, in order.
  ownerWrites :: a -> [(Text, Value)]

  -- | The channels that triggered the task.
  ownerTriggers :: a -> [Text]

instance WritesOwner PregelTaskWrites where
  ownerPath = twPath
  ownerName = twName
  ownerWrites = twWrites
  ownerTriggers = twTriggers

-- | Any owner of task writes, hidden behind its class.
data WritesSource = forall a. WritesOwner a => WritesSource a

instance WritesOwner WritesSource where
  ownerPath (WritesSource a) = ownerPath a
  ownerName (WritesSource a) = ownerName a
  ownerWrites (WritesSource a) = ownerWrites a
  ownerTriggers (WritesSource a) = ownerTriggers a

-- | What tells two tasks of the same node and step apart: the trigger names of a
-- pull task, or the index of the @Send@ of a push task.
data TaskKey
  = -- | A pull task, keyed by the names of its trigger channels.
    PullKey [Text]
  | -- | A push task, keyed by the index of its @Send@.
    PushKey Int
  deriving stock (Eq, Show)

-- | The path of a pull task, @[PULL, name]@.
pullPath :: Text -> [PathSegment]
pullPath name = [PathText pullChannel, PathText name]

-- | The path of a push task, @[PUSH, index]@.
pushPath :: Int -> [PathSegment]
pushPath index = [PathText pushChannel, PathInt index]

-- | The text of a task path, as Python @task_path_str@: integers are padded to
-- ten digits so the text sorts like the path, and a nested path is written
-- after a tilde.
taskPathText :: [PathSegment] -> Text
taskPathText = segmentText . PathTuple

segmentText :: PathSegment -> Text
segmentText = \case
  PathText t -> t
  PathInt n -> let s = Text.pack (show n) in Text.replicate (10 - Text.length s) "0" <> s
  PathTuple xs -> "~" <> Text.intercalate ", " (map segmentText xs)

-- | The identifier of a task: a UUID-shaped text computed from the checkpoint
-- identifier, the checkpoint namespace of the parent, the step, the node name
-- and the task key. The same position gives the same identifier. It follows
-- Python @_uuid5_str@, with SHA-256 in place of xxhash.
taskIdentifier :: Text -> Text -> Int -> Text -> TaskKey -> Text
taskIdentifier checkpointId parentNs step name key =
  UUID.toText (UUID.fromWords (word 0) ((word 4 .&. 0xFFFF0FFF) .|. 0x00005000) ((word 8 .&. 0x3FFFFFFF) .|. 0x80000000) (word 12))
  where
    parts = [checkpointId, parentNs, Text.pack (show step), name] <> keyParts
    keyParts = case key of
      PullKey triggers -> pullChannel : triggers
      PushKey index -> [pushChannel, Text.pack (show index)]
    digest :: ByteString
    digest = hash (ByteString.intercalate "\0" (map encodeUtf8 parts))
    -- The big-endian word at a byte offset of the digest; the version 5 and the
    -- variant bits are set on the words that hold bytes 6 and 8.
    word :: Int -> Word32
    word i = ByteString.foldl' (\acc w -> (acc `shiftL` 8) .|. fromIntegral w) 0 (ByteString.take 4 (ByteString.drop i digest))

-- | The checkpoint namespace of a task: the parent namespace, the node name and
-- the identifier, joined by the separators of @constants.py@.
taskNamespace :: Text -> Text -> Text -> Text
taskNamespace parentNs name taskId =
  (if Text.null parentNs then "" else parentNs <> namespaceSeparator)
    <> name
    <> namespaceEnd
    <> taskId

-- | Everything 'prepareNextTasks' reads: the position of the step, the nodes
-- with their trigger channels, the versions of the checkpoint, and the pending
-- @Send@ packets.
data PlanInput = PlanInput
  { -- | The identifier of the checkpoint the step is planned against.
    planCheckpointId :: Text
  , -- | The checkpoint namespace of the graph.
    planParentNs :: Text
  , -- | The step number.
    planStep :: Int
  , -- | The nodes of the graph with their trigger channels, in order.
    planNodes :: [(Text, [Text])]
  , -- | The current version of each channel.
    planVersions :: ChannelVersions
  , -- | The versions each node has seen, by node name.
    planVersionsSeen :: Map Text ChannelVersions
  , -- | Whether a channel is available (holds a value).
    planAvailable :: Text -> Bool
  , -- | The pending @Send@ packets of the task channel, in order.
    planSends :: [Send Value]
  , -- | The channels updated in the previous step, when known.
    planUpdated :: Maybe [Text]
  , -- | The map from a trigger channel to the nodes it triggers.
    planTriggerToNodes :: Map Text [Text]
  }

-- | A task of the next step, before it is made executable.
data PlannedTask = PlannedTask
  { -- | The identifier of the task.
    plannedId :: Text
  , -- | The checkpoint namespace of the task.
    plannedNamespace :: Text
  , -- | The path, node name, (empty) writes and triggers of the task.
    plannedWrites :: PregelTaskWrites
  , -- | The packet of a push task; 'Nothing' for a pull task.
    plannedSend :: Maybe (Send Value)
  }
  deriving stock (Eq, Show)

-- | A packet read from the task channel: a @Send@, or any other value, which
-- the planner ignores with a warning.
data TaskPacket
  = -- | A @Send@ packet.
    PacketSend (Send Value)
  | -- | A packet that is not a @Send@.
    PacketOther Value
  deriving stock (Eq, Show)

-- | The push task at an index of the task channel, following the @PUSH@ branch
-- of @prepare_single_task@. It is a warning, not a task, when the index is out
-- of range, the packet is not a @Send@, or the send node is unknown.
preparePushTask :: PlanInput -> [TaskPacket] -> Int -> Either Text PlannedTask
preparePushTask input packets idx
  | idx < 0 || idx >= length packets =
      Left ("Ignoring invalid packet index " <> Text.pack (show idx) <> " in the task channel")
  | otherwise = case packets !! idx of
      PacketOther _ ->
        Left ("Ignoring invalid packet at index " <> Text.pack (show idx) <> ": it is not a Send")
      PacketSend s
        | sendNode s `Map.member` Map.fromList (planNodes input) ->
            let tid = taskIdentifier (planCheckpointId input) (planParentNs input) (planStep input) (sendNode s) (PushKey idx)
             in Right
                  PlannedTask
                    { plannedId = tid
                    , plannedNamespace = taskNamespace (planParentNs input) (sendNode s) tid
                    , plannedWrites = PregelTaskWrites (pushPath idx) (sendNode s) [] [pushChannel]
                    , plannedSend = Just s
                    }
        | otherwise ->
            Left ("Ignoring unknown node name " <> sendNode s <> " in the packet at index " <> Text.pack (show idx))

-- | The warnings and the tasks of the next step, following
-- @prepare_next_tasks@: the task-channel @Send@ pass first, one push task per
-- valid packet at its index, then the pull tasks of 'prepareNextTasks'
-- ('planSends' is not read; the packets come from the argument).
prepareExecutableTasks :: PlanInput -> [TaskPacket] -> ([Text], [PlannedTask])
prepareExecutableTasks input packets = (warnings, pushes ++ prepareNextTasks input {planSends = []})
  where
    results = map (preparePushTask input packets) [0 .. length packets - 1]
    warnings = [w | Left w <- results]
    pushes = [t | Right t <- results]

-- | The null version of a set of channel versions: the zero of the type of its
-- first version, 'Nothing' when no channel has a version yet. It follows
-- Python @checkpoint_null_version@.
checkpointNullVersion :: ChannelVersions -> Maybe ChannelVersion
checkpointNullVersion versions = case Map.elems versions of
  [] -> Nothing
  VersionInt _ : _ -> Just (VersionInt 0)
  VersionFloat _ : _ -> Just (VersionFloat 0)
  VersionText _ : _ -> Just (VersionText "")

-- | The tasks of the next step, following @prepare_next_tasks@: first one push
-- task per pending @Send@ whose node exists, in order, then one pull task per
-- node with a trigger channel that is available and whose version is greater
-- than the version the node last saw (the triggers, sorted, are the names of
-- those channels). Pull tasks are scanned over the channels updated in the
-- previous step when 'planUpdated' and 'planTriggerToNodes' are both non-empty,
-- and over every node otherwise; both give the same tasks. With no channel
-- version at all, there is no pull task.
prepareNextTasks :: PlanInput -> [PlannedTask]
prepareNextTasks input = pushTasks ++ pullTasks
  where
    nodeMap = Map.fromList (planNodes input)
    pushTasks =
      [ PlannedTask
          { plannedId = tid
          , plannedNamespace = taskNamespace (planParentNs input) (sendNode s) tid
          , plannedWrites = PregelTaskWrites (pushPath idx) (sendNode s) [] [pushChannel]
          , plannedSend = Just s
          }
      | (idx, s) <- zip [0 ..] (planSends input)
      , sendNode s `Map.member` nodeMap
      , let tid = taskIdentifier (planCheckpointId input) (planParentNs input) (planStep input) (sendNode s) (PushKey idx)
      ]
    candidates = case planUpdated input of
      Just updated@(_ : _)
        | not (Map.null (planTriggerToNodes input)) ->
            Set.toAscList
              (Set.fromList (concatMap (\c -> Map.findWithDefault [] c (planTriggerToNodes input)) updated))
      _ -> map fst (planNodes input)
    pullTasks = case checkpointNullVersion (planVersions input) of
      Nothing -> []
      Just nullV -> mapMaybe (pullTask nullV) candidates
    pullTask nullV name = do
      triggers <- Map.lookup name nodeMap
      let seen = Map.findWithDefault Map.empty name (planVersionsSeen input)
          version c = Map.findWithDefault nullV c (planVersions input)
          fired =
            sort
              [ c
              | c <- triggers
              , planAvailable input c
              , version c > Map.findWithDefault nullV c seen
              ]
      if null fired
        then Nothing
        else
          let tid = taskIdentifier (planCheckpointId input) (planParentNs input) (planStep input) name (PullKey fired)
           in Just
                PlannedTask
                  { plannedId = tid
                  , plannedNamespace = taskNamespace (planParentNs input) name tid
                  , plannedWrites = PregelTaskWrites (pullPath name) name [] fired
                  , plannedSend = Nothing
                  }

-- | What 'scheduleTask' reads from the graph run: the cache of task writes, the
-- namespace its entries live under, and the hooks the retry loop calls around
-- each attempt. It is the part of the Python @prepare_next_tasks@ arguments
-- (@cache@ and the retry bookkeeping) that does not depend on the task.
data PrepareContext = PrepareContext
  { -- | The cache of task writes, or 'Nothing' when the graph has none.
    prepCache :: Maybe (Cache [(Text, Value)])
  , -- | The namespace the cache entries of the task are stored under.
    prepCacheNamespace :: Namespace
  , -- | The hooks the retry loop applies around each attempt.
    prepRetryHooks :: RetryHooks
  }

-- | The policies and the cache key of one task, as 'scheduleTask' reads them.
data ScheduleSpec = ScheduleSpec
  { -- | The retry policies of the task, tried in order.
    schedRetryPolicies :: [RetryPolicy]
  , -- | The cache policy of the task, or 'Nothing' when it is not cached.
    schedCachePolicy :: Maybe CachePolicy
  , -- | The cache key of the task input, or 'Nothing' when it is not cached.
    schedCacheKey :: Maybe CacheKey
  }

-- | How 'scheduleTask' got the writes of a task.
data ScheduleResult
  = -- | The writes came from the cache; the node did not run.
    FromCache [(Text, Value)]
  | -- | The node ran, with retries, and produced these writes.
    Executed [(Text, Value)]
  deriving stock (Eq, Show)

-- | Run a task under its retry limit and its cache. A cache hit returns the
-- stored writes without running the node. Otherwise the node runs through
-- 'runWithRetry': a failure the policies accept is retried up to the maximum
-- attempts, any other failure is rethrown at once. The writes of a successful
-- run are stored when the task has a cache policy and a key.
scheduleTask :: PrepareContext -> ScheduleSpec -> IO [(Text, Value)] -> IO ScheduleResult
scheduleTask ctx spec run = do
  cached <- case (prepCache ctx, schedCachePolicy spec, schedCacheKey spec) of
    (Just cache, Just _, Just key) -> cacheLookup cache (prepCacheNamespace ctx) key
    _ -> pure Nothing
  case cached of
    Just writes -> pure (FromCache writes)
    Nothing -> do
      writes <- runWithRetry (prepRetryHooks ctx) (schedRetryPolicies spec) run
      case (prepCache ctx, schedCachePolicy spec, schedCacheKey spec) of
        (Just cache, Just policy, Just key) -> cacheStore cache (prepCacheNamespace ctx) policy key writes
        _ -> pure ()
      pure (Executed writes)

-- | Which tasks a breakpoint list applies to: every task that does not carry
-- the hidden tag (Python @"*"@), or the tasks of the named nodes.
data BreakpointSelector
  = -- | Every task without the hidden tag.
    AllNodes
  | -- | Only the tasks of the named nodes.
    NamedNodes [Text]
  deriving stock (Eq, Show)

-- | The tasks a breakpoint stops, following @should_interrupt@. A breakpoint
-- fires only when some channel version is greater than the version
-- @__interrupt__@ last saw (a channel it never saw counts from the null version
-- of the same kind). The first two arguments are the channel versions and the
-- @__interrupt__@ entry of @versions_seen@; the accessors give the name and the
-- tags of a task. A hidden task is never matched by 'AllNodes'.
shouldInterrupt :: ChannelVersions -> ChannelVersions -> BreakpointSelector -> (a -> Text) -> (a -> [Text]) -> [a] -> [a]
shouldInterrupt versions seen selector name tags tasks
  | not advanced = []
  | otherwise = filter matches tasks
  where
    advanced = or [v > Map.findWithDefault (nullVersion v) chan seen | (chan, v) <- Map.toList versions]
    matches task = case selector of
      AllNodes -> hiddenTag `notElem` tags task
      NamedNodes names -> name task `elem` names
    nullVersion v = case v of
      VersionInt _ -> VersionInt 0
      VersionFloat _ -> VersionFloat 0
      VersionText _ -> VersionText ""

-- | The resume values of a task, following @_scratchpad@: the list its own
-- @__resume__@ write holds (a value that is not a list counts as one answer),
-- then the plain value the null task resumed with, which answers the next
-- interrupt the task raises. A map resume is not a plain value: see 'taskResumeById'.
taskResumeValues :: [PendingWrite Value] -> Text -> [Value]
taskResumeValues pending tid = ownValues <> maybe [] pure (taskNullResume pending)
  where
    ownValues = case [pendingValue w | w <- pending, pendingTaskId w == tid, pendingChannel w == resumeChannel] of
      [] -> []
      vs -> case last vs of
        Aeson.Array xs -> toList xs
        v -> [v]

-- | The plain value the null task resumed with, if any: the last @__resume__@ write of the null
-- task that is not a map by interrupt identifier. It answers the next question the run asks, and
-- the question is answered once: see 'taskResumeValues'.
taskNullResume :: [PendingWrite Value] -> Maybe Value
taskNullResume pending = case reverse [v | v <- nullResumes pending, not (isResumeIdMap (interruptIdsOf pending) v)] of
  v : _ -> Just v
  [] -> Nothing

-- | The resume values the null task holds for interrupts, by interrupt identifier: the
-- entries of its map resume writes, the later write winning. Only an object whose keys are all
-- interrupt identifiers counts as a map by identifier; any other object is a plain answer.
taskResumeById :: [PendingWrite Value] -> Map Text Value
taskResumeById pending =
  Map.fromList
    [ (Key.toText k, v)
    | Aeson.Object o <- filter (isResumeIdMap (interruptIdsOf pending)) (nullResumes pending)
    , (k, v) <- KeyMap.toList o
    ]

-- | The @__resume__@ writes of the null task, in order.
nullResumes :: [PendingWrite Value] -> [Value]
nullResumes pending = [pendingValue w | w <- pending, pendingTaskId w == nullTaskId, pendingChannel w == resumeChannel]

-- | Whether a resume value answers interrupts by identifier, following the check of
-- @_scratchpad@: it is a non-empty object whose keys are all interrupt identifiers the pending
-- writes know. Any other value, an object with other keys included, is a plain answer.
isResumeIdMap :: Set Text -> Value -> Bool
isResumeIdMap ids (Aeson.Object o) =
  not (KeyMap.null o) && all ((`Set.member` ids) . Key.toText) (KeyMap.keys o)
isResumeIdMap _ _ = False

-- | The identifiers of the interrupts the pending writes record: the entries of the last
-- @__interrupt__@ write of each task, which a later attempt of the task replaces.
interruptIdsOf :: [PendingWrite Value] -> Set Text
interruptIdsOf pending = Set.fromList (concatMap entries (Map.elems lastWrites))
  where
    lastWrites =
      Map.fromList
        [ (pendingTaskId w, pendingValue w)
        | w <- pending
        , pendingChannel w == interruptChannel
        , pendingTaskId w /= nullTaskId
        ]
    entries (Aeson.Array xs) = [t | Aeson.Object o <- toList xs, Just (Aeson.String t) <- [KeyMap.lookup "id" o]]
    entries _ = []

-- | The scratchpad of a task, following @_scratchpad@: the step, the stop step and the resume
-- slot filled from the pending writes by 'taskResumeValues'.
taskScratchpad :: [PendingWrite Value] -> Text -> Int -> Int -> IO PregelScratchpad
taskScratchpad pending tid step stop = newScratchpad step stop (taskResumeValues pending tid)

-- | The two views of the channels that 'localRead' chooses between: the
-- channels as the checkpoint saved them, and the channels after the writes of
-- the task are applied to a copy of them.
data LocalChannels = LocalChannels
  { -- | Read a channel as the checkpoint holds it.
    localSaved :: Text -> Either LangGraphError Value
  , -- | Read a channel from a copy that has had the given writes applied, as
    -- one step of 'applyWrites' would.
    localWithWrites :: [(Text, Value)] -> Text -> Either LangGraphError Value
  }

-- | Read channels and managed values for a running task, following Python
-- @local_read@. A fresh read (the flag is true) and a task with writes sees
-- the channels after those writes; any other read sees the checkpoint. A name
-- that is a managed value is computed from the scratchpad instead of read from
-- a channel. Empty channels are left out of a multi-channel read.
localRead
  :: PregelScratchpad
  -> ManagedValueMapping
  -> LocalChannels
  -> [(Text, Value)]
  -> Bool
  -> ChannelSelector
  -> Either LangGraphError ChannelValues
localRead scratchpad managed channels taskWrites fresh selector =
  readChannels reader selector True
  where
    channelReader
      | fresh && not (null taskWrites) = localWithWrites channels taskWrites
      | otherwise = localSaved channels
    reader name = case Map.lookup name managed of
      Just spec -> Right (managedGet spec scratchpad)
      Nothing -> channelReader name

-- | Remove the values of untracked channels from the argument of a @Send@
-- before it is written, so an untracked value is never persisted in the task
-- channel. Only a map argument is changed: its keys in the set are dropped.
sanitizeUntrackedInSend :: Set Text -> Send Value -> Send Value
sanitizeUntrackedInSend untracked send = case sendArg send of
  Aeson.Object o ->
    send {sendArg = Aeson.Object (KeyMap.filterWithKey (\k _ -> Key.toText k `Set.notMember` untracked) o)}
  _ -> send

-- | The next version of a channel: one for a channel with no version, the
-- version plus one for an integer or a floating-point version. A text version
-- cannot be incremented and restarts from one. It follows Python @increment@.
increment :: Maybe ChannelVersion -> ChannelVersion
increment Nothing = VersionInt 1
increment (Just (VersionInt n)) = VersionInt (n + 1)
increment (Just (VersionFloat n)) = VersionFloat (n + 1)
increment (Just (VersionText _)) = VersionInt 1

-- | The state after 'applyWrites': the channels, their versions, the versions
-- each node has seen, the channels that were updated and available, and the
-- warnings of the writes that were ignored.
data ApplyResult = ApplyResult
  { -- | The channels after the transition.
    applyChannels :: Map Text (SomeChannel Value)
  , -- | The channel versions after the transition.
    applyVersions :: ChannelVersions
  , -- | The @versions_seen@ after the transition.
    applyVersionsSeen :: Map Text ChannelVersions
  , -- | The channels that were updated and are available.
    applyUpdated :: Set Text
  , -- | The warnings of the writes to channels the graph does not declare.
    applyWarnings :: [Text]
  }

updateSome :: [Value] -> SomeChannel Value -> Either LangGraphError (SomeChannel Value, Bool)
updateSome vals (SomeChannel sp) = do
  ups <- traverse (restoreDecodeWrite sp) vals
  (c, changed) <- channelUpdate (restoreChannel sp) ups
  pure (SomeChannel sp {restoreChannel = c}, changed)

stepSome :: (forall c. Channel c => c -> Either LangGraphError (c, Bool)) -> SomeChannel Value -> Either LangGraphError (SomeChannel Value, Bool)
stepSome f (SomeChannel sp) = do
  (c, changed) <- f (restoreChannel sp)
  pure (SomeChannel sp {restoreChannel = c}, changed)

availableSome :: SomeChannel Value -> Bool
availableSome (SomeChannel sp) = channelAvailable (restoreChannel sp)

-- | Apply the writes of all tasks of a step in one transition, following
-- @apply_writes@. It records the current version of every channel a task read
-- (its triggers) in that task's @versions_seen@, consumes the non-reserved
-- channels the tasks triggered on, groups the writes per channel and updates
-- each channel once, gives every available channel that was not written the
-- empty update, and, when no updated channel triggers a node, finishes every
-- channel. A channel change advances it to the next version after the largest
-- one. A write to a reserved name or to the task channel is not applied; a
-- write to an undeclared channel is ignored with a warning. A channel counts as
-- updated only when its update changed it and it is available afterwards: a
-- channel that stays unavailable, or that the update left unchanged, does not
-- count.
applyWrites
  :: (Maybe ChannelVersion -> ChannelVersion)
  -- ^ The saver's next-version function.
  -> Map Text (SomeChannel Value)
  -- ^ The channels.
  -> ChannelVersions
  -- ^ The current channel versions.
  -> Map Text ChannelVersions
  -- ^ The current @versions_seen@.
  -> Map Text [Text]
  -- ^ The channel-to-nodes trigger map.
  -> [WritesSource]
  -- ^ The tasks of the step.
  -> Either LangGraphError ApplyResult
applyWrites nextVersion channels0 versions0 seen0 triggerToNodes tasksIn = do
  let tasks = sortOn (taskPathText . take 3 . ownerPath) tasksIn
      bumpStep = any (not . null . ownerTriggers) tasks
      next = nextVersion (if Map.null versions0 then Nothing else Just (maximum (Map.elems versions0)))
      seen1 =
        foldl
          ( \acc t ->
              Map.insertWith
                Map.union
                (ownerName t)
                (Map.fromList [(c, v) | c <- ownerTriggers t, Just v <- [Map.lookup c versions0]])
                acc
          )
          seen0
          tasks
      bump changed c vs = if changed then Map.insert c next vs else vs
      applicable c = c `Set.notMember` reservedNames && c /= tasksChannel && c /= returnChannel
      consumed = Set.toAscList (Set.fromList [c | t <- tasks, c <- ownerTriggers t, c `Set.notMember` reservedNames])
      grouped =
        Map.fromListWith
          (flip (++))
          [(c, [v]) | t <- tasks, (c, v) <- ownerWrites t, applicable c, c `Map.member` channels0]
      warnings =
        [ "Task " <> ownerName t <> " wrote to unknown channel " <> c <> ", ignoring it."
        | t <- tasks
        , (c, _) <- ownerWrites t
        , applicable c
        , c `Map.notMember` channels0
        ]
      -- a channel counts as updated only when the update changed it and it is available
      apply f (chs, vs, upd) c = case Map.lookup c chs of
        Nothing -> Right (chs, vs, upd)
        Just ch -> do
          (ch', changed) <- f ch
          let upd' = if changed && availableSome ch' then Set.insert c upd else upd
          pure (Map.insert c ch' chs, bump changed c vs, upd')
  (chs1, vs1, _) <-
    foldM
      (\(chs, vs, upd) c -> case Map.lookup c chs of
          Nothing -> Right (chs, vs, upd)
          Just ch -> do
            (ch', changed) <- stepSome channelConsume ch
            pure (Map.insert c ch' chs, bump changed c vs, upd))
      (channels0, versions0, Set.empty :: Set Text)
      consumed
  (chs2, vs2, upd2) <-
    foldM
      (\st (c, vals) -> apply (updateSome vals) st c)
      (chs1, vs1, Set.empty)
      (Map.toAscList grouped)
  (chs3, vs3, upd3) <-
    if bumpStep
      then
        foldM
          (\st@(chs, _, upd) c -> case Map.lookup c chs of
              Just ch | availableSome ch, c `Set.notMember` upd -> apply (updateSome []) st c
              _ -> Right st)
          (chs2, vs2, upd2)
          (Map.keys chs2)
      else Right (chs2, vs2, upd2)
  (chs4, vs4, upd4) <-
    if bumpStep && Set.null (Set.intersection upd3 (Map.keysSet triggerToNodes))
      then foldM (apply (stepSome channelFinish)) (chs3, vs3, upd3) (Map.keys chs3)
      else Right (chs3, vs3, upd3)
  pure
    ApplyResult
      { applyChannels = chs4
      , applyVersions = vs4
      , applyVersionsSeen = seen1
      , applyUpdated = upd4
      , applyWarnings = warnings
      }
