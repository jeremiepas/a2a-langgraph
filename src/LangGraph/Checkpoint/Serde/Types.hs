-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}
-- The serializers of the @LangGraph.Types@ values live here because
-- @LangGraph.Types@ does not import the serializer modules.
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Delta snapshot values, @Send@ and the reserved channel names.
--
-- @Send@ itself is defined in @LangGraph.Types@ and re-exported here together
-- with its serializer, the serializer of the @TimeoutPolicy@ it carries and the
-- serializers of the @RefreshMode@ and duration types the policy holds.
module LangGraph.Checkpoint.Serde.Types
  ( DeltaSnapshot (..)
  , Send (..)
  , errorChannel
  , scheduledChannel
  , interruptChannel
  , resumeChannel
  , tasksChannel
  , reservedChannels
  , writesCacheNamespace
  ) where

import Codec.CBOR.Decoding (decodeInteger)
import Codec.CBOR.Encoding (encodeInteger)
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString, empty)
import qualified Data.ByteString.Lazy as ByteStringLazy
import Data.Fixed (Fixed (MkFixed))
import Data.Map (Map)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, nominalDiffTimeToSeconds, secondsToNominalDiffTime)
import LangGraph.Checkpoint.Base (CheckpointMetadata)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (..)
  , TypeTag (..)
  , decodeFields
  , encodeField
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Types
  ( Command (..)
  , CommandTarget (..)
  , Goto (..)
  , Interrupt (..)
  , Overwrite (..)
  , PathSegment (..)
  , PregelTask (..)
  , ResumeValue (..)
  , RefreshMode (..)
  , Send (..)
  , StateSnapshot (..)
  , StateUpdate (..)
  , TaskState (..)
  , TimeoutPolicy (..)
  , Value
  )
import LangGraph.Types.Config (defaultRunConfig)

-- | The value a delta channel stores at a snapshot point.
newtype DeltaSnapshot v
  = -- | Wrap a value as a delta snapshot.
    DeltaSnapshot
  { -- | The value the snapshot wraps.
    unDeltaSnapshot :: v
  }
  deriving stock (Eq, Ord, Show)

-- | The channel that carries an error raised by a task.
errorChannel :: Text
errorChannel = "__error__"

-- | The channel that carries scheduled tasks.
scheduledChannel :: Text
scheduledChannel = "__scheduled__"

-- | The channel that carries interrupts awaiting a human.
interruptChannel :: Text
interruptChannel = "__interrupt__"

-- | The channel that carries resumed interrupts.
resumeChannel :: Text
resumeChannel = "__resume__"

-- | The channel that carries the tasks of a superstep.
tasksChannel :: Text
tasksChannel = "__pregel_tasks"

-- | The first element of the cache namespace under which the writes of a node
-- or a task are cached (the Python @CACHE_NS_WRITES@). It is a cache namespace,
-- not a channel, so it is not one of the 'reservedChannels'.
writesCacheNamespace :: Text
writesCacheNamespace = "__pregel_ns_writes"

-- | The five channel names the runtime reserves for itself.
reservedChannels :: [Text]
reservedChannels =
  [ errorChannel
  , scheduledChannel
  , interruptChannel
  , resumeChannel
  , tasksChannel
  ]

-- | A delta snapshot serializes as its wrapped value under the delta snapshot tag.
instance SerdeType v => SerdeType (DeltaSnapshot v) where
  serdeTag _ = deltaSnapshotTag
  serdeTags _ = Set.insert deltaSnapshotTag (serdeTags (Proxy @v))
  serdeEncode (DeltaSnapshot value) = serdeEncode value
  serdeDecode bytes = DeltaSnapshot <$> serdeDecode bytes

-- | A refresh mode serializes as its name under the @RefreshMode@ tag.
--
-- The names are @auto@ and @heartbeat@.
instance SerdeType RefreshMode where
  serdeTag _ = refreshModeTag
  serdeEncode mode = serdeEncode (refreshModeName mode)
  serdeDecode bytes = do
    name <- serdeDecode bytes
    maybe (Left ("unknown refresh mode: " <> name)) Right (refreshModeFromName name)

-- | The name of a refresh mode.
refreshModeName :: RefreshMode -> Text
refreshModeName mode =
  case mode of
    RefreshAuto -> "auto"
    RefreshHeartbeat -> "heartbeat"

-- | A refresh mode from its name.
refreshModeFromName :: Text -> Maybe RefreshMode
refreshModeFromName name =
  case name of
    "auto" -> Just RefreshAuto
    "heartbeat" -> Just RefreshHeartbeat
    _ -> Nothing

-- | A duration serializes as its count of picoseconds under the
-- @NominalDiffTime@ tag.
instance SerdeType NominalDiffTime where
  serdeTag _ = nominalDiffTimeTag
  serdePut = encodeInteger . nominalDiffTimeToPicoseconds
  serdeGet = nominalDiffTimeFromPicoseconds <$> decodeInteger

-- | The count of picoseconds of a duration.
nominalDiffTimeToPicoseconds :: NominalDiffTime -> Integer
nominalDiffTimeToPicoseconds duration =
  case nominalDiffTimeToSeconds duration of
    MkFixed picoseconds -> picoseconds

-- | A duration from its count of picoseconds.
nominalDiffTimeFromPicoseconds :: Integer -> NominalDiffTime
nominalDiffTimeFromPicoseconds = secondsToNominalDiffTime . MkFixed

-- | A timeout policy serializes as its run timeout, its idle timeout and its
-- refresh mode under the @TimeoutPolicy@ tag.
--
-- An absent run or idle timeout is an empty field, matching the encoding of
-- 'Nothing'.
instance SerdeType TimeoutPolicy where
  serdeTag _ = timeoutPolicyTag
  serdeEncode policy =
    encodeField (serdeEncode (timeoutPolicyRunTimeout policy))
      <> encodeField (serdeEncode (timeoutPolicyIdleTimeout policy))
      <> encodeField (serdeEncode (timeoutPolicyRefreshMode policy))
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [runBytes, idleBytes, refreshBytes] ->
        TimeoutPolicy
          <$> serdeDecode runBytes
          <*> serdeDecode idleBytes
          <*> serdeDecode refreshBytes
      _ -> Left "TimeoutPolicy payload must contain exactly three fields"

-- | A @Send@ serializes as its node, argument and, when present, its timeout
-- policy under the @Send@ tag.
--
-- The timeout policy is written as an extra field only when present, so a
-- send without a timeout has the same two-field payload as the legacy
-- encoding of @a2a-langgraph-checkpoint@, and a payload of exactly two fields
-- decodes with 'Nothing' as the timeout policy.
instance SerdeType a => SerdeType (Send a) where
  serdeTag _ = sendTag
  serdeTags _ =
    Set.insert
      sendTag
      ( Set.union
          (serdeTags (Proxy @a))
          (serdeTags (Proxy @(Maybe TimeoutPolicy)))
      )
  serdeEncode (Send node argument timeout) =
    encodeField (serdeEncode node)
      <> encodeField (serdeEncode argument)
      <> case timeout of
        Just _ -> encodeField (serdeEncode timeout)
        Nothing -> empty
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [nodeBytes, argumentBytes] ->
        Send
          <$> serdeDecode nodeBytes
          <*> serdeDecode argumentBytes
          <*> pure Nothing
      [nodeBytes, argumentBytes, timeoutBytes] ->
        Send
          <$> serdeDecode nodeBytes
          <*> serdeDecode argumentBytes
          <*> serdeDecode timeoutBytes
      _ -> Left "Send payload must contain two or three fields"

-- | A JSON value serializes as its JSON encoding under the @Aeson.Value@ tag.
instance SerdeType Value where
  serdeTag _ = valueTag
  serdeEncode value = ByteStringLazy.toStrict (Aeson.encode value)
  serdeDecode bytes =
    case Aeson.decodeStrict bytes of
      Just value -> Right value
      Nothing -> Left "invalid JSON value payload"

-- | The length-prefixed field of the kind name of a tagged payload.
kindField :: Text -> ByteString
kindField = encodeField . serdeEncode

-- | A command target serializes as its name under the @CommandTarget@ tag.
--
-- The names are @current@ and @__parent__@.
instance SerdeType CommandTarget where
  serdeTag _ = commandTargetTag
  serdeEncode target = serdeEncode (commandTargetName target)
  serdeDecode bytes = do
    name <- serdeDecode bytes
    maybe (Left ("unknown command target: " <> name)) Right (commandTargetFromName name)

-- | The name of a command target.
commandTargetName :: CommandTarget -> Text
commandTargetName target =
  case target of
    CurrentGraph -> "current"
    ParentGraph -> "__parent__"

-- | A command target from its name.
commandTargetFromName :: Text -> Maybe CommandTarget
commandTargetFromName name =
  case name of
    "current" -> Just CurrentGraph
    "__parent__" -> Just ParentGraph
    _ -> Nothing

-- | A resume value serializes as its kind and its payload under the
-- @ResumeValue@ tag.
--
-- The kinds are @one@ for a single value and @by_id@ for a map from interrupt
-- identifier to value.
instance SerdeType ResumeValue where
  serdeTag _ = resumeValueTag
  serdeTags _ =
    Set.insert
      resumeValueTag
      ( Set.union
          (serdeTags (Proxy @Value))
          (serdeTags (Proxy @(Map Text Value)))
        )
  serdeEncode (ResumeOne value) =
    kindField "one" <> encodeField (serdeEncode value)
  serdeEncode (ResumeById values) =
    kindField "by_id" <> encodeField (serdeEncode values)
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [kindBytes, payloadBytes] -> do
        kind <- serdeDecode kindBytes
        case kind of
          "one" -> ResumeOne <$> serdeDecode payloadBytes
          "by_id" -> ResumeById <$> serdeDecode payloadBytes
          _ -> Left ("unknown resume value kind: " <> kind)
      _ -> Left "ResumeValue payload must contain exactly two fields"

-- | A goto target serializes as its kind and its payload under the @Goto@ tag.
--
-- The kinds are @nodes@ for node names and @sends@ for sends.
instance SerdeType Goto where
  serdeTag _ = gotoTag
  serdeTags _ =
    Set.insert
      gotoTag
      ( Set.union
          (serdeTags (Proxy @[Text]))
          (serdeTags (Proxy @[Send Value]))
        )
  serdeEncode (GotoNodes nodes) =
    kindField "nodes" <> encodeField (serdeEncode nodes)
  serdeEncode (GotoSends sends) =
    kindField "sends" <> encodeField (serdeEncode sends)
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [kindBytes, payloadBytes] -> do
        kind <- serdeDecode kindBytes
        case kind of
          "nodes" -> GotoNodes <$> serdeDecode payloadBytes
          "sends" -> GotoSends <$> serdeDecode payloadBytes
          _ -> Left ("unknown goto kind: " <> kind)
      _ -> Left "Goto payload must contain exactly two fields"

-- | A path segment serializes as its kind and its payload under the
-- @PathSegment@ tag.
--
-- The kinds are @text@ for a node name, @int@ for an index and @tuple@ for a
-- nested path. The tags of the nested segments are not collected: a tuple
-- segment carries segments of the same type, so collecting them would not
-- terminate.
instance SerdeType PathSegment where
  serdeTag _ = pathSegmentTag
  serdeTags _ =
    Set.insert
      pathSegmentTag
      ( Set.union
          (serdeTags (Proxy @Text))
          (serdeTags (Proxy @Int))
        )
  serdeEncode (PathText text) =
    kindField "text" <> encodeField (serdeEncode text)
  serdeEncode (PathInt number) =
    kindField "int" <> encodeField (serdeEncode number)
  serdeEncode (PathTuple segments) =
    kindField "tuple" <> encodeField (serdeEncode segments)
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [kindBytes, payloadBytes] -> do
        kind <- serdeDecode kindBytes
        case kind of
          "text" -> PathText <$> serdeDecode payloadBytes
          "int" -> PathInt <$> serdeDecode payloadBytes
          "tuple" -> PathTuple <$> serdeDecode payloadBytes
          _ -> Left ("unknown path segment kind: " <> kind)
      _ -> Left "PathSegment payload must contain exactly two fields"

-- | A task state serializes as its kind and, for a snapshot, the payload of
-- the nested state snapshot under the @TaskState@ tag.
--
-- A task config carries a run configuration, which is not serializable, so it
-- is written without a payload and read back as the default run configuration.
-- The tags of the nested snapshot are not collected: the snapshot collects the
-- tags of the task state it carries, so including them would not terminate.
instance SerdeType TaskState where
  serdeTag _ = taskStateTag
  serdeTags _ = Set.insert taskStateTag (serdeTags (Proxy @Text))
  serdeEncode (TaskConfig _) = kindField "config"
  serdeEncode (TaskSnapshot snapshot) =
    kindField "snapshot" <> encodeField (serdeEncode snapshot)
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [kindBytes] -> do
        kind <- serdeDecode kindBytes
        case kind of
          "config" -> Right (TaskConfig defaultRunConfig)
          _ -> Left ("unknown task state kind: " <> kind)
      [kindBytes, snapshotBytes] -> do
        kind <- serdeDecode kindBytes
        case kind of
          "snapshot" -> TaskSnapshot <$> serdeDecode snapshotBytes
          _ -> Left ("unknown task state kind: " <> kind)
      _ -> Left "TaskState payload must contain one or two fields"

-- | An interrupt serializes as its value, its optional identifier and its
-- optional response schema under the @Interrupt@ tag.
instance SerdeType Interrupt where
  serdeTag _ = interruptTag
  serdeTags _ =
    Set.insert
      interruptTag
      ( Set.unions
          [ serdeTags (Proxy @Value)
          , serdeTags (Proxy @(Maybe Text))
          , serdeTags (Proxy @(Map Text Value))
          ]
        )
  serdeEncode interrupt =
    encodeField (serdeEncode (interruptValue interrupt))
      <> encodeField (serdeEncode (interruptId interrupt))
      <> encodeField (serdeEncode (interruptResponseSchema interrupt))
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [valueBytes, idBytes, schemaBytes] ->
        Interrupt
          <$> serdeDecode valueBytes
          <*> serdeDecode idBytes
          <*> serdeDecode schemaBytes
      _ -> Left "Interrupt payload must contain exactly three fields"

-- | A command serializes as its optional graph, update, resume value and its
-- goto target under the @Command@ tag.
instance SerdeType Command where
  serdeTag _ = commandTag
  serdeTags _ =
    Set.insert
      commandTag
      ( Set.unions
          [ serdeTags (Proxy @(Maybe CommandTarget))
          , serdeTags (Proxy @(Maybe Value))
          , serdeTags (Proxy @(Maybe ResumeValue))
          , serdeTags (Proxy @Goto)
          ]
        )
  serdeEncode command =
    encodeField (serdeEncode (commandGraph command))
      <> encodeField (serdeEncode (commandUpdate command))
      <> encodeField (serdeEncode (commandResume command))
      <> encodeField (serdeEncode (commandGoto command))
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [graphBytes, updateBytes, resumeBytes, gotoBytes] ->
        Command
          <$> serdeDecode graphBytes
          <*> serdeDecode updateBytes
          <*> serdeDecode resumeBytes
          <*> serdeDecode gotoBytes
      _ -> Left "Command payload must contain exactly four fields"

-- | A state update serializes as its optional values, node and task
-- identifier under the @StateUpdate@ tag.
instance SerdeType StateUpdate where
  serdeTag _ = stateUpdateTag
  serdeTags _ =
    Set.insert
      stateUpdateTag
      ( Set.unions
          [ serdeTags (Proxy @(Map Text Value))
          , serdeTags (Proxy @(Maybe Text))
          , serdeTags (Proxy @(Maybe Text))
          ]
        )
  serdeEncode stateUpdate =
    encodeField (serdeEncode (stateUpdateValues stateUpdate))
      <> encodeField (serdeEncode (stateUpdateAsNode stateUpdate))
      <> encodeField (serdeEncode (stateUpdateTaskId stateUpdate))
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [valuesBytes, asNodeBytes, taskIdBytes] ->
        StateUpdate
          <$> serdeDecode valuesBytes
          <*> serdeDecode asNodeBytes
          <*> serdeDecode taskIdBytes
      _ -> Left "StateUpdate payload must contain exactly three fields"

-- | An overwrite serializes as its value under the @Overwrite@ tag.
instance SerdeType Overwrite where
  serdeTag _ = overwriteTag
  serdeTags _ = Set.insert overwriteTag (serdeTags (Proxy @Value))
  serdeEncode overwrite = encodeField (serdeEncode (overwriteValue overwrite))
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [valueBytes] -> Overwrite <$> serdeDecode valueBytes
      _ -> Left "Overwrite payload must contain exactly one field"

-- | A task serializes as its identifier, name, path, interrupts, state and
-- result under the @PregelTask@ tag.
--
-- The error is not serializable, so it is dropped on write and read back as
-- 'Nothing'.
instance SerdeType PregelTask where
  serdeTag _ = pregelTaskTag
  serdeTags _ =
    Set.insert
      pregelTaskTag
      ( Set.unions
          [ serdeTags (Proxy @Text)
          , serdeTags (Proxy @[PathSegment])
          , serdeTags (Proxy @[Interrupt])
          , serdeTags (Proxy @(Maybe TaskState))
          , serdeTags (Proxy @(Maybe Value))
          ]
        )
  serdeEncode task =
    encodeField (serdeEncode (pregelTaskId task))
      <> encodeField (serdeEncode (pregelTaskName task))
      <> encodeField (serdeEncode (pregelTaskPath task))
      <> encodeField (serdeEncode (pregelTaskInterrupts task))
      <> encodeField (serdeEncode (pregelTaskState task))
      <> encodeField (serdeEncode (pregelTaskResult task))
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [idBytes, nameBytes, pathBytes, interruptsBytes, stateBytes, resultBytes] ->
        PregelTask
          <$> serdeDecode idBytes
          <*> serdeDecode nameBytes
          <*> serdeDecode pathBytes
          <*> pure Nothing
          <*> serdeDecode interruptsBytes
          <*> serdeDecode stateBytes
          <*> serdeDecode resultBytes
      _ -> Left "PregelTask payload must contain exactly six fields"

-- | A state snapshot serializes as its values, next, metadata, creation time,
-- tasks and interrupts under the @StateSnapshot@ tag.
--
-- The configuration is not serializable, so it is dropped on write and read
-- back as the default run configuration; the parent configuration is read back
-- as 'Nothing'.
instance SerdeType StateSnapshot where
  serdeTag _ = stateSnapshotTag
  serdeTags _ =
    Set.insert
      stateSnapshotTag
      ( Set.unions
          [ serdeTags (Proxy @Value)
          , serdeTags (Proxy @[Text])
          , serdeTags (Proxy @(Maybe CheckpointMetadata))
          , serdeTags (Proxy @(Maybe Text))
          , serdeTags (Proxy @[PregelTask])
          , serdeTags (Proxy @[Interrupt])
          ]
        )
  serdeEncode snapshot =
    encodeField (serdeEncode (stateSnapshotValues snapshot))
      <> encodeField (serdeEncode (stateSnapshotNext snapshot))
      <> encodeField (serdeEncode (stateSnapshotMetadata snapshot))
      <> encodeField (serdeEncode (stateSnapshotCreatedAt snapshot))
      <> encodeField (serdeEncode (stateSnapshotTasks snapshot))
      <> encodeField (serdeEncode (stateSnapshotInterrupts snapshot))
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [valuesBytes, nextBytes, metadataBytes, createdAtBytes, tasksBytes, interruptsBytes] ->
        StateSnapshot
          <$> serdeDecode valuesBytes
          <*> serdeDecode nextBytes
          <*> pure defaultRunConfig
          <*> serdeDecode metadataBytes
          <*> serdeDecode createdAtBytes
          <*> pure Nothing
          <*> serdeDecode tasksBytes
          <*> serdeDecode interruptsBytes
      _ -> Left "StateSnapshot payload must contain exactly six fields"

-- | The stable serializer tag of @DeltaSnapshot@.
--
-- The tag is the explicit string @LangGraph.Checkpoint.Serde.Types.DeltaSnapshot@.
deltaSnapshotTag :: TypeTag
deltaSnapshotTag = TypeTag "LangGraph.Checkpoint.Serde.Types.DeltaSnapshot"

-- | The stable serializer tag of @Send@.
--
-- The tag is the explicit string @LangGraph.Checkpoint.Serde.Types.Send@.
sendTag :: TypeTag
sendTag = TypeTag "LangGraph.Checkpoint.Serde.Types.Send"

-- | The stable serializer tag of a duration.
--
-- The tag is the explicit string @LangGraph.Types.NominalDiffTime@.
nominalDiffTimeTag :: TypeTag
nominalDiffTimeTag = TypeTag "LangGraph.Types.NominalDiffTime"

-- | The stable serializer tag of @RefreshMode@.
--
-- The tag is the explicit string @LangGraph.Types.RefreshMode@.
refreshModeTag :: TypeTag
refreshModeTag = TypeTag "LangGraph.Types.RefreshMode"

-- | The stable serializer tag of @TimeoutPolicy@.
--
-- The tag is the explicit string @LangGraph.Types.TimeoutPolicy@.
timeoutPolicyTag :: TypeTag
timeoutPolicyTag = TypeTag "LangGraph.Types.TimeoutPolicy"

-- | The stable serializer tag of a JSON value.
--
-- The tag is the explicit string @Aeson.Value@.
valueTag :: TypeTag
valueTag = TypeTag "Aeson.Value"

-- | The stable serializer tag of @CommandTarget@.
--
-- The tag is the explicit string @LangGraph.Types.CommandTarget@.
commandTargetTag :: TypeTag
commandTargetTag = TypeTag "LangGraph.Types.CommandTarget"

-- | The stable serializer tag of @ResumeValue@.
--
-- The tag is the explicit string @LangGraph.Types.ResumeValue@.
resumeValueTag :: TypeTag
resumeValueTag = TypeTag "LangGraph.Types.ResumeValue"

-- | The stable serializer tag of @Goto@.
--
-- The tag is the explicit string @LangGraph.Types.Goto@.
gotoTag :: TypeTag
gotoTag = TypeTag "LangGraph.Types.Goto"

-- | The stable serializer tag of @PathSegment@.
--
-- The tag is the explicit string @LangGraph.Types.PathSegment@.
pathSegmentTag :: TypeTag
pathSegmentTag = TypeTag "LangGraph.Types.PathSegment"

-- | The stable serializer tag of @TaskState@.
--
-- The tag is the explicit string @LangGraph.Types.TaskState@.
taskStateTag :: TypeTag
taskStateTag = TypeTag "LangGraph.Types.TaskState"

-- | The stable serializer tag of @Interrupt@.
--
-- The tag is the explicit string @LangGraph.Types.Interrupt@.
interruptTag :: TypeTag
interruptTag = TypeTag "LangGraph.Types.Interrupt"

-- | The stable serializer tag of @Command@.
--
-- The tag is the explicit string @LangGraph.Types.Command@.
commandTag :: TypeTag
commandTag = TypeTag "LangGraph.Types.Command"

-- | The stable serializer tag of @StateUpdate@.
--
-- The tag is the explicit string @LangGraph.Types.StateUpdate@.
stateUpdateTag :: TypeTag
stateUpdateTag = TypeTag "LangGraph.Types.StateUpdate"

-- | The stable serializer tag of @Overwrite@.
--
-- The tag is the explicit string @LangGraph.Types.Overwrite@.
overwriteTag :: TypeTag
overwriteTag = TypeTag "LangGraph.Types.Overwrite"

-- | The stable serializer tag of @PregelTask@.
--
-- The tag is the explicit string @LangGraph.Types.PregelTask@.
pregelTaskTag :: TypeTag
pregelTaskTag = TypeTag "LangGraph.Types.PregelTask"

-- | The stable serializer tag of @StateSnapshot@.
--
-- The tag is the explicit string @LangGraph.Types.StateSnapshot@.
stateSnapshotTag :: TypeTag
stateSnapshotTag = TypeTag "LangGraph.Types.StateSnapshot"
