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
  ) where

import Codec.CBOR.Decoding (decodeInteger)
import Codec.CBOR.Encoding (encodeInteger)
import Data.Fixed (Fixed (MkFixed))
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, nominalDiffTimeToSeconds, secondsToNominalDiffTime)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (..)
  , TypeTag (..)
  , decodeFields
  , encodeField
  )
import LangGraph.Types (RefreshMode (..), Send (..), TimeoutPolicy (..))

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

-- | A @Send@ serializes as its node, argument and optional timeout policy
-- under the @Send@ tag.
--
-- A payload of exactly two fields is the legacy encoding without a timeout
-- policy, and decodes with 'Nothing' as the timeout policy. The timeout policy
-- field of a payload without a timeout is empty, matching the encoding of
-- 'Nothing'.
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
      <> encodeField (serdeEncode timeout)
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
