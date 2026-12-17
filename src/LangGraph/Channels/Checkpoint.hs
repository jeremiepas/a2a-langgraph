-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# OPTIONS_GHC -Wno-orphans #-}
--
-- | Building a checkpoint from channels and restoring channels from a
-- checkpoint.
--
-- 'emptyCheckpoint' and 'createCheckpoint' build checkpoints from live
-- channels, 'deltaChannelsToSnapshot' and the counter plan decide which delta
-- channels snapshot, 'markBumpsSeen' keeps the versions seen consistent when a
-- snapshot bumps a channel, and 'channelsFromCheckpoint' restores channels
-- from a checkpoint, replaying the delta history of the channels that need
-- it. It mirrors @langgraph/pregel/_checkpoint.py@.
module LangGraph.Channels.Checkpoint (typedValueTag, emptyCheckpoint, copyCheckpoint) where

import qualified Data.Map as Map
import Data.Time.Clock (getCurrentTime)
import LangGraph.Checkpoint.Base (Checkpoint (..))
import LangGraph.Checkpoint.Id (newCheckpointId)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (..)
  , TypeTag (..)
  , TypedValue (..)
  , decodeFields
  , encodeField
  )

-- | The stable serializer tag of @TypedValue@.
--
-- The tag is the explicit string @LangGraph.Checkpoint.Serde.Base.TypedValue@.
typedValueTag :: TypeTag
typedValueTag = TypeTag "LangGraph.Checkpoint.Serde.Base.TypedValue"

-- | Build an empty checkpoint: the channel-layer format version @4@, a fresh
-- identifier, the current timestamp and empty channel values, channel
-- versions, versions seen and updated channels.
emptyCheckpoint :: IO (Checkpoint v)
emptyCheckpoint = do
  checkpointId <- newCheckpointId (Just (-2))
  timestamp <- getCurrentTime
  pure
    Checkpoint
      { checkpointVersion = 4
      , checkpointId = checkpointId
      , checkpointTimestamp = timestamp
      , checkpointValues = Map.empty
      , checkpointChannelVersions = Map.empty
      , checkpointVersionsSeen = Map.empty
      , checkpointUpdatedChannels = Nothing
      }

-- | Return a copy of the checkpoint value itself.
--
-- A checkpoint is an immutable value, so the copy is as safe as the original.
copyCheckpoint :: Checkpoint v -> Checkpoint v
copyCheckpoint = id

-- | A @TypedValue@ serializes as its inner tag and its payload under the
-- @TypedValue@ tag.
--
-- The inner tag is written as a text field and the payload is written
-- verbatim, so a value reads back with the same tag and payload even when its
-- inner type is not serializable by the serializer.
instance SerdeType TypedValue where
  serdeTag _ = typedValueTag
  serdeEncode (TypedValue tag payload) =
    encodeField (serdeEncode (unTypeTag tag)) <> encodeField payload
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [tagBytes, payloadBytes] -> do
        tag <- serdeDecode tagBytes
        pure (TypedValue (TypeTag tag) payloadBytes)
      _ -> Left "TypedValue payload must contain exactly two fields"
