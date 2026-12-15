-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}

-- | Delta snapshot values, @Send@ and the reserved channel names.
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

import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Text (Text)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (..)
  , TypeTag (..)
  , decodeFields
  , encodeField
  )

-- | The value a delta channel stores at a snapshot point.
newtype DeltaSnapshot v
  = -- | Wrap a value as a delta snapshot.
    DeltaSnapshot
  { -- | The value the snapshot wraps.
    unDeltaSnapshot :: v
  }
  deriving stock (Eq, Ord, Show)

-- | A value sent to a node: the node name and the argument it receives.
--
-- A @Send@ is stored in the @__pregel_tasks__@ channel so the runtime knows which nodes to call in
-- the next superstep.
data Send a
  = -- | Send an argument to a node.
    Send
  { -- | The name of the node the value is sent to.
    sendNode :: Text
  , -- | The argument passed to the node.
    sendArg :: a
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

-- | A @Send@ serializes as its node and argument under the @Send@ tag.
instance SerdeType a => SerdeType (Send a) where
  serdeTag _ = sendTag
  serdeTags _ = Set.insert sendTag (serdeTags (Proxy @a))
  serdeEncode (Send node argument) =
    encodeField (serdeEncode node) <> encodeField (serdeEncode argument)
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [nodeBytes, argumentBytes] ->
        Send <$> serdeDecode nodeBytes <*> serdeDecode argumentBytes
      _ -> Left "Send payload must contain exactly two fields"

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
