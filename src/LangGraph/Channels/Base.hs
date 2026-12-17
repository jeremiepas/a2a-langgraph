-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}

-- | The channel interface.
--
-- The 'Channel' class with its three associated types — the value read, the
-- update written and the stored form checkpointed — and its operations, with
-- the defaults for availability, copy, consume, finish and replay, and the
-- overwrite matcher over 'Types.ChannelUpdateOverwrite'. It mirrors
-- @langgraph/channels/base.py@.
module LangGraph.Channels.Base (
    Channel,
    ChannelValue,
    ChannelUpdate,
    ChannelStored,
    channelUpdate,
    channelRead,
    channelAvailable,
    channelStored,
    channelRestore,
    channelCopy,
    channelConsume,
    channelFinish,
    channelReplay,
    matchOverwrite
  ) where

import qualified Data.List as List
import LangGraph.Checkpoint.Serde.Base (SerdeType)
import LangGraph.Errors (LangGraphError)
import qualified LangGraph.Types as Types

-- | The interface of a channel of a graph run.
--
-- A channel holds one field of the state of a run: it collects the values a
-- step writes to the field and applies them to the channel's current value. A
-- channel reports whether it changed, its current value, and the stored form
-- that the checkpoint layer persists, so a run can be resumed, replayed or
-- forked.
--
-- The three associated types are the value a channel reads, the update a step
-- writes, and the stored form the checkpoint persists. The stored form must be
-- serializable: a kind whose stored form lacks a 'SerdeType' instance is
-- rejected at compile time.
--
-- The order of the updates in a step is arbitrary, and an empty step is always
-- accepted. An update returns whether the channel changed and reports an
-- invalid update as an error. A read fails with an empty-channel error when the
-- channel was never updated or was cleared. Restoring a channel from its stored
-- form gives a channel with the same value and the same configuration.
class SerdeType (ChannelStored c) => Channel c where
  -- | The value a channel reads.
  type ChannelValue c

  -- | The update a step writes to the channel.
  type ChannelUpdate c

  -- | The stored form that the checkpoint persists.
  type ChannelStored c

  -- | Apply the sequence of all the writes the channel received in one step.
  --
  -- Returns the new channel and whether it changed; an invalid update is
  -- reported as an error. An empty sequence is always accepted and leaves the
  -- channel unchanged.
  channelUpdate :: c -> [ChannelUpdate c] -> Either LangGraphError (c, Bool)

  -- | Read the current value of the channel.
  --
  -- Fails with an empty-channel error when the channel was never updated or was
  -- cleared.
  channelRead :: c -> Either LangGraphError (ChannelValue c)

  -- | Report whether the channel is available.
  --
  -- Defaults to following the read: the channel is available when a read
  -- succeeds.
  channelAvailable :: c -> Bool
  channelAvailable channel = case channelRead channel of
    Right _ -> True
    Left _ -> False

  -- | The stored form that the checkpoint persists.
  --
  -- The stored form of an empty channel is absent.
  channelStored :: c -> Maybe (ChannelStored c)

  -- | Restore a channel from a stored form.
  --
  -- Restoring a channel from its stored form gives a channel with the same
  -- value and the same configuration.
  channelRestore :: c -> Maybe (ChannelStored c) -> c

  -- | Copy the channel.
  --
  -- Defaults to restoring the channel from its stored form; the copy is an
  -- independent channel.
  channelCopy :: c -> c
  channelCopy channel = channelRestore channel (channelStored channel)

  -- | Consume the channel.
  --
  -- Returns the new channel and whether it changed. Defaults to reporting no
  -- change.
  channelConsume :: c -> Either LangGraphError (c, Bool)
  channelConsume channel = Right (channel, False)

  -- | Finish the channel.
  --
  -- Returns the new channel and whether it changed. Defaults to reporting no
  -- change.
  channelFinish :: c -> Either LangGraphError (c, Bool)
  channelFinish channel = Right (channel, False)

  -- | Replay the writes onto the channel.
  --
  -- The default applies each write as the step of its own, in order.
  channelReplay :: c -> [ChannelUpdate c] -> Either LangGraphError c
  channelReplay channel updates = List.foldl' step (Right channel) updates
    where
      step current update = case current of
        Right ch -> case channelUpdate ch [update] of
          Right (next, _) -> Right next
          Left failure -> Left failure
        Left failure -> Left failure

-- | Match an overwrite out of a channel update.
--
-- Returns the value of an overwrite update, or 'Nothing' for a plain value
-- update.
matchOverwrite :: Types.ChannelUpdate a -> Maybe a
matchOverwrite (Types.ChannelUpdateOverwrite value) = Just value
matchOverwrite (Types.ChannelUpdateValue _) = Nothing
