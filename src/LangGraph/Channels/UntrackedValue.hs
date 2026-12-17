-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The untracked value channel.
--
-- 'UntrackedValue' stores the last value received and is never checkpointed:
-- its stored form is always absent. It mirrors
-- @langgraph/channels/untracked_value.py@.
module LangGraph.Channels.UntrackedValue (
    UntrackedValue (..),
    newUntrackedValue,
    newUntrackedValueNoGuard
  ) where

import Data.Text (Text)
import LangGraph.Channels.Base
  ( Channel
  , ChannelStored
  , ChannelUpdate
  , ChannelValue
  , channelCopy
  , channelRead
  , channelRestore
  , channelStored
  , channelUpdate
  )
import LangGraph.Checkpoint.Serde.Base (SerdeType)
import LangGraph.Errors
  ( GraphError (InvalidUpdateError)
  , LangGraphError (EmptyChannel, GraphError)
  )
import qualified LangGraph.Types as Types

-- | A channel that holds the last value received, never checkpointed.
--
-- A fresh channel is empty and unavailable. An update with one write stores the
-- value; an empty update leaves the value and reports no change. With the guard
-- enabled, an update with more than one write is an invalid update; with the
-- guard disabled, the last write of the update is stored. The stored form is
-- always absent, so the value does not survive a checkpoint.
data UntrackedValue a
  = UntrackedValue
    { -- | The key of the channel, named in the invalid update error.
      untrackedValueKey :: Text
    , -- | The value of the channel, or 'Nothing' when the channel is empty.
      untrackedValueValue :: Maybe a
    , -- | Whether the guard is enabled; when enabled, an update with more than
      --   one write is an invalid update.
      untrackedValueGuard :: Bool
    }
  deriving stock (Eq, Show)

-- | A fresh, empty untracked value channel named by the key, with the guard
--   enabled.
--
-- The channel is unavailable until it receives its first write. The type of the
-- value is inferred from the usage of the channel.
newUntrackedValue :: Text -> UntrackedValue a
newUntrackedValue key = UntrackedValue key Nothing True

-- | A fresh, empty untracked value channel named by the key, with the guard
--   disabled.
--
-- The channel is unavailable until it receives its first write. The type of the
-- value is inferred from the usage of the channel.
newUntrackedValueNoGuard :: Text -> UntrackedValue a
newUntrackedValueNoGuard key = UntrackedValue key Nothing False

-- | The value of a channel update, unwrapped from its value or overwrite form.
updateValue :: Types.ChannelUpdate a -> a
updateValue (Types.ChannelUpdateValue v) = v
updateValue (Types.ChannelUpdateOverwrite v) = v

-- | The 'Channel' instance of 'UntrackedValue'.
instance SerdeType a => Channel (UntrackedValue a) where
  type ChannelValue (UntrackedValue a) = a
  type ChannelUpdate (UntrackedValue a) = Types.ChannelUpdate a
  type ChannelStored (UntrackedValue a) = a

  channelUpdate (UntrackedValue key value guard) updates = case updates of
    [] -> Right ((UntrackedValue key value guard), False)
    [Types.ChannelUpdateValue v] -> Right ((UntrackedValue key (Just v) guard), True)
    [Types.ChannelUpdateOverwrite v] -> Right ((UntrackedValue key (Just v) guard), True)
    _ ->
      if guard
        then Left
              ( GraphError
                  (InvalidUpdateError
                    ("At key '" <> key
                      <> "': UntrackedValue(guard=True) can receive only one value per step. Use guard=False if you want to store any one of multiple values."))
                )
          else Right
                ((UntrackedValue key (Just (updateValue (last updates))) guard), True)

  channelRead (UntrackedValue _ value _) = case value of
    Just v -> Right v
    Nothing -> Left EmptyChannel

  channelStored _ = Nothing

  channelRestore (UntrackedValue key _ guard) _ = UntrackedValue key Nothing guard

  channelCopy (UntrackedValue key value guard) = UntrackedValue key value guard
