-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The ephemeral value channel.
--
-- 'EphemeralValue' keeps the value of the step immediately preceding and
-- clears it on the next update, with a guard against more than one write per
-- step. It mirrors @langgraph/channels/ephemeral_value.py@.
module LangGraph.Channels.EphemeralValue (
    EphemeralValue (..),
    newEphemeralValue,
    newEphemeralValueNoGuard
  ) where

import Data.Text (Text)
import LangGraph.Channels.Base
  ( Channel
  , ChannelStored
  , ChannelUpdate
  , ChannelValue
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

-- | A channel that holds the value written in the step immediately preceding,
--   clearing it on the next update.
--
-- A fresh channel is empty and unavailable. An update with one write stores the
-- value; an empty update clears the stored value and reports a change. With
-- the guard enabled, an update with more than one write is an invalid update;
-- with the guard disabled, the last write of the update is stored. The stored
-- form is the value, or absent when the channel is empty.
data EphemeralValue a
  = EphemeralValue
    { -- | The key of the channel, named in the invalid update error.
      ephemeralValueKey :: Text
    , -- | The value of the channel, or 'Nothing' when the channel is empty.
      ephemeralValueValue :: Maybe a
    , -- | Whether the guard is enabled; when enabled, an update with more than
      --   one write is an invalid update.
      ephemeralValueGuard :: Bool
    }
  deriving stock (Eq, Show)

-- | A fresh, empty ephemeral value channel named by the key, with the guard
--   enabled.
--
-- The channel is unavailable until it receives its first write. The type of the
-- value is inferred from the usage of the channel.
newEphemeralValue :: Text -> EphemeralValue a
newEphemeralValue key = EphemeralValue key Nothing True

-- | A fresh, empty ephemeral value channel named by the key, with the guard
--   disabled.
--
-- The channel is unavailable until it receives its first write. The type of the
-- value is inferred from the usage of the channel.
newEphemeralValueNoGuard :: Text -> EphemeralValue a
newEphemeralValueNoGuard key = EphemeralValue key Nothing False

-- | The value of a channel update, unwrapped from its value or overwrite form.
updateValue :: Types.ChannelUpdate a -> a
updateValue (Types.ChannelUpdateValue v) = v
updateValue (Types.ChannelUpdateOverwrite v) = v

-- | The 'Channel' instance of 'EphemeralValue'.
instance SerdeType a => Channel (EphemeralValue a) where
  type ChannelValue (EphemeralValue a) = a
  type ChannelUpdate (EphemeralValue a) = Types.ChannelUpdate a
  type ChannelStored (EphemeralValue a) = a

  channelUpdate (EphemeralValue key value guard) updates = case updates of
    [] -> case value of
      Nothing -> Right ((EphemeralValue key Nothing guard), False)
      Just _ -> Right ((EphemeralValue key Nothing guard), True)
    [Types.ChannelUpdateValue v] -> Right ((EphemeralValue key (Just v) guard), True)
    [Types.ChannelUpdateOverwrite v] -> Right ((EphemeralValue key (Just v) guard), True)
    _ ->
      if guard
        then Left
              ( GraphError
                  (InvalidUpdateError
                    ("At key '" <> key
                      <> "': EphemeralValue(guard=True) can receive only one value per step. Use guard=False if you want to store any one of multiple values."))
                )
          else Right
                ((EphemeralValue key (Just (updateValue (last updates))) guard), True)

  channelRead (EphemeralValue _ value _) = case value of
    Just v -> Right v
    Nothing -> Left EmptyChannel

  channelStored (EphemeralValue _ value _) = value

  channelRestore (EphemeralValue key _ guard) stored = EphemeralValue key stored guard
