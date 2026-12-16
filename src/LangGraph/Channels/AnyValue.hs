-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The any value channel.
--
-- 'AnyValue' stores the last value received, assuming that all values of one
-- step are equal. It mirrors @langgraph/channels/any_value.py@.
module LangGraph.Channels.AnyValue (
    AnyValue (..),
    newAnyValue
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
import LangGraph.Errors (LangGraphError (EmptyChannel))
import qualified LangGraph.Types as Types

-- | A channel that holds the last value received, assuming that all values of
--   one step are equal.
--
-- A fresh channel is empty and unavailable. An update stores the last value of
-- the sequence, without a guard on the number of writes; an empty update
-- clears the stored value and reports a change. The stored form is the value,
-- or absent when the channel is empty.
data AnyValue a
  = AnyValue
    { -- | The key of the channel.
      anyValueKey :: Text
    , -- | The value of the channel, or 'Nothing' when the channel is empty.
      anyValueValue :: Maybe a
    }
  deriving stock (Eq, Show)

-- | A fresh, empty any value channel named by the key.
--
-- The channel is unavailable until it receives its first write. The type of
-- the value is inferred from the usage of the channel.
newAnyValue :: Text -> AnyValue a
newAnyValue key = AnyValue key Nothing

-- | The value of a channel update, unwrapped from its value or overwrite form.
updateValue :: Types.ChannelUpdate a -> a
updateValue (Types.ChannelUpdateValue v) = v
updateValue (Types.ChannelUpdateOverwrite v) = v

-- | The 'Channel' instance of 'AnyValue'.
instance SerdeType a => Channel (AnyValue a) where
  type ChannelValue (AnyValue a) = a
  type ChannelUpdate (AnyValue a) = Types.ChannelUpdate a
  type ChannelStored (AnyValue a) = a

  channelUpdate (AnyValue key value) updates = case updates of
    [] -> case value of
      Nothing -> Right ((AnyValue key Nothing), False)
      Just _ -> Right ((AnyValue key Nothing), True)
    [Types.ChannelUpdateValue v] -> Right ((AnyValue key (Just v)), True)
    [Types.ChannelUpdateOverwrite v] -> Right ((AnyValue key (Just v)), True)
    _ -> Right ((AnyValue key (Just (updateValue (last updates)))), True)

  channelRead (AnyValue _ value) = case value of
    Just v -> Right v
    Nothing -> Left EmptyChannel

  channelStored (AnyValue _ value) = value

  channelRestore (AnyValue key _) stored = AnyValue key stored
