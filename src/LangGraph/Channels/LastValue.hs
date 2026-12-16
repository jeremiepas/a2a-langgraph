-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}

-- | The last value channel.
--
-- 'LastValue' holds at most one value per step: an empty sequence leaves the
-- channel unchanged, one write stores that value, and more than one write in
-- the same step is an invalid update. It mirrors
-- @langgraph/channels/last_value.py@.
module LangGraph.Channels.LastValue (
    LastValue (..),
    newLastValue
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
  ( ErrorCode (InvalidConcurrentGraphUpdate)
  , GraphError (InvalidUpdateError)
  , LangGraphError (EmptyChannel, GraphError)
  , withTroubleshooting
  )
import qualified LangGraph.Types as Types

-- | A channel that holds the last value received, with at most one value per step.
--
-- A fresh channel is empty and unavailable. An update with one write stores the
-- value; an update with more than one write is an invalid update. The stored
-- form is the value, or absent when the channel is empty.
data LastValue a
  = LastValue
    { -- | The key of the channel, named in the invalid update error.
      lastValueKey :: Text
    , -- | The value of the channel, or 'Nothing' when the channel is empty.
      lastValueValue :: Maybe a
    }
  deriving stock (Eq, Show)

-- | A fresh, empty last value channel named by the key.
--
-- The channel is unavailable until it receives its first write. The type of the
-- value is inferred from the usage of the channel.
newLastValue :: Text -> LastValue a
newLastValue key = LastValue key Nothing

-- | The 'Channel' instance of 'LastValue'.
instance SerdeType a => Channel (LastValue a) where
  type ChannelValue (LastValue a) = a
  type ChannelUpdate (LastValue a) = Types.ChannelUpdate a
  type ChannelStored (LastValue a) = a

  channelUpdate (LastValue key value) updates = case updates of
    [] -> Right ((LastValue key value), False)
    [Types.ChannelUpdateValue v] -> Right ((LastValue key (Just v)), True)
    [Types.ChannelUpdateOverwrite v] -> Right ((LastValue key (Just v)), True)
    _ -> Left
      ( GraphError
          (InvalidUpdateError
            (withTroubleshooting InvalidConcurrentGraphUpdate
              ("At key '" <> key
                <> "': Can receive only one value per step. Use an Annotated key to handle multiple values."))
          )
        )

  channelRead (LastValue _ value) = case value of
    Just v -> Right v
    Nothing -> Left EmptyChannel

  channelStored (LastValue _ value) = value

  channelRestore (LastValue key _) stored = LastValue key stored
