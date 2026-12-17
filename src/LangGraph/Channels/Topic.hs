-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}

-- | The topic channel.
--
-- 'Topic' collects the values of a step: an update is a sequence of writes,
-- each write a list of values, and the channel concatenates the writes,
-- flattening one level. A non-accumulating topic keeps only the values of the
-- last step and clears on an empty update; an accumulating topic appends the
-- values of every step. It mirrors @langgraph/channels/topic.py@.
module LangGraph.Channels.Topic (
    Topic (..),
    newTopic,
    newTopicAccumulate
  ) where

import LangGraph.Channels.Base
  ( Channel
  , ChannelStored
  , ChannelUpdate
  , ChannelValue
  , channelRead
  , channelReplay
  , channelRestore
  , channelStored
  , channelUpdate
  )
import LangGraph.Checkpoint.Serde.Base (SerdeType)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Errors (LangGraphError (EmptyChannel))

-- | A channel that collects the values of a step, flattening one level.
--
-- A fresh channel is empty and unavailable. An update is a sequence of writes,
-- each write a list of values, and the channel concatenates the writes. A
-- non-accumulating topic keeps only the values of the last step and clears on
-- an empty update; an accumulating topic appends the values of every step. The
-- stored form is the list of values, or absent when the channel is empty.
data Topic a
  = Topic
    { -- | Whether the channel accumulates the values of each step.
      topicAccumulate :: Bool
    , -- | The values of the channel, or empty when the channel is empty.
      topicValues :: [a]
    }
  deriving stock (Eq, Show)

-- | A fresh, empty topic channel that does not accumulate values across steps.
--
-- The channel is unavailable until it receives its first write. The type of
-- the value is inferred from the usage of the channel.
newTopic :: Topic a
newTopic = Topic False []

-- | A fresh, empty topic channel that accumulates values across steps.
--
-- The channel is unavailable until it receives its first write. The type of
-- the value is inferred from the usage of the channel.
newTopicAccumulate :: Topic a
newTopicAccumulate = Topic True []

-- | The 'Channel' instance of 'Topic'.
instance SerdeType a => Channel (Topic a) where
  type ChannelValue (Topic a) = [a]
  type ChannelUpdate (Topic a) = [a]
  type ChannelStored (Topic a) = [a]

  channelUpdate (Topic accumulate values) updates =
    let flat = concat updates
        nextValues = if accumulate then values ++ flat else flat
        changed = not (null flat) || (not accumulate && not (null values))
    in Right ((Topic accumulate nextValues), changed)

  channelRead (Topic _ values) = case values of
    [] -> Left EmptyChannel
    v  -> Right v
  channelReplay = \ (Topic accumulate values) updates ->
    if null updates
      then Right (Topic accumulate values)
      else
        let flat = concat updates
            combined = if accumulate then values ++ flat else flat
        in Right (Topic accumulate combined)

  channelStored (Topic _ values) = case values of
    [] -> Nothing
    v  -> Just v

  channelRestore (Topic accumulate _) stored = case stored of
    Nothing -> Topic accumulate []
    Just v  -> Topic accumulate v
