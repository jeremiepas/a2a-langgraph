-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The last value channel.
--
-- 'LastValue' holds at most one value per step: an empty sequence leaves the
-- channel unchanged, one write stores that value, and more than one write in
-- the same step is an invalid update. It mirrors
-- @langgraph/channels/last_value.py@.
module LangGraph.Channels.LastValue (
    LastValue (..),
    newLastValue,
    LastValueAfterFinish (..),
    newLastValueAfterFinish
  ) where

import Data.Text (Text)
import LangGraph.Channels.Base
  ( Channel
  , ChannelStored
  , ChannelUpdate
  , ChannelValue
  , channelConsume
  , channelFinish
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

-- | A last value channel that is available only after 'finish'.
--
-- The channel stores the last value received, but a read fails until the
-- channel is finished and fails again once the value has been consumed. An
-- update stores the value and clears the finished flag. 'finish' sets the
-- finished flag and reports a change only when a value is present and the
-- channel is not already finished. 'consume' reports a change and clears both
-- the value and the flag only when the channel is finished. The stored form is
-- the pair of the value and the finished flag, or absent when there is no
-- value. It mirrors @langgraph/channels/last_value.py@, the
-- @LastValueAfterFinish@ channel.
data LastValueAfterFinish a
  = LastValueAfterFinish
    { -- | The key of the channel, named in the invalid update error.
      lastValueAfterFinishKey :: Text
    , -- | The value of the channel, or 'Nothing' when the channel is empty.
      lastValueAfterFinishValue :: Maybe a
    , -- | Whether the channel has been finished; the value is readable only
      --   after finish and until it is consumed.
      lastValueAfterFinishFinished :: Bool
    }
  deriving stock (Eq, Show)

-- | A fresh, empty last value after finish channel named by the key.
--
-- The channel is unavailable until it receives its first write and is
-- finished. The type of the value is inferred from the usage of the channel.
newLastValueAfterFinish :: Text -> LastValueAfterFinish a
newLastValueAfterFinish key = LastValueAfterFinish key Nothing False

-- | The 'Channel' instance of 'LastValueAfterFinish'.
instance SerdeType (a, Bool) => Channel (LastValueAfterFinish a) where
  type ChannelValue (LastValueAfterFinish a) = a
  type ChannelUpdate (LastValueAfterFinish a) = Types.ChannelUpdate a
  type ChannelStored (LastValueAfterFinish a) = (a, Bool)

  channelUpdate (LastValueAfterFinish key value _) updates = case updates of
    [] -> Right ((LastValueAfterFinish key value False), False)
    [Types.ChannelUpdateValue v] -> Right ((LastValueAfterFinish key (Just v) False), True)
    [Types.ChannelUpdateOverwrite v] -> Right ((LastValueAfterFinish key (Just v) False), True)
    _ -> Left
      ( GraphError
          (InvalidUpdateError
            (withTroubleshooting InvalidConcurrentGraphUpdate
              ("At key '" <> key
                <> "': Can receive only one value per step. Use an Annotated key to handle multiple values."))
          )
        )

  channelRead (LastValueAfterFinish _ value finished) = case (value, finished) of
    (Just v, True) -> Right v
    _ -> Left EmptyChannel

  channelStored (LastValueAfterFinish _ value finished) = case value of
    Nothing -> Nothing
    Just v -> Just (v, finished)

  channelRestore (LastValueAfterFinish key _ _) stored = case stored of
    Nothing -> LastValueAfterFinish key Nothing False
    Just (v, finished) -> LastValueAfterFinish key (Just v) finished

  channelConsume (LastValueAfterFinish key value finished) = case (value, finished) of
    (Just _, True) -> Right ((LastValueAfterFinish key Nothing False), True)
    _ -> Right ((LastValueAfterFinish key value finished), False)

  channelFinish (LastValueAfterFinish key value finished) = case (value, finished) of
    (Just _, False) -> Right ((LastValueAfterFinish key value True), True)
    _ -> Right ((LastValueAfterFinish key value finished), False)
