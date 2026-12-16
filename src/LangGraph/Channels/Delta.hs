-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The delta channel.
--
-- 'DeltaChannel' stores only a marker in checkpoints and rebuilds its value
-- by replaying writes through a caller-supplied reducer. It mirrors
-- @langgraph/channels/delta.py@.
module LangGraph.Channels.Delta (
    DeltaChannel (..),
    newDeltaChannel,
    newDeltaChannelWithFrequency,
    defaultDeltaFrequency
  ) where

-- | The default snapshot frequency of a delta channel.
--
-- A delta channel writes a snapshot blob every time it is updated this many
-- times, or every so many supersteps, whichever comes first.
defaultDeltaFrequency :: Int
defaultDeltaFrequency = 100

-- | A channel that stores only a marker in checkpoints and rebuilds its value
--   by replaying writes through a caller-supplied reducer.
--
-- The reducer receives the current value and the whole batch of one step's
-- writes in a single call. The stored form is always absent; a snapshot is
-- written by the checkpoint builder, not by the channel. A fresh channel is
-- unavailable until it is updated or restored from a stored form.
data DeltaChannel v
  = DeltaChannel
    { -- | The reducer that folds the writes of one step into the current
      --   value: the current value, then the whole batch of the step.
      deltaReducer :: v -> [v] -> v
    , -- | The empty value of the channel's value type, the value a channel
      --   starts from when it is restored from an absent stored form.
      deltaEmpty :: v
    , -- | The snapshot frequency: the number of updates after which the
      --   checkpoint builder writes a snapshot blob. Must be positive.
      deltaFrequency :: Int
    , -- | The value of the channel, or 'Nothing' when the channel is
      --   unavailable.
      deltaValue :: Maybe v
    }

-- | Two channels are equal when they share the same empty value, frequency and
--   value; the reducer is not compared because functions cannot be compared.
instance Eq v => Eq (DeltaChannel v) where
  left == right =
    deltaEmpty left == deltaEmpty right
      && deltaFrequency left == deltaFrequency right
      && deltaValue left == deltaValue right

-- | A channel is shown by its empty value, frequency and value, never by its
--   reducer.
instance Show v => Show (DeltaChannel v) where
  show channel =
    "DeltaChannel {deltaEmpty = "
      <> show (deltaEmpty channel)
      <> ", deltaFrequency = "
      <> show (deltaFrequency channel)
      <> ", deltaValue = "
      <> show (deltaValue channel)
      <> "}"

-- | A fresh delta channel with the given reducer and declared empty value, using
--   the default snapshot frequency.
--
-- The channel starts empty: it is unavailable until it receives its first
-- write or is restored from a stored form. The type of the value is inferred
-- from the usage of the channel.
newDeltaChannel :: (v -> [v] -> v) -> v -> DeltaChannel v
newDeltaChannel reducer empty =
  DeltaChannel reducer empty defaultDeltaFrequency Nothing

-- | A fresh delta channel with the given reducer, declared empty value and
--   snapshot frequency.
--
-- The snapshot frequency must be positive; a non-positive frequency is
-- reported as an error. The channel starts empty: it is unavailable until it
-- receives its first write or is restored from a stored form. The type of the
-- value is inferred from the usage of the channel.
newDeltaChannelWithFrequency
  :: (v -> [v] -> v)
     -> v
     -> Int
     -> Either String (DeltaChannel v)
newDeltaChannelWithFrequency reducer empty frequency =
  if frequency <= 0
    then Left ("snapshot_frequency must be a positive int, got " ++ show frequency)
    else Right (DeltaChannel reducer empty frequency Nothing)
