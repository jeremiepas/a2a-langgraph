-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}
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

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Set as Set
import LangGraph.Channels.Base
  ( Channel
  , ChannelStored
  , ChannelUpdate
  , ChannelValue
  , channelCopy
  , channelRead
  , channelReplay
  , channelRestore
  , channelStored
  , channelUpdate
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (..)
  , TypeTag (..)
  , decodeFields
  , encodeField
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types (DeltaSnapshot (..))
import LangGraph.Errors
  ( ErrorCode (InvalidConcurrentGraphUpdate)
  , GraphError (InvalidUpdateError)
  , LangGraphError (EmptyChannel, GraphError)
  , withTroubleshooting
  )
import qualified LangGraph.Types as Types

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

-- | The stored form of a delta channel: a plain value, as written by an older
--   version of the channel, or a snapshot blob.
--
-- The stored form is not written by the channel; the checkpoint builder writes
-- the snapshot blobs. The plain value and the snapshot blob are written with a
-- kind discriminator under the delta snapshot tag, so the stored form reads
-- back as the same kind it was written as.
instance SerdeType v => SerdeType (Either v (DeltaSnapshot v)) where
  serdeTag _ = TypeTag "LangGraph.Checkpoint.Serde.Types.DeltaSnapshot"
  serdeTags _ =
    Set.insert
      (TypeTag "LangGraph.Checkpoint.Serde.Types.DeltaSnapshot")
      (Set.union (serdeTags (Proxy @v)) (serdeTags (Proxy @(DeltaSnapshot v))))
  serdeEncode (Left value) =
    encodeField (serdeEncode ("value" :: Text)) <> encodeField (serdeEncode value)
  serdeEncode (Right (DeltaSnapshot value)) =
    encodeField (serdeEncode ("snapshot" :: Text)) <> encodeField (serdeEncode value)
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [kindBytes, payloadBytes] -> do
        kind <- serdeDecode kindBytes :: Either Text Text
        case kind of
          "value" -> Left <$> (serdeDecode payloadBytes :: Either Text v)
          "snapshot" -> Right <$> (serdeDecode payloadBytes :: Either Text (DeltaSnapshot v))
          _ -> Left "delta channel stored form must be a value or a snapshot"
      _ -> Left "delta channel stored form must contain exactly two fields"

-- | The 'Channel' instance of 'DeltaChannel'.
instance SerdeType v => Channel (DeltaChannel v) where
  type ChannelValue (DeltaChannel v) = v
  type ChannelUpdate (DeltaChannel v) = Types.ChannelUpdate v
  type ChannelStored (DeltaChannel v) = Either v (DeltaSnapshot v)

  channelUpdate (DeltaChannel reducer empty frequency value) updates =
    case updates of
      [] -> Right ((DeltaChannel reducer empty frequency value), False)
      _ -> case foldDeltaUpdates reducer empty value updates of
        Right next ->
          Right
            ( (DeltaChannel reducer empty frequency (Just next))
            , True
            )
        Left failure -> Left (GraphError failure)

  channelRead (DeltaChannel _ _ _ value) = case value of
    Just v -> Right v
    Nothing -> Left EmptyChannel

  channelStored _ = Nothing

  channelRestore (DeltaChannel reducer empty frequency _) stored =
    case stored of
      Nothing -> DeltaChannel reducer empty frequency (Just empty)
      Just (Left value) -> DeltaChannel reducer empty frequency (Just value)
      Just (Right (DeltaSnapshot value)) ->
        DeltaChannel reducer empty frequency (Just value)

  channelCopy (DeltaChannel reducer empty frequency value) =
    DeltaChannel reducer empty frequency value

  channelReplay (DeltaChannel reducer empty frequency value) updates =
    case updates of
      [] -> Right (DeltaChannel reducer empty frequency value)
      _ ->
        let (base, rest) = replayBase value updates
            next = case base of
              Just b -> if null rest then b else reducer b rest
              Nothing -> if null rest then empty else reducer empty rest
        in Right (DeltaChannel reducer empty frequency (Just next))

-- | Fold the updates of one step into the current value of the channel, with
--   the overwrite rules, reporting an invalid update as an error.
--
-- The reducer receives the current value and the whole batch of the step in a
-- single call; an overwrite replaces the value, the writes before it are
-- dropped and the writes after it are ignored; two overwrites in one step are
-- an invalid update.
foldDeltaUpdates
  :: (v -> [v] -> v)
  -> v
  -> Maybe v
  -> [Types.ChannelUpdate v]
  -> Either GraphError v
foldDeltaUpdates reducer empty value updates =
  case overwriteOf updates of
    Left failure -> Left failure
    Right overwrite ->
      case overwrite of
        Just v -> Right v
        Nothing ->
          Right
            (reducer (case value of
              Just current -> current
              Nothing -> empty)
              [v | Types.ChannelUpdateValue v <- updates])

-- | The value of the overwrite of a step, or the invalid update error when the
--   step carries two overwrites.
overwriteOf :: [Types.ChannelUpdate v] -> Either GraphError (Maybe v)
overwriteOf updates =
  case [v | Types.ChannelUpdateOverwrite v <- updates] of
    [] -> Right Nothing
    [v] -> Right (Just v)
    _ ->
      Left
        (InvalidUpdateError
          (withTroubleshooting InvalidConcurrentGraphUpdate
            "Can receive only one Overwrite value per super-step."))

-- | The base value and the writes after the last overwrite of a replay: the
--   base starts from the channel value and every overwrite replaces it, and
--   only the writes after the last overwrite are reduced.
replayBase :: Maybe v -> [Types.ChannelUpdate v] -> (Maybe v, [v])
replayBase value updates = go value [] updates
  where
    go base acc [] = (base, reverse acc)
    go base acc (Types.ChannelUpdateValue v:rest) = go base (v:acc) rest
    go _ _ (Types.ChannelUpdateOverwrite v:rest) = go (Just v) [] rest
