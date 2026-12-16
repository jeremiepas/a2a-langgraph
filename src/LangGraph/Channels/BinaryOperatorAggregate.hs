-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}

-- | The binary operator aggregate channel.
--
-- 'BinaryOperatorAggregate' folds each new value into the current value with
-- a caller-supplied operator, with the overwrite rules of the Python source.
-- It mirrors @langgraph/channels/binop.py@.
module LangGraph.Channels.BinaryOperatorAggregate (
    BinaryOperatorAggregate (..),
    newBinaryOperatorAggregate
  ) where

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

-- | A channel that folds the values of each step with a binary operator.
--
-- A fresh channel starts from the declared empty value, or is unavailable
-- when the type has no empty value. An update folds every plain write into
-- the current value with the operator, and the first write of a channel
-- without an empty value becomes the value instead of being folded. An
-- overwrite replaces the accumulated value, the writes before it are dropped
-- and the writes after it are ignored; two overwrites in one step are an
-- invalid update. An empty update sequence leaves the channel unchanged and
-- reports no change; a non-empty step reports a change. The stored form is
-- the value, or absent when the channel is unavailable.
data BinaryOperatorAggregate a
  = BinaryOperatorAggregate
    { -- | The operator that folds the values of a step into the current value.
      binaryOperatorAggregateOperator :: a -> a -> a
    , -- | The empty value the channel starts from, or 'Nothing' when the
      --   type has no empty value.
      binaryOperatorAggregateEmpty :: Maybe a
    , -- | The value of the channel, or 'Nothing' when the channel is
      --   unavailable.
      binaryOperatorAggregateValue :: Maybe a
    }

-- | Two channels are equal when they share the same empty value and value;
--   the operator is not compared because functions cannot be compared.
instance Eq a => Eq (BinaryOperatorAggregate a) where
  left == right =
    binaryOperatorAggregateEmpty left == binaryOperatorAggregateEmpty right
      && binaryOperatorAggregateValue left == binaryOperatorAggregateValue right

-- | A channel is shown by its empty value and value, never by its operator.
instance Show a => Show (BinaryOperatorAggregate a) where
  show channel =
    "BinaryOperatorAggregate {binaryOperatorAggregateEmpty = "
      <> show (binaryOperatorAggregateEmpty channel)
      <> ", binaryOperatorAggregateValue = "
      <> show (binaryOperatorAggregateValue channel)
      <> "}"

-- | A fresh binary operator aggregate channel with the given operator and the
--   declared empty value of its values.
--
-- The channel starts from the declared empty value, or is unavailable when
-- the type has no empty value. The type of the value is inferred from the
-- usage of the channel.
newBinaryOperatorAggregate :: (a -> a -> a) -> Maybe a -> BinaryOperatorAggregate a
newBinaryOperatorAggregate operator empty =
  BinaryOperatorAggregate operator empty (case empty of
    Just value -> Just value
    Nothing -> Nothing)

-- | The 'Channel' instance of 'BinaryOperatorAggregate'.
instance SerdeType a => Channel (BinaryOperatorAggregate a) where
  type ChannelValue (BinaryOperatorAggregate a) = a
  type ChannelUpdate (BinaryOperatorAggregate a) = Types.ChannelUpdate a
  type ChannelStored (BinaryOperatorAggregate a) = a

  channelUpdate (BinaryOperatorAggregate operator empty value) updates =
    case updates of
      [] -> Right ((BinaryOperatorAggregate operator empty value), False)
      _ -> case foldUpdates operator value updates False of
        Right next ->
          Right
            ( (BinaryOperatorAggregate operator empty next)
            , True
            )
        Left failure -> Left (GraphError failure)

  channelRead (BinaryOperatorAggregate _ _ value) = case value of
    Just v -> Right v
    Nothing -> Left EmptyChannel

  channelStored (BinaryOperatorAggregate _ _ value) = value

  channelRestore (BinaryOperatorAggregate operator empty _) stored =
    case stored of
      Just value -> BinaryOperatorAggregate operator empty (Just value)
      Nothing -> BinaryOperatorAggregate operator empty empty

-- | Fold the updates of one step into the current value of the channel, with
--   the overwrite rules, reporting an invalid update as an error.
--
-- A plain write is folded into the current value with the operator, or becomes
-- the value when the channel has none yet; an overwrite replaces the value,
-- the writes before it are dropped and the writes after it are ignored; two
-- overwrites in one step are an invalid update.
foldUpdates
  :: (a -> a -> a)
  -> Maybe a
  -> [Types.ChannelUpdate a]
  -> Bool
  -> Either GraphError (Maybe a)
foldUpdates operator current updates seenOverwrite =
  case updates of
    [] -> Right current
    (Types.ChannelUpdateValue v:rest)
      | seenOverwrite -> foldUpdates operator current rest True
      | otherwise ->
          foldUpdates operator (case current of
            Nothing -> Just v
            Just value -> Just (operator value v)) rest False
    (Types.ChannelUpdateOverwrite v:rest)
      | seenOverwrite ->
          Left
            (InvalidUpdateError
              (withTroubleshooting InvalidConcurrentGraphUpdate
                "Can receive only one Overwrite value per super-step."))
      | otherwise -> foldUpdates operator (Just v) rest True
