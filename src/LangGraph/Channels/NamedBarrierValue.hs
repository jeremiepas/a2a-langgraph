-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The named barrier value channel.
--
-- 'NamedBarrierValue' waits for a set of named values before making the
-- channel available; 'NamedBarrierValueAfterFinish' makes it available only
-- after finish. It mirrors @langgraph/channels/named_barrier_value.py@.
module LangGraph.Channels.NamedBarrierValue (
    NamedBarrierValue (..),
    newNamedBarrierValue,
    NamedBarrierValueAfterFinish (..),
    newNamedBarrierValueAfterFinish
  ) where

import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text, pack)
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

-- | A channel that waits for a set of named values before making it available.
--
-- A fresh channel is empty and unavailable. An update records each value that
-- is one of the declared names; an update with a value that is not one of the
-- names is an invalid update that names the key, the value and the names. The
-- channel reads the unit value when every name has been seen. 'consume' clears
-- the seen names and reports a change only when every name was seen. The
-- stored form is the set of seen names, or absent when no name has been seen.
data NamedBarrierValue a
  = NamedBarrierValue
    { -- | The key of the channel, named in the invalid update error.
      namedBarrierValueKey :: Text
    , -- | The names of the values the channel waits for.
      namedBarrierValueNames :: Set a
    , -- | The names seen so far.
      namedBarrierValueSeen :: Set a
    }
  deriving stock (Eq, Show)

-- | A fresh, empty named barrier value channel named by the key, waiting for
--   the given names.
--
-- The channel is unavailable until every name has been seen. The type of the
-- names is inferred from the usage of the channel.
newNamedBarrierValue :: Text -> Set a -> NamedBarrierValue a
newNamedBarrierValue key names = NamedBarrierValue key names Set.empty

-- | Record the values of one step in the set of seen names.
--
-- Every value must be one of the declared names; an update with a value
-- outside the names is an invalid update that names the key, the value and the
-- names.
recordSeen
  :: (Show a, Ord a) => Text
     -> Set a
     -> Set a
     -> [Types.ChannelUpdate a]
     -> Either GraphError (Set a)
recordSeen key names seen updates = case updates of
  [] -> Right seen
  (Types.ChannelUpdateValue v:rest) | Set.member v names ->
    recordSeen key names (Set.insert v seen) rest
  (Types.ChannelUpdateValue v:_) -> Left (unknownValueError key v names)
  (Types.ChannelUpdateOverwrite v:_) -> Left (unknownValueError key v names)

-- | Whether every declared name has been seen.
allSeen :: Ord a => Set a -> Set a -> Bool
allSeen names seen = Set.null (Set.difference names seen)

-- | The invalid update error that rejects a value that is not one of the
--   names, naming the key, the value and the names.
unknownValueError :: Show a => Text -> a -> Set a -> GraphError
unknownValueError key value names =
  InvalidUpdateError
    (withTroubleshooting InvalidConcurrentGraphUpdate
      ("At key '" <> key
        <> "': The channel received an unknown value: " <> pack (show value)
        <> ". Only the following values are expected: " <> pack (show names)))

-- | The 'Channel' instance of 'NamedBarrierValue'.
instance (Show a, Ord a, SerdeType (Set a)) => Channel (NamedBarrierValue a) where
  type ChannelValue (NamedBarrierValue a) = ()
  type ChannelUpdate (NamedBarrierValue a) = Types.ChannelUpdate a
  type ChannelStored (NamedBarrierValue a) = Set a

  channelUpdate (NamedBarrierValue key names seen) updates =
    case recordSeen key names seen updates of
      Right newSeen -> Right ((NamedBarrierValue key names newSeen), newSeen /= seen)
      Left failure -> Left (GraphError failure)

  channelRead (NamedBarrierValue _ names seen) =
    if allSeen names seen then Right () else Left EmptyChannel

  channelStored (NamedBarrierValue _ _ seen) = if Set.null seen then Nothing else Just seen

  channelRestore (NamedBarrierValue key names _) stored = case stored of
    Nothing -> NamedBarrierValue key names Set.empty
    Just seen -> NamedBarrierValue key names seen

  channelConsume (NamedBarrierValue key names seen) =
    if allSeen names seen then
      Right ((NamedBarrierValue key names Set.empty), True)
    else
      Right ((NamedBarrierValue key names seen), False)

-- | A named barrier value channel that is available only after 'finish'.
--
-- The channel waits for every declared name to be seen, but a read fails until
-- the channel is finished, and fails again once the channel has been consumed.
-- 'finish' sets the finished flag and reports a change only when every name was
-- seen and the channel was not already finished. 'consume' reports a change and
-- clears both the names and the finished flag only when the channel is finished
-- and every name was seen. The stored form is the pair of the seen names and the
-- finished flag, or absent when no name has been seen.
data NamedBarrierValueAfterFinish a
  = NamedBarrierValueAfterFinish
    { -- | The key of the channel, named in the invalid update error.
      namedBarrierValueAfterFinishKey :: Text
    , -- | The names of the values the channel waits for.
      namedBarrierValueAfterFinishNames :: Set a
    , -- | The names seen so far.
      namedBarrierValueAfterFinishSeen :: Set a
    , -- | Whether the channel has been finished; the value is readable only
      --   after finish and until it is consumed.
      namedBarrierValueAfterFinishFinished :: Bool
    }
  deriving stock (Eq, Show)

-- | A fresh, empty named barrier value after finish channel named by the key,
--   waiting for the given names.
--
-- The channel is unavailable until every name has been seen and the channel is
-- finished. The type of the names is inferred from the usage of the channel.
newNamedBarrierValueAfterFinish :: Text -> Set a -> NamedBarrierValueAfterFinish a
newNamedBarrierValueAfterFinish key names =
  NamedBarrierValueAfterFinish key names Set.empty False

-- | The 'Channel' instance of 'NamedBarrierValueAfterFinish'.
instance (Show a, Ord a, SerdeType (Set a, Bool)) => Channel (NamedBarrierValueAfterFinish a) where
  type ChannelValue (NamedBarrierValueAfterFinish a) = ()
  type ChannelUpdate (NamedBarrierValueAfterFinish a) = Types.ChannelUpdate a
  type ChannelStored (NamedBarrierValueAfterFinish a) = (Set a, Bool)

  channelUpdate (NamedBarrierValueAfterFinish key names seen finished) updates =
    case recordSeen key names seen updates of
      Right newSeen ->
        Right
          ((NamedBarrierValueAfterFinish key names newSeen finished), newSeen /= seen)
      Left failure -> Left (GraphError failure)

  channelRead (NamedBarrierValueAfterFinish _ names seen finished) =
    if finished && allSeen names seen then Right () else Left EmptyChannel

  channelStored (NamedBarrierValueAfterFinish _ _ seen finished) =
    if Set.null seen then Nothing else Just (seen, finished)

  channelRestore (NamedBarrierValueAfterFinish key names _ _) stored = case stored of
    Nothing -> NamedBarrierValueAfterFinish key names Set.empty False
    Just (seen, finished) -> NamedBarrierValueAfterFinish key names seen finished

  channelConsume (NamedBarrierValueAfterFinish key names seen finished) =
    if finished && allSeen names seen then
      Right ((NamedBarrierValueAfterFinish key names Set.empty False), True)
    else
      Right ((NamedBarrierValueAfterFinish key names seen finished), False)

  channelFinish (NamedBarrierValueAfterFinish key names seen finished) =
    if not finished && allSeen names seen then
      Right ((NamedBarrierValueAfterFinish key names seen True), True)
    else
      Right ((NamedBarrierValueAfterFinish key names seen finished), False)
