-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | The mapping of graph input to channel writes and of step writes to output chunks.
module LangGraph.Pregel.IO
  ( ChannelSelector (..)
  , ChannelValues (..)
  , OutputSource (..)
  , readChannelValue
  , readChannels
  ) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Errors (LangGraphError (EmptyChannel))
import LangGraph.Types (Value)

-- | Which channels to read: one channel by name, or several channels.
data ChannelSelector
  = -- | One channel; the read gives its value.
    SelectOne Text
  | -- | Several channels; the read gives a map of name to value.
    SelectMany [Text]
  deriving stock (Eq, Show)

-- | The result of 'readChannels': one optional value or a map of values.
data ChannelValues
  = -- | The value of a single channel, 'Nothing' when it is empty.
    SingleValue (Maybe Value)
  | -- | The values of the non-empty selected channels, by name.
    ManyValues (Map Text Value)
  deriving stock (Eq, Show)

-- | Where the output of a run is read from: the channels after the step, or
-- the writes of the step's tasks.
data OutputSource
  = -- | Read the channels selected by the selector.
    OutputFromChannels ChannelSelector
  | -- | Read the writes of the tasks to the selected channels.
    OutputFromWrites ChannelSelector
  deriving stock (Eq, Show)

-- | Read one channel through a reader that gives the channel's value or a
-- failure. An empty channel gives 'Nothing'; any other failure is returned.
readChannelValue
  :: (Text -> Either LangGraphError Value)
  -> Text
  -> Either LangGraphError (Maybe Value)
readChannelValue reader name = case reader name of
  Right v -> Right (Just v)
  Left EmptyChannel -> Right Nothing
  Left e -> Left e

-- | Read the selected channels. A single channel gives its value, 'Nothing'
-- when empty. Several channels give a map; with @skipEmpty@ true an empty
-- channel is left out of the map, with @skipEmpty@ false it raises
-- 'EmptyChannel' as a 'Left'.
readChannels
  :: (Text -> Either LangGraphError Value)
  -> ChannelSelector
  -> Bool
  -> Either LangGraphError ChannelValues
readChannels reader (SelectOne name) _ = SingleValue <$> readChannelValue reader name
readChannels reader (SelectMany names) skipEmpty = ManyValues . Map.fromList <$> go names
  where
    go [] = Right []
    go (n : ns) = do
      mv <- readChannelValue reader n
      rest <- go ns
      case mv of
        Just v -> Right ((n, v) : rest)
        Nothing
          | skipEmpty -> Right rest
          | otherwise -> Left EmptyChannel
