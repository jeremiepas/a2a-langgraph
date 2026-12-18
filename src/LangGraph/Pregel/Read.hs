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
-- | The on-demand read of one channel or a list of channels.
module LangGraph.Pregel.Read
  ( ReadFn
  , ChannelRead (..)
  , ReadNotConfigured (..)
  , channelRead
  , readChannel
  ) where

import Control.Exception (Exception (displayException), throwIO)
import Data.Aeson qualified as Aeson
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangGraph.Pregel.Node (NodeChannels (..), nodeChannelNames)
import LangGraph.Types (Value)

-- | The read function the loop configures: given the fresh flag and the names
-- of the channels, it returns the current value of each channel that has one.
-- With the fresh flag set it reads the values written in the current step
-- instead of the previous checkpoint.
type ReadFn = Bool -> [Text] -> IO (Map Text Value)

-- | An on-demand read: the channel or channels to select, the fresh flag and
-- an optional mapper applied to the read value.
data ChannelRead = ChannelRead
  { -- | One channel gives its value, a list gives a map of name to value.
    readSelect :: NodeChannels
  , -- | Read the values written in the current step, not the previous checkpoint.
    readFresh :: Bool
  , -- | The mapper applied to the read value.
    readMapper :: Maybe (Value -> Value)
  }

-- | The error raised when 'readChannel' is called without a read function.
data ReadNotConfigured = ReadNotConfigured
  deriving stock (Eq, Show)

-- | The message is the Python @RuntimeError@ text.
instance Exception ReadNotConfigured where
  displayException ReadNotConfigured = "Not configured with a read function"

-- | A read of the given channels, not fresh and with no mapper.
channelRead :: NodeChannels -> ChannelRead
channelRead select = ChannelRead {readSelect = select, readFresh = False, readMapper = Nothing}

-- | Read the selected channels through the read function. A single channel
-- gives its value (@null@ when it has none), a list gives a map of channel
-- name to value; the mapper then runs on that result. Without a read function
-- it throws 'ReadNotConfigured' rather than return an empty value.
readChannel :: Maybe ReadFn -> ChannelRead -> IO Value
readChannel Nothing _ = throwIO ReadNotConfigured
readChannel (Just readFn) cr = do
  values <- readFn (readFresh cr) (nodeChannelNames (readSelect cr))
  let result = case readSelect cr of
        NodeSingle name -> Map.findWithDefault Aeson.Null name values
        NodeMany _ -> Aeson.toJSON values
  pure (fromMaybe id (readMapper cr) result)
