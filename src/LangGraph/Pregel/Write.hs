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
-- | The write entries that turn the result of a node into channel writes.
module LangGraph.Pregel.Write
  ( WriteValue (..)
  , WriteMapper
  , WriteEntry (..)
  , SpreadMapper
  , SpreadEntry (..)
  , WriteItem (..)
  , WriteSpec (..)
  , writeEntry
  , spreadEntry
  , declaredChannels
  , assembleWrites
  ) where

import Data.Aeson qualified as Aeson
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import LangGraph.Types (Value)

-- | Where the value of a write entry comes from.
data WriteValue
  = -- | A fixed value, independent of the node result.
    WriteFixed Value
  | -- | The node result itself (the Python @PASSTHROUGH@).
    WritePassthrough
  deriving stock (Eq, Show)

-- | A mapper applied to the value of an entry before it is written. Returning
-- 'Nothing' is the skip marker: the entry writes nothing.
type WriteMapper = Value -> Maybe Value

-- | One write of a node: a target channel, the value to write, an optional
-- mapper and the @skip_none@ flag.
data WriteEntry = WriteEntry
  { -- | The channel written.
    writeChannel :: Text
  , -- | A fixed value or the node result.
    writeValue :: WriteValue
  , -- | The mapper applied to the value before it is written.
    writeMapper :: Maybe WriteMapper
  , -- | Write nothing when the (mapped) value is @null@.
    writeSkipNone :: Bool
  }

-- | A mapper of a spread entry: it expands the node result into several
-- @(channel, value)@ writes. Returning 'Nothing' writes nothing.
type SpreadMapper = Value -> Maybe [(Text, Value)]

-- | A spread entry (the Python @ChannelWriteTupleEntry@): one mapper that
-- expands the node result into several channel writes.
data SpreadEntry = SpreadEntry
  { -- | Expands the node result into ordered channel writes.
    spreadMapper :: SpreadMapper
  , -- | The channels the mapper may write, when declared up front (the Python
    -- @static@ declaration); 'Nothing' when they are only known at run time.
    spreadStatic :: Maybe [Text]
  }

-- | One item of a writer declaration: a single entry or a spread entry.
data WriteItem
  = -- | An entry giving at most one channel write.
    WriteSingle WriteEntry
  | -- | An entry giving any number of channel writes.
    WriteSpread SpreadEntry

-- | A writer declaration: the items of one node, in order.
newtype WriteSpec = WriteSpec [WriteItem]

-- | A spread entry with no static declaration.
spreadEntry :: SpreadMapper -> SpreadEntry
spreadEntry mapper = SpreadEntry {spreadMapper = mapper, spreadStatic = Nothing}

-- | The channels a writer declaration is known to write before it runs: the
-- channel of every single entry and the static declaration of every spread
-- entry that has one.
declaredChannels :: WriteSpec -> [Text]
declaredChannels (WriteSpec items) = concatMap channels items
  where
    channels (WriteSingle entry) = [writeChannel entry]
    channels (WriteSpread spread) = fromMaybe [] (spreadStatic spread)

-- | An entry writing the given value to a channel, with no mapper and without
-- @skip_none@.
writeEntry :: Text -> WriteValue -> WriteEntry
writeEntry channel value =
  WriteEntry
    { writeChannel = channel
    , writeValue = value
    , writeMapper = Nothing
    , writeSkipNone = False
    }

-- | Assemble the channel writes of a node from its result, in entry order. The
-- mapper runs first, then an entry writes nothing when the mapper returned the
-- skip marker, or when the value is @null@ and the entry asks to skip it. The
-- node result itself is not changed.
assembleWrites :: WriteSpec -> Value -> [(Text, Value)]
assembleWrites (WriteSpec items) result = concatMap assembleItem items
  where
    assembleItem (WriteSingle entry) = maybeToList (assemble entry)
    assembleItem (WriteSpread spread) = fromMaybe [] (spreadMapper spread result)
    assemble entry = do
      let raw = case writeValue entry of
            WriteFixed v -> v
            WritePassthrough -> result
      mapped <- maybe Just id (writeMapper entry) raw
      if writeSkipNone entry && mapped == Aeson.Null
        then Nothing
        else Just (writeChannel entry, mapped)
