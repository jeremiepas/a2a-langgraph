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
  , sendValue
  , sendFromValue
  , assembleWrites
  , WriteSink
  , doWrite
  ) where

import Control.Exception (throwIO)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import LangGraph.Checkpoint.Serde.Types (tasksChannel)
import LangGraph.Graph.Branch (endNode)
import LangGraph.Types
  ( GraphError (InvalidUpdateError)
  , Send (..)
  , TimeoutPolicy (..)
  , Value
  )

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
  | -- | A 'Send' of the Python @Send@ write: it is written to the reserved task
    -- channel, so the loop schedules the target node once per send.
    WriteSend (Send Value)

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
    channels (WriteSend _) = [tasksChannel]

-- | The value written to the task channel for a send: an object with the target
-- @node@ and its @arg@, and the @timeout@ (run and idle seconds) only when the
-- send carries a timeout policy.
sendValue :: Send Value -> Value
sendValue send =
  Aeson.object $
    [ Key.fromText "node" Aeson..= sendNode send
    , Key.fromText "arg" Aeson..= sendArg send
    ]
      ++ [ Key.fromText "timeout"
             Aeson..= Aeson.object
               [ Key.fromText "run" Aeson..= fmap realToFrac' (timeoutPolicyRunTimeout policy)
               , Key.fromText "idle" Aeson..= fmap realToFrac' (timeoutPolicyIdleTimeout policy)
               ]
         | Just policy <- [sendTimeout send]
         ]
  where
    realToFrac' :: Real a => a -> Double
    realToFrac' = realToFrac

-- | The send a task-channel value stands for: the inverse of 'sendValue' for the target @node@
-- and its @arg@. The timeout policy is not read back, so the send has none; a value that is not
-- an object with a text @node@ gives 'Nothing'.
sendFromValue :: Value -> Maybe (Send Value)
sendFromValue (Aeson.Object o) = case KeyMap.lookup (Key.fromText "node") o of
  Just (Aeson.String node) -> Just (Send node (fromMaybe Aeson.Null (KeyMap.lookup (Key.fromText "arg") o)) Nothing)
  _ -> Nothing
sendFromValue _ = Nothing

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

-- | The write sink the loop configures: it receives the @(channel, value)@
-- writes of a node, in order.
type WriteSink = [(Text, Value)] -> IO ()

-- | Run the writers of a node over its result: assemble the writes and hand
-- them to the sink in one call, then return the node result unchanged, so a
-- node with no writer leaves the sink empty. A refused write (the reserved task
-- channel, or a send to @END@) throws the 'GraphError' and the sink is not called.
doWrite :: WriteSink -> WriteSpec -> Value -> IO Value
doWrite sink spec result = do
  writes <- either throwIO pure (assembleWrites spec result)
  if null writes then pure () else sink writes
  pure result

-- | Assemble the channel writes of a node from its result, in entry order. The
-- mapper runs first, then an entry writes nothing when the mapper returned the
-- skip marker, or when the value is @null@ and the entry asks to skip it. A
-- 'WriteSend' gives one write of the send to the task channel, so several sends
-- give several writes. A 'WriteSend' whose target is @END@ and a direct write
-- to the reserved task channel, from a single or a spread entry, are refused
-- with an 'InvalidUpdateError'. The node result itself is not changed.
assembleWrites :: WriteSpec -> Value -> Either GraphError [(Text, Value)]
assembleWrites (WriteSpec items) result = concat <$> traverse assembleItem items
  where
    -- Only 'WriteSend' may reach the task channel, and never for @END@.
    assembleItem (WriteSend send)
      | sendNode send == endNode = Left (InvalidUpdateError "Cannot send a packet to the END node")
      | otherwise = Right [(tasksChannel, sendValue send)]
    assembleItem (WriteSingle entry) = direct (maybeToList (assemble entry))
    assembleItem (WriteSpread spread) = direct (fromMaybe [] (spreadMapper spread result))
    direct writes
      | any ((== tasksChannel) . fst) writes = Left reservedError
      | otherwise = Right writes
    reservedError =
      InvalidUpdateError ("Cannot write to the reserved channel TASKS (" <> tasksChannel <> ")")
    assemble entry = do
      let raw = case writeValue entry of
            WriteFixed v -> v
            WritePassthrough -> result
      mapped <- fromMaybe Just (writeMapper entry) raw
      if writeSkipNone entry && mapped == Aeson.Null
        then Nothing
        else Just (writeChannel entry, mapped)
