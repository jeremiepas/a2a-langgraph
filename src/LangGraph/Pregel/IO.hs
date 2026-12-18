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
  , CommandWrite (..)
  , CommandWriteValue (..)
  , readChannelValue
  , readChannels
  , mapCommand
  , MappedInput (..)
  , mapInput
  , OutputTask (..)
  , mapOutputValues
  , mapOutputUpdates
  ) where

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Errors (LangGraphError (EmptyChannel, GraphError, ParentCommand))
import LangGraph.Pregel.Constants
  ( errorChannel
  , interruptChannel
  , nullTaskId
  , resumeChannel
  , returnChannel
  , rootChannel
  , startChannel
  , tasksChannel
  )
import LangGraph.Types
  ( Command (..)
  , CommandTarget (..)
  , Goto (..)
  , GraphError (InvalidUpdateError)
  , ResumeValue (..)
  , Send
  , Value
  )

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

-- | The value of a write produced by 'mapCommand': a pushed 'Send' for the
-- task channel, or a plain value for any other channel.
data CommandWriteValue
  = -- | A @Send@ packet written to the task channel.
    SendWrite (Send Value)
  | -- | A plain value written to a channel.
    PlainWrite Value
  deriving stock (Eq, Show)

-- | One write yielded by 'mapCommand': the task identifier, the channel and
-- the value.
data CommandWrite = CommandWrite
  { -- | The task the write is attributed to; always the null task identifier.
    commandWriteTask :: Text
  , -- | The channel the write goes to.
    commandWriteChannel :: Text
  , -- | The value of the write.
    commandWriteValue :: CommandWriteValue
  }
  deriving stock (Eq, Show)

-- | Map a 'Command' to channel writes, following @map_command@: each goto
-- node gives a @branch:to:<node>@ write and each @Send@ a write to the task
-- channel; the resume gives resume writes (one per identifier for a map); and
-- each pair of the update gives a write to its channel. All writes are under
-- the null task identifier. A command addressed to the parent graph is refused
-- with 'ParentCommand'.
mapCommand :: Command -> Either LangGraphError [CommandWrite]
mapCommand cmd = case commandGraph cmd of
  Just ParentGraph -> Left (ParentCommand cmd)
  _ -> Right (gotoWrites ++ resumeWrites ++ updateWrites)
  where
    write channel = CommandWrite nullTaskId channel
    gotoWrites = case commandGoto cmd of
      GotoNodes nodes ->
        [ write ("branch:to:" <> node) (PlainWrite (Aeson.String startChannel))
        | node <- nodes
        ]
      GotoSends sends -> [write tasksChannel (SendWrite s) | s <- sends]
    resumeWrites = case commandResume cmd of
      Nothing -> []
      Just (ResumeOne v) -> [write resumeChannel (PlainWrite v)]
      Just (ResumeById m) ->
        [ write resumeChannel (PlainWrite (Aeson.object [(Key.fromText i, v)]))
        | (i, v) <- Map.toList m
        ]
    updateWrites = case commandUpdate cmd of
      Nothing -> []
      Just (Aeson.Object o) ->
        [write (Key.toText k) (PlainWrite v) | (k, v) <- KeyMap.toList o]
      Just (Aeson.Array xs)
        | Just pairs <- traverse asPair (toList xs) ->
            [write k (PlainWrite v) | (k, v) <- pairs]
      Just v -> [write rootChannel (PlainWrite v)]
    asPair (Aeson.Array p) = case toList p of
      [Aeson.String k, v] -> Just (k, v)
      _ -> Nothing
    asPair _ = Nothing

-- | The result of 'mapInput': the channel writes of the input and the input
-- keys that name no input channel, which the caller reports with a warning.
data MappedInput = MappedInput
  { -- | The writes, as pairs of input channel and value.
    mappedWrites :: [(Text, Value)]
  , -- | The keys that were skipped because they name no input channel.
    mappedSkipped :: [Text]
  }
  deriving stock (Eq, Show)

-- | Map the input of a run to channel writes, following @map_input@. With one
-- input channel the whole chunk is written to it. With several input channels
-- the chunk must be a map: each key naming an input channel is written, and
-- any other key is skipped and listed in 'mappedSkipped'. A chunk that is not
-- a map is refused with an 'InvalidUpdateError'.
mapInput :: ChannelSelector -> Value -> Either LangGraphError MappedInput
mapInput (SelectOne channel) chunk = Right (MappedInput [(channel, chunk)] [])
mapInput (SelectMany channels) (Aeson.Object o) =
  Right
    MappedInput
      { mappedWrites = [(k, v) | (k, v) <- pairs, k `elem` channels]
      , mappedSkipped = [k | (k, _) <- pairs, k `notElem` channels]
      }
  where
    pairs = [(Key.toText k, v) | (k, v) <- KeyMap.toList o]
mapInput (SelectMany _) _ =
  Left (GraphError (InvalidUpdateError "Expected a map input for several input channels"))

-- | A task of a step as seen by the output mapping.
data OutputTask = OutputTask
  { -- | The name of the task's node.
    outputTaskName :: Text
  , -- | Whether the task carries the hidden tag.
    outputTaskHidden :: Bool
  , -- | Whether the result of the task came from the cache.
    outputTaskCached :: Bool
  , -- | The writes of the task, in order.
    outputTaskWrites :: [(Text, Value)]
  }
  deriving stock (Eq, Show)

-- | The channels an output selector names.
selectorNames :: ChannelSelector -> [Text]
selectorNames (SelectOne n) = [n]
selectorNames (SelectMany ns) = ns

-- | Produce the @values@ chunk of a step, following @map_output_values@. The
-- chunk is the read of the output channels, and is produced only when a
-- selected channel changed: @pending@ lists the writes of the step, and
-- 'Nothing' means every channel counts as changed (the input step).
mapOutputValues
  :: (Text -> Either LangGraphError Value)
  -> ChannelSelector
  -> Maybe [(Text, Value)]
  -> Either LangGraphError (Maybe ChannelValues)
mapOutputValues reader selector pending
  | changed = Just <$> readChannels reader selector True
  | otherwise = Right Nothing
  where
    names = selectorNames selector
    changed = maybe True (any ((`elem` names) . fst)) pending

-- | Produce the @updates@ chunks of a step, following @map_output_updates@:
-- one chunk per node name, in order of first appearance. A task with a
-- @return@ write is reported with that value; otherwise with its writes to the
-- output channels, @null@ when it has none (a control-only task), and a list of
-- @{"channel": value}@ entries when an output channel is written twice. A
-- hidden task, a task without writes and a task whose first write is an error
-- or an interrupt are left out. A cached task adds
-- @{"__metadata__": {"cached": true}}@ to its chunk.
mapOutputUpdates :: ChannelSelector -> [OutputTask] -> [Value]
mapOutputUpdates selector tasks = map chunk grouped
  where
    names = selectorNames selector
    kept =
      [ t
      | t <- tasks
      , not (outputTaskHidden t)
      , (first, _) : _ <- [outputTaskWrites t]
      , first `notElem` [errorChannel, interruptChannel]
      ]
    order = foldl (\acc n -> if n `elem` acc then acc else acc ++ [n]) [] (map outputTaskName kept)
    grouped = [(n, [t | t <- kept, outputTaskName t == n]) | n <- order]
    chunk (n, ts) =
      Aeson.object $
        (Key.fromText n Aeson..= taskValue ts)
          : [ "__metadata__" Aeson..= Aeson.object ["cached" Aeson..= True]
            | any outputTaskCached ts
            ]
    taskValue [t] = valueOf (outputTaskWrites t)
    taskValue ts = Aeson.toJSON (map (valueOf . outputTaskWrites) ts)
    valueOf ws = case lookup returnChannel ws of
      Just v -> v
      Nothing -> case [(c, v) | (c, v) <- ws, c `elem` names] of
        [] -> Aeson.Null
        sel -> shape sel
    shape sel = case selector of
      SelectOne _ -> case sel of
        [(_, v)] -> v
        _ -> Aeson.toJSON (map snd sel)
      SelectMany _
        | repeated sel -> Aeson.toJSON [Aeson.object [Key.fromText c Aeson..= v] | (c, v) <- sel]
        | otherwise -> Aeson.object [Key.fromText c Aeson..= v | (c, v) <- sel]
    repeated sel = let cs = map fst sel in length cs /= length (foldr (\c a -> if c `elem` a then a else c : a) [] cs)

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
