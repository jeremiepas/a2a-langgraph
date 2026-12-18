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
-- | The validation of a graph and of a set of keys before a run.
module LangGraph.Pregel.Validate
  ( ValidationError (..)
  , validationMessage
  , InputChannels (..)
  , InterruptNodes (..)
  , NodeDeclaration (..)
  , GraphDeclaration (..)
  , emptyGraphDeclaration
  , reservedNames
  , validateGraph
  , Keys (..)
  , validateKeys
  ) where

import Control.Exception (Exception (displayException))
import Control.Monad (when)
import Data.List (nub, sort)
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Serde.Types (errorChannel, interruptChannel, resumeChannel)
import LangGraph.Graph.Branch (startNode)

-- | The reason a graph is refused before a run.
data ValidationError
  = -- | A channel carries a reserved name.
    ReservedChannelName Text
  | -- | A managed value carries a reserved name.
    ReservedManagedName Text
  | -- | A node carries a reserved name.
    ReservedNodeName Text
  | -- | A node reads a channel that is neither a channel nor a managed value:
    -- the node, the channel and the sorted known channels.
    UnknownNodeRead Text Text Text
  | -- | A node is triggered by a channel that does not exist: the channel and
    -- the sorted known channels.
    UnknownSubscribedChannel Text Text
  | -- | The single input channel does not exist: the channel and the sorted
    -- known channels.
    UnknownInputChannel Text Text
  | -- | The single input channel is not subscribed to by any node.
    UnsubscribedInputChannel Text
  | -- | One channel of an input channel list does not exist: the channel and
    -- the sorted known channels.
    UnknownInputListChannel Text Text
  | -- | No channel of the input channel list is subscribed to by a node.
    NoInputChannelSubscribed [Text]
  | -- | An output or stream channel does not exist: the channel and the
    -- sorted known channels.
    UnknownOutputChannel Text Text
  | -- | An @interrupt_before@ or @interrupt_after@ name is not a node.
    UnknownInterruptNode Text
  | -- | A key does not name a channel.
    UnknownKey Text
  deriving stock (Eq, Show)

instance Exception ValidationError where
  displayException = Text.unpack . validationMessage

-- | The message of a validation error, as the Python @ValueError@ words it.
validationMessage :: ValidationError -> Text
validationMessage (ReservedChannelName name) = "Channel name '" <> name <> "' is reserved"
validationMessage (ReservedManagedName name) = "Managed name '" <> name <> "' is reserved"
validationMessage (ReservedNodeName name) = "Node name '" <> name <> "' is reserved"
validationMessage (UnknownNodeRead node chan known) =
  "Node " <> node <> " reads channel '" <> chan <> "' not in known channels: '" <> known <> "'"
validationMessage (UnknownSubscribedChannel chan known) =
  "Subscribed channel '" <> chan <> "' not in known channels: '" <> known <> "'"
validationMessage (UnknownInputChannel chan known) =
  "Input channel '" <> chan <> "' not in known channels: '" <> known <> "'"
validationMessage (UnsubscribedInputChannel chan) =
  "Input channel " <> chan <> " is not subscribed to by any node"
validationMessage (UnknownInputListChannel chan known) =
  "Input channel '" <> chan <> "' not in '" <> known <> "'"
validationMessage (NoInputChannelSubscribed chans) =
  "None of the input channels " <> pyList chans <> " are subscribed to by any node"
validationMessage (UnknownOutputChannel chan known) =
  "Output channel '" <> chan <> "' not in known channels: '" <> known <> "'"
validationMessage (UnknownInterruptNode name) = "Node " <> name <> " not in nodes"
validationMessage (UnknownKey key) = "Key " <> key <> " not in channels"

-- | The keys to validate: a single key or a list of keys.
data Keys
  = -- | One key.
    SingleKey Text
  | -- | A list of keys.
    ManyKeys [Text]
  deriving stock (Eq, Show)

-- | Check that every key names a channel; absent keys ('Nothing') are
-- accepted. The first unknown key is returned.
validateKeys :: [Text] -> Maybe Keys -> Either ValidationError ()
validateKeys _ Nothing = Right ()
validateKeys channels (Just keys) =
  case filter (`notElem` channels) (keyList keys) of
    key : _ -> Left (UnknownKey key)
    [] -> Right ()
  where
    keyList (SingleKey key) = [key]
    keyList (ManyKeys ks) = ks

-- | The nodes to interrupt before or after: every node (the wildcard @*@) or
-- a list of named nodes.
data InterruptNodes
  = -- | The wildcard @*@: every node.
    AllNodes
  | -- | The named nodes, each of which must be a node of the graph.
    SomeNodes [Text]
  deriving stock (Eq, Show)

-- | The input channels of a graph: a single channel or a list of channels.
data InputChannels
  = -- | One input channel.
    SingleInput Text
  | -- | A list of input channels.
    ManyInputs [Text]
  deriving stock (Eq, Show)

-- | The channels a node reads and the channels that trigger it.
data NodeDeclaration = NodeDeclaration
  { nodeDeclName :: Text
  -- ^ The node name.
  , nodeDeclReads :: [Text]
  -- ^ The channels the node reads.
  , nodeDeclTriggers :: [Text]
  -- ^ The channels that trigger the node.
  }
  deriving stock (Eq, Show)

-- | The names a graph declares: its channels, its managed values and its nodes.
data GraphDeclaration = GraphDeclaration
  { declaredChannels :: [Text]
  -- ^ The channel names.
  , declaredManaged :: [Text]
  -- ^ The managed value names.
  , declaredNodes :: [Text]
  -- ^ The node names.
  , declaredNodeChannels :: [NodeDeclaration]
  -- ^ The reads and triggers of the nodes.
  , declaredInput :: Maybe InputChannels
  -- ^ The input channels; 'Nothing' skips the input check.
  , declaredOutput :: [Text]
  -- ^ The output channels.
  , declaredStream :: [Text]
  -- ^ The stream channels.
  , declaredInterruptBefore :: InterruptNodes
  -- ^ The nodes to interrupt before.
  , declaredInterruptAfter :: InterruptNodes
  -- ^ The nodes to interrupt after.
  }
  deriving stock (Eq, Show)

-- | A declaration with no channel, no managed value, no node, no input, no
-- output, no stream channel and no interrupt node.
emptyGraphDeclaration :: GraphDeclaration
emptyGraphDeclaration =
  GraphDeclaration [] [] [] [] Nothing [] [] (SomeNodes []) (SomeNodes [])

-- | The names no channel, managed value or node may carry: the Python
-- @RESERVED@ set of @_internal/_constants.py@, plus @__start__@.
--
-- @__start__@ is not in the Python set (Python refuses it as a node name when
-- the node is added to a @StateGraph@); it is added here so a graph validated
-- without that builder still refuses it. The set is meant to move to the
-- constants module of the Pregel loop, from which this module will then take
-- it; the members stay the same.
reservedNames :: [Text]
reservedNames =
  [ -- The hidden tag.
    "langsmith:hidden"
  , -- The reserved write keys.
    "__input__"
  , interruptChannel
  , resumeChannel
  , errorChannel
  , "__error_source_node__"
  , "__no_writes__"
  , "__snapshot_bumps__"
  , -- The reserved configurable keys.
    "__pregel_send"
  , "__pregel_read"
  , "__pregel_checkpointer"
  , "__pregel_stream"
  , "checkpoint_map"
  , "__pregel_resuming"
  , "__pregel_replay_state"
  , "__pregel_task_id"
  , "checkpoint_id"
  , "checkpoint_ns"
  , "__pregel_timed_attempt_observer"
  , "__pregel_resume_map"
  , "__pregel_strict_resume"
  , "__pregel_stream_messages_v2"
  , -- The other constants.
    "__pregel_push"
  , "__pregel_pull"
  , "|"
  , ":"
  , "configurable"
  , -- Not in the Python set; see above.
    startNode
  ]

-- | Check a graph declaration before a run, in the order of the Python
-- @validate_graph@, and return the first error:
--
-- 1. every channel name, then every managed value name, against
--    'reservedNames';
-- 2. node by node, in declaration order: the node name against
--    'reservedNames', then each channel the node reads, which must be a
--    channel or a managed value;
-- 3. every channel that triggers a node, which must be a channel
--    (@Subscribed channel ... not in known channels@);
-- 4. the input channels: a single input channel must be a channel and must
--    trigger a node; every channel of an input list must be a channel and at
--    least one of them must trigger a node;
-- 5. the output channels, then the stream channels, which must be channels;
-- 6. the nodes to interrupt after, then before, which must be nodes unless the
--    wildcard @*@ is given.
--
-- The nodes are those of 'declaredNodes', followed by any node that only
-- appears in 'declaredNodeChannels'. Python also accepts a node that reads a
-- single channel given as a string, and does not look at the managed values
-- for it; a 'NodeDeclaration' only has the list form, so a read is always
-- checked against the channels and the managed values.
validateGraph :: GraphDeclaration -> Either ValidationError ()
validateGraph decl = do
  mapM_ (\name -> when (isReserved name) (Left (ReservedChannelName name))) (declaredChannels decl)
  mapM_ (\name -> when (isReserved name) (Left (ReservedManagedName name))) (declaredManaged decl)
  mapM_ (validateNode decl) (nodeNames decl)
  validateSubscribed decl
  validateInput decl
  validateOutputs decl
  validateInterrupts decl

-- | The node names of a declaration, in declaration order, without repeats.
nodeNames :: GraphDeclaration -> [Text]
nodeNames decl = nub (declaredNodes decl <> map nodeDeclName (declaredNodeChannels decl))

-- | The reserved-name and read checks of one node.
validateNode :: GraphDeclaration -> Text -> Either ValidationError ()
validateNode decl name = do
  when (isReserved name) (Left (ReservedNodeName name))
  case filter unknown (concatMap nodeDeclReads (filter ((== name) . nodeDeclName) (declaredNodeChannels decl))) of
    chan : _ -> Left (UnknownNodeRead name chan (knownChannels channels))
    [] -> Right ()
  where
    channels = declaredChannels decl
    unknown c = c `notElem` channels && c `notElem` declaredManaged decl

-- | Every channel that triggers a node must be a channel. Python walks a set,
-- so when several triggers are unknown the one it reports is not fixed; here it
-- is the first in node order.
validateSubscribed :: GraphDeclaration -> Either ValidationError ()
validateSubscribed decl =
  case filter (`notElem` channels) (subscribedChannels decl) of
    chan : _ -> Left (UnknownSubscribedChannel chan (knownChannels channels))
    [] -> Right ()
  where
    channels = declaredChannels decl

-- | The channels that trigger a node.
subscribedChannels :: GraphDeclaration -> [Text]
subscribedChannels = concatMap nodeDeclTriggers . declaredNodeChannels

-- The wildcard is accepted; a named node must be a node of the graph, the
-- nodes to interrupt after being checked first as in Python.
validateInterrupts :: GraphDeclaration -> Either ValidationError ()
validateInterrupts decl =
  case concatMap unknown [declaredInterruptAfter decl, declaredInterruptBefore decl] of
    name : _ -> Left (UnknownInterruptNode name)
    [] -> Right ()
  where
    unknown AllNodes = []
    unknown (SomeNodes names) = filter (`notElem` declaredNodes decl) names

validateInput :: GraphDeclaration -> Either ValidationError ()
validateInput decl = case declaredInput decl of
  Nothing -> Right ()
  Just (SingleInput chan)
    | chan `notElem` channels -> Left (UnknownInputChannel chan known)
    | chan `notElem` subscribed -> Left (UnsubscribedInputChannel chan)
    | otherwise -> Right ()
  Just (ManyInputs chans) ->
    case filter (`notElem` channels) chans of
      chan : _ -> Left (UnknownInputListChannel chan known)
      []
        | all (`notElem` subscribed) chans -> Left (NoInputChannelSubscribed chans)
        | otherwise -> Right ()
  where
    channels = declaredChannels decl
    known = knownChannels channels
    subscribed = subscribedChannels decl

validateOutputs :: GraphDeclaration -> Either ValidationError ()
validateOutputs decl =
  case filter (`notElem` channels) (declaredOutput decl <> declaredStream decl) of
    chan : _ -> Left (UnknownOutputChannel chan (knownChannels channels))
    [] -> Right ()
  where
    channels = declaredChannels decl

-- | The Python repr of a list of strings. It matches Python only for names
-- without a quote or a backslash, which Python would escape or quote
-- differently.
pyList :: [Text] -> Text
pyList names = "[" <> Text.intercalate ", " (map (\c -> "'" <> c <> "'") names) <> "]"

-- | The Python repr of the sorted channel names, truncated to 100 characters.
knownChannels :: [Text] -> Text
knownChannels = Text.take 100 . pyList . sort

isReserved :: Text -> Bool
isReserved = (`elem` reservedNames)
