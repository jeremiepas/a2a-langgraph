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
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text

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
  | -- | A node is triggered by a channel that does not exist: the node, the
    -- channel and the sorted known channels.
    UnknownNodeTrigger Text Text Text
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
validationMessage (UnknownNodeTrigger node chan known) =
  "Node " <> node <> " triggers channel '" <> chan <> "' not in known channels: '" <> known <> "'"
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

-- | The names no channel, managed value or node may carry.
reservedNames :: [Text]
reservedNames =
  [ "langsmith:hidden"
  , "__input__"
  , "__interrupt__"
  , "__resume__"
  , "__error__"
  , "__no_writes__"
  , "__return__"
  , "__previous__"
  , "__start__"
  , "__pregel_tasks"
  , "__pregel_push"
  , "__pregel_pull"
  , "__pregel_send"
  , "__pregel_read"
  , "__pregel_checkpointer"
  , "__pregel_stream"
  , "__pregel_scratchpad"
  , "__pregel_call"
  , "__pregel_runner_submit"
  ]

-- | Check a graph declaration before a run. Channels are checked first, then
-- managed values, then nodes, and the first reserved name found is returned;
-- then each node's triggers and reads are checked against the known channels.
validateGraph :: GraphDeclaration -> Either ValidationError ()
validateGraph decl =
  case firstReserved (declaredChannels decl) of
    Just name -> Left (ReservedChannelName name)
    Nothing -> case firstReserved (declaredManaged decl) of
      Just name -> Left (ReservedManagedName name)
      Nothing -> case firstReserved (declaredNodes decl) of
        Just name -> Left (ReservedNodeName name)
        Nothing -> do
          mapM_ (validateNode decl) (declaredNodeChannels decl)
          validateInput decl
          validateOutputs decl
          validateInterrupts decl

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
    subscribed = concatMap nodeDeclTriggers (declaredNodeChannels decl)

validateOutputs :: GraphDeclaration -> Either ValidationError ()
validateOutputs decl =
  case filter (`notElem` channels) (declaredOutput decl <> declaredStream decl) of
    chan : _ -> Left (UnknownOutputChannel chan (knownChannels channels))
    [] -> Right ()
  where
    channels = declaredChannels decl

-- | The Python repr of a list of strings.
pyList :: [Text] -> Text
pyList names = "[" <> Text.intercalate ", " (map (\c -> "'" <> c <> "'") names) <> "]"

validateNode :: GraphDeclaration -> NodeDeclaration -> Either ValidationError ()
validateNode decl node = do
  case filter (`notElem` channels) (nodeDeclTriggers node) of
    chan : _ -> Left (UnknownNodeTrigger name chan known)
    [] -> Right ()
  case filter (\c -> c `notElem` channels && c `notElem` declaredManaged decl) (nodeDeclReads node) of
    chan : _ -> Left (UnknownNodeRead name chan known)
    [] -> Right ()
  where
    name = nodeDeclName node
    channels = declaredChannels decl
    known = knownChannels channels

-- | The Python repr of the sorted channel names, truncated to 100 characters.
knownChannels :: [Text] -> Text
knownChannels = Text.take 100 . pyList . sort

firstReserved :: [Text] -> Maybe Text
firstReserved names = case filter (`elem` reservedNames) names of
  [] -> Nothing
  name : _ -> Just name
