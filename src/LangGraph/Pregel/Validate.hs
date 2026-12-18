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
  , GraphDeclaration (..)
  , emptyGraphDeclaration
  , reservedNames
  , validateGraph
  ) where

import Control.Exception (Exception (displayException))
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
  deriving stock (Eq, Show)

instance Exception ValidationError where
  displayException = Text.unpack . validationMessage

-- | The message of a validation error, as the Python @ValueError@ words it.
validationMessage :: ValidationError -> Text
validationMessage (ReservedChannelName name) = "Channel name '" <> name <> "' is reserved"
validationMessage (ReservedManagedName name) = "Managed name '" <> name <> "' is reserved"
validationMessage (ReservedNodeName name) = "Node name '" <> name <> "' is reserved"

-- | The names a graph declares: its channels, its managed values and its nodes.
data GraphDeclaration = GraphDeclaration
  { declaredChannels :: [Text]
  -- ^ The channel names.
  , declaredManaged :: [Text]
  -- ^ The managed value names.
  , declaredNodes :: [Text]
  -- ^ The node names.
  }
  deriving stock (Eq, Show)

-- | A declaration with no channel, no managed value and no node.
emptyGraphDeclaration :: GraphDeclaration
emptyGraphDeclaration = GraphDeclaration [] [] []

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
-- managed values, then nodes, and the first reserved name found is returned.
validateGraph :: GraphDeclaration -> Either ValidationError ()
validateGraph decl =
  case firstReserved (declaredChannels decl) of
    Just name -> Left (ReservedChannelName name)
    Nothing -> case firstReserved (declaredManaged decl) of
      Just name -> Left (ReservedManagedName name)
      Nothing -> case firstReserved (declaredNodes decl) of
        Just name -> Left (ReservedNodeName name)
        Nothing -> Right ()

firstReserved :: [Text] -> Maybe Text
firstReserved names = case filter (`elem` reservedNames) names of
  [] -> Nothing
  name : _ -> Just name
