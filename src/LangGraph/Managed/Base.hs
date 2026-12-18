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
-- | The managed value specification and registry.
module LangGraph.Managed.Base
  ( ManagedValueSpec (..)
  , ManagedValueMapping
  , isManagedValue
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangGraph.Scratchpad (PregelScratchpad)
import LangGraph.Types (Value)

-- | The specification of a managed value: a function from the scratchpad of a
-- task to the value the task sees. A state field declared with such a
-- specification is a managed value, not a channel.
newtype ManagedValueSpec = ManagedValueSpec
  { managedGet :: PregelScratchpad -> Value
  -- ^ Compute the value from the scratchpad of the task.
  }

-- | The managed values of a graph, keyed by state field name.
type ManagedValueMapping = Map Text ManagedValueSpec

-- | Whether the given state field name is registered as a managed value in the
-- mapping, and so must not be treated as a channel.
isManagedValue :: Text -> ManagedValueMapping -> Bool
isManagedValue = Map.member
