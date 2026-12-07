-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The run identifier the output types share with the callbacks layer.
--
-- This is the small part of @LangChain.Core.Callbacks.Base@ that
-- @LangChain.Core.Outputs.RunInfo@ reads: the @RunId@ newtype. The callbacks
-- layer is ported by @a2a-langgraph-core-callbacks-config@; this module keeps
-- the output types compilable until that change is merged and matches the name
-- that change exposes.
module LangChain.Core.Callbacks.Base
  ( RunId (..)
  ) where

import Data.Text (Text)

-- | The identifier of one run.
--
-- The Python callbacks use a UUID; the port keeps the text form so a caller can
-- supply an identifier without importing the UUID package.
newtype RunId = RunId
  { unRunId :: Text
  -- ^ The text of the identifier.
  }
  deriving stock (Eq, Ord, Show)
