-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | Metadata for one execution of a model or chain.
--
-- This module ports @libs/core/langchain_core/outputs/run_info.py@ of
-- @langchain-core@ 1.8.6. A 'RunInfo' records the identifier of one run, the
-- information an 'LangChain.Core.Outputs.LLMResult' keeps per input prompt.
--
-- The @RunId@ newtype is owned by the callbacks layer; it is re-exported here
-- so a caller can build a 'RunInfo' from the module that documents it.
module LangChain.Core.Outputs.RunInfo
  ( RunId (..)
  , RunInfo (..)
  ) where

import LangChain.Core.Callbacks.Base (RunId (..))

-- | The metadata of one run.
--
-- The only field is the run identifier, following the Python @RunInfo@ whose
-- @run_id@ is a UUID.
newtype RunInfo = RunInfo
  { runInfoRunId :: RunId
  -- ^ The identifier of the run.
  }
  deriving stock (Eq, Ord, Show)
