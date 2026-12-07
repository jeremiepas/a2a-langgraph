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
-- The callbacks layer owns the @RunId@ newtype. Until that module is merged
-- this module stores the identifier as text, matching the stand-in identifiers
-- of 'LangChain.Core.Messages'.
module LangChain.Core.Outputs.RunInfo
  ( RunInfo (..)
  ) where

import Data.Text (Text)

-- | The metadata of one run.
--
-- The only field is the run identifier, following the Python @RunInfo@ whose
-- @run_id@ is a UUID.
newtype RunInfo = RunInfo
  { runInfoRunId :: Text
  -- ^ The identifier of the run.
  }
  deriving stock (Eq, Ord, Show)
