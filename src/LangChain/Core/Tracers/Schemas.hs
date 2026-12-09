-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The data model of the tracer layer.
--
-- The run schema records the run identifier, the child run identifier and the
-- tags and metadata of a run. The tracer context carries the run identifiers and
-- the tags and metadata that a tracer needs to report its events.
module LangChain.Core.Tracers.Schemas
  ( ) where
