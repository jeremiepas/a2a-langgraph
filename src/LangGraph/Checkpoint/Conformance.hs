-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | A reusable conformance suite for checkpoint savers.
--
-- A saver is registered with a @CheckpointerTest@ and the suite is built with
-- @conformanceSpec@ or run with @validate@.
module LangGraph.Checkpoint.Conformance
  (
  ) where
