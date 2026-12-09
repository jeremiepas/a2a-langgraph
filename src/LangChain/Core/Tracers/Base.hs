-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The tracer interface and its base implementation.
--
-- A tracer declares the events it reports. The base tracer opens and closes runs
-- through the core, creating and completing runs, and reports token and retry
-- events.
module LangChain.Core.Tracers.Base
  ( ) where
