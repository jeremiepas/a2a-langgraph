-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The tracer interface and its base implementation.
--
-- A tracer declares the events it reports. The base tracer opens and closes runs
-- through the core, creating and completing runs, and reports token and retry
-- events.
--
-- The run builder lives in 'LangChain.Core.Tracers.Core' and is re-exported
-- here for the tracer layer that will wrap it: the core owns the run map and the
-- order map, and this module supplies the hooks and the callback adapter.
module LangChain.Core.Tracers.Base
  ( module LangChain.Core.Tracers.Core
  ) where

import LangChain.Core.Tracers.Core
