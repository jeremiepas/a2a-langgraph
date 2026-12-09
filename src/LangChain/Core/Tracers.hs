-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The tracer layer of @langchain-core@.
--
-- The submodules carry their own documentation: the run schema and its context,
-- the base tracer, the standard-out tracer, the run collector, the token and
-- cost usage, the export tracer, the OpenTelemetry tracer and the evaluation
-- tracer.
module LangChain.Core.Tracers
  () where
