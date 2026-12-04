-- | A port of the LangGraph agent graph engine, with agents served over A2A.
--
-- This module is the package entry point. The checkpoint layer lives under
-- @LangGraph.Checkpoint@:
--
-- * @LangGraph.Checkpoint.Base@ holds the checkpoint record, its metadata, the tuple a saver
--   returns, the delta channel history type and the @CheckpointSaver@ interface of blocking 'IO'
--   operations.
-- * @LangGraph.Checkpoint.Id@ generates UUID version 6 identifiers that sort by time.
-- * @LangGraph.Checkpoint.Memory@ is the in-memory saver.
-- * @LangGraph.Checkpoint.Serde.Base@ holds the typed serializer core: type tags, typed values,
--   errors, the allowlist and the encode/decode functions.
-- * @LangGraph.Checkpoint.Serde.Types@ holds delta snapshot values, @Send@ and the reserved
--   channel names.
--
-- The checkpoint saver conformance suite is provided by the
-- @LangGraph.Checkpoint.Conformance@ modules. A saver is described by a registration, which builds
-- an hspec suite and a validation report from the same checks.
module LangGraph
  (
  ) where
