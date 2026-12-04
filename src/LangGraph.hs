-- | A port of the LangGraph agent graph engine, with agents served over A2A.
--
-- This module is the package entry point. The checkpoint layer lives under
-- @LangGraph.Checkpoint@:
--
-- * @LangGraph.Checkpoint.Base@ holds the checkpoint record, its metadata, the tuple a saver
--   returns and the @CheckpointSaver@ interface of blocking 'IO' operations.
-- * @LangGraph.Checkpoint.Id@ generates UUID version 6 identifiers that sort by time.
-- * @LangGraph.Checkpoint.Memory@ is the in-memory saver.
-- * @LangGraph.Checkpoint.Serde.Types@ holds delta snapshot values, @Send@, the reserved channel
--   names and the delta channel history type.
module LangGraph
  (
  ) where
