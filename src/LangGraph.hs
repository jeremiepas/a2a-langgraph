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
-- The long-term store lives under @LangGraph.Store@:
--
-- * @LangGraph.Store.Base@ holds the store interface, its items, operations and namespace rules.
-- * @LangGraph.Store.Base.Embed@ holds the embedding function, cosine similarity and the index paths
--   that turn a value into texts.
-- * @LangGraph.Store.Filter@ holds the filter language.
-- * @LangGraph.Store.Memory@ is the in-memory store.
-- * @LangGraph.Store.Sqlite@ is the SQLite store and @LangGraph.Store.Sqlite.Schema@ holds its
--   migrations, namespace predicates and SQL filter translation.
module LangGraph
  (
  ) where
