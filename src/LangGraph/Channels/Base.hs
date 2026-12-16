-- | The channel interface.
--
-- The 'Channel' class with its three associated types — the value read, the
-- update written and the stored form checkpointed — and its operations, with
-- the defaults for availability, copy, consume, finish and replay, and the
-- overwrite matcher over 'Overwrite'. It mirrors @langgraph/channels/base.py@.
module LangGraph.Channels.Base () where
