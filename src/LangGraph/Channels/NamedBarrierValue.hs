-- | The named barrier value channel.
--
-- 'NamedBarrierValue' waits for a set of named values before making the
-- channel available; 'NamedBarrierValueAfterFinish' makes it available only
-- after finish. It mirrors @langgraph/channels/named_barrier_value.py@.
module LangGraph.Channels.NamedBarrierValue () where
