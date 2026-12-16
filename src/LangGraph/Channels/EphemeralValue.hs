-- | The ephemeral value channel.
--
-- 'EphemeralValue' keeps the value of the step immediately preceding and
-- clears it on the next update, with a guard against more than one write per
-- step. It mirrors @langgraph/channels/ephemeral_value.py@.
module LangGraph.Channels.EphemeralValue () where
