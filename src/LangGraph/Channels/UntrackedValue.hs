-- | The untracked value channel.
--
-- 'UntrackedValue' stores the last value received and is never checkpointed:
-- its stored form is always absent. It mirrors
-- @langgraph/channels/untracked_value.py@.
module LangGraph.Channels.UntrackedValue () where
