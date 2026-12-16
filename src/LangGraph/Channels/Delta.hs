-- | The delta channel.
--
-- 'DeltaChannel' stores only a marker in checkpoints and rebuilds its value
-- by replaying writes through a caller-supplied reducer. It mirrors
-- @langgraph/channels/delta.py@.
module LangGraph.Channels.Delta () where
