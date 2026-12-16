-- | The topic channel.
--
-- 'Topic' collects the values of a step: an update is a sequence of writes,
-- each write a list of values, and the channel concatenates the writes,
-- flattening one level. It mirrors @langgraph/channels/topic.py@.
module LangGraph.Channels.Topic () where
