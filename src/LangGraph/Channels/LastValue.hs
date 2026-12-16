-- | The last value channel and its after-finish variant.
--
-- 'LastValue' holds at most one value per step; 'LastValueAfterFinish' holds
-- the last value but makes it available only after finish. It mirrors
-- @langgraph/channels/last_value.py@.
module LangGraph.Channels.LastValue () where
