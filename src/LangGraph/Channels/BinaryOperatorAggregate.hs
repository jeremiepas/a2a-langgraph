-- | The binary operator aggregate channel.
--
-- 'BinaryOperatorAggregate' folds each new value into the current value with
-- a caller-supplied operator, with the overwrite rules of the Python source.
-- It mirrors @langgraph/channels/binop.py@.
module LangGraph.Channels.BinaryOperatorAggregate () where
