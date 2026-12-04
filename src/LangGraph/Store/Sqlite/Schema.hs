-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The SQLite schema: the store and vector migrations, the whole-label
-- namespace matching, and the SQL fragments a filter and a listing compile to.
module LangGraph.Store.Sqlite.Schema () where
