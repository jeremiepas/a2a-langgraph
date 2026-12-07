-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The umbrella module of the vector store: its documents and entries, the
-- in-memory store and the vector helpers.
--
-- This module ports @libs/core/langchain_core/vectorstores/__init__.py@ of
-- @langchain-core@ 1.8.6. The Python package re-exports its names; the Haskell
-- modules export their names directly, so this module documents the group.
--
-- A similarity search fails when every score is not a number, as when the query
-- or every candidate is the zero vector; a model must not return the zero vector
-- for a search to succeed.
module LangChain.Core.Embeddings.VectorStore () where
