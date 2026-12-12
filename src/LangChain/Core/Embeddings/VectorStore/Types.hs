-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The document and vector entry types of a vector store.
--
-- This module ports the @Document@ and @VectorEntry@ parts of
-- @libs/core/langchain_core/vectorstores/in_memory.py@ of @langchain-core@
-- 1.8.6.
--
-- A stored entry whose vector is the zero vector has no direction: it scores
-- zero against a non-zero query and makes a search fail when it is the only
-- candidate or the query is also zero. A model must return a non-zero vector for
-- a search to succeed.
module LangChain.Core.Embeddings.VectorStore.Types
  ( Document (..)
  , VectorEntry (..)
  ) where

import Data.Aeson (Value)
import Data.Map (Map)
import Data.Text (Text)

-- | A document as a caller gives it to a store: an optional identifier, its
-- text and a metadata object.
data Document = Document
  { -- | The identifier the caller gives the document, when it has one.
    documentId :: !(Maybe Text)
  , -- | The text of the document.
    documentContent :: !Text
  , -- | The metadata object of the document.
    documentMetadata :: !(Map Text Value)
  }
  deriving stock (Eq, Show)

-- | A stored entry: the identifier under which the store keeps it, the vector
-- of its text, the text and the metadata object.
data VectorEntry = VectorEntry
  { -- | The identifier that keys the entry in the store.
    entryId :: !Text
  , -- | The vector the embedding model gave for the text.
    entryVector :: ![Double]
  , -- | The text of the stored document.
    entryText :: !Text
  , -- | The metadata object of the stored document.
    entryMetadata :: !(Map Text Value)
  }
  deriving stock (Eq, Show)
