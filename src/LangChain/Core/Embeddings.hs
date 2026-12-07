-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The embedding model interface: embedding a list of texts and embedding a
-- query.
module LangChain.Core.Embeddings
  ( Embeddings (..)
  , embeddingFunction
  ) where

import Data.Text (Text)

-- | An embedding model: it turns a list of texts into one vector per text, in
-- the same order as the texts, and one query text into one vector.
--
-- The two operations are separate so that a model may embed a document and a
-- query differently. A vector is a list of floating-point numbers whose length
-- is the model's dimension; a model returns exactly one vector per text it is
-- given.
data Embeddings = Embeddings
  { -- | Embed a list of documents, returning one vector per text in the same
    -- order as the texts.
    embedDocuments :: [Text] -> IO [[Double]]
  , -- | Embed one query text, returning one vector for that text.
    embedQuery :: Text -> IO [Double]
  }

-- | Use the document operation of a model as a plain embedding function.
--
-- This is the bridge to 'LangGraph.Store.Base.Embed.EmbeddingFunction', whose
-- shape is exactly the 'embedDocuments' field.
embeddingFunction :: Embeddings -> [Text] -> IO [[Double]]
embeddingFunction = embedDocuments
