-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The in-memory vector store: add, delete and get documents, search by
-- similarity, search with maximal marginal relevance, and save or load.
module LangChain.Core.Embeddings.VectorStore.InMemory
  ( InMemoryVectorStore (..)
  , newInMemoryVectorStore
  , StoreError (..)
  , addDocuments
  ) where

import Control.Exception (Exception, throwIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import LangChain.Core.Embeddings (Embeddings (..))
import LangChain.Core.Embeddings.VectorStore.Types (Document (..), VectorEntry (..))

-- | A failure of an in-memory vector store operation.
data StoreError
  = -- | A non-empty identifier list does not hold one identifier per document,
    -- given as the number of identifiers and the number of documents.
    StoreIdCountMismatch !Int !Int
  deriving stock (Eq, Show)

-- | A store failure can be thrown and caught as an exception.
instance Exception StoreError

-- | An in-memory vector store: the embedding model it was created with and one
-- entry per identifier.
data InMemoryVectorStore = InMemoryVectorStore
  { -- | The embedding model the store was created with, which embeds the
    -- documents it adds and the queries it searches for.
    storeEmbeddingModel :: !Embeddings
  , -- | The stored entries, keyed by identifier.
    storeEntries :: !(IORef (Map Text VectorEntry))
  }

-- | Create an empty store that uses the given embedding model.
newInMemoryVectorStore :: Embeddings -> IO InMemoryVectorStore
newInMemoryVectorStore model = InMemoryVectorStore model <$> newIORef Map.empty

-- | Add documents to the store and return their identifiers in document order.
--
-- The texts of all documents are embedded in one call to the store's model. A
-- non-empty identifier list must hold one identifier per document, otherwise
-- the operation fails with 'StoreIdCountMismatch' before changing the store. A
-- valid list is used in document order and wins over the identifier each
-- document carries; without one, the identifier of the document is used, and a
-- document without an identifier gets a fresh version 4 UUID. Adding a
-- document whose identifier already exists replaces its entry.
addDocuments :: InMemoryVectorStore -> [Document] -> Maybe [Text] -> IO [Text]
addDocuments store documents maybeIdentifiers = do
  let texts = map documentContent documents
  vectors <- embedDocuments (storeEmbeddingModel store) texts
  checkIdentifierCount documents maybeIdentifiers
  identifiers <- resolveIdentifiers documents maybeIdentifiers
  let entries =
        [ VectorEntry
            { entryId = identifier
            , entryVector = vector
            , entryText = documentContent document
            , entryMetadata = documentMetadata document
            }
        | (identifier, vector, document) <- zip3 identifiers vectors documents
        ]
  atomicModifyIORef' (storeEntries store) $ \current ->
    (foldr (\entry -> Map.insert (entryId entry) entry) current entries, ())
  pure identifiers

-- | Refuse a non-empty identifier list that does not hold one identifier per
-- document. An absent or empty list is accepted, as the document identifiers
-- are used in that case.
checkIdentifierCount :: [Document] -> Maybe [Text] -> IO ()
checkIdentifierCount documents maybeIdentifiers =
  case maybeIdentifiers of
    Just identifiers
      | not (null identifiers)
      , length identifiers /= length documents ->
          throwIO (StoreIdCountMismatch (length identifiers) (length documents))
    _ -> pure ()

-- | Resolve the identifier of every document: the given list when it is
-- non-empty, otherwise the identifier of the document, with a fresh version 4
-- UUID for an absent or empty one.
resolveIdentifiers :: [Document] -> Maybe [Text] -> IO [Text]
resolveIdentifiers documents maybeIdentifiers =
  case maybeIdentifiers of
    Just identifiers | not (null identifiers) -> pure identifiers
    _ -> traverse documentIdentifier documents
  where
    documentIdentifier document =
      case documentId document of
        Just identifier | not (Text.null identifier) -> pure identifier
        _ -> UUID.toText <$> UUID.nextRandom
