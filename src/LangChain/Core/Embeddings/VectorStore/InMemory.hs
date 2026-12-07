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
  , addTexts
  , fromTexts
  , getByIds
  , deleteByIds
  ) where

import Control.Exception (Exception, throwIO)
import Data.Aeson (Value)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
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
  | -- | A non-empty metadata list does not hold one object per text, given as
    -- the number of metadata objects and the number of texts.
    StoreMetadataCountMismatch !Int !Int
  | -- | The embedding model returned another number of vectors than it was
    -- given texts, given as the number of vectors and the number of texts.
    StoreVectorCountMismatch !Int !Int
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
-- The texts of all documents are embedded in one call to the store's model. The
-- result must hold one vector per document, otherwise the operation fails with
-- 'StoreVectorCountMismatch' before changing the store. A non-empty identifier
-- list must hold one identifier per document, otherwise the operation fails
-- with 'StoreIdCountMismatch' before changing the store. A valid list is used
-- in document order and wins over the identifier each document carries; without
-- one, the identifier of the document is used, and a document without an
-- identifier gets a fresh version 4 UUID. Adding a document whose identifier
-- already exists replaces its entry.
addDocuments :: InMemoryVectorStore -> [Document] -> Maybe [Text] -> IO [Text]
addDocuments store documents maybeIdentifiers = do
  let texts = map documentContent documents
  vectors <- embedDocuments (storeEmbeddingModel store) texts
  checkVectorCount vectors documents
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

-- | Add bare texts to the store and return their identifiers in document order.
--
-- The texts are embedded in one call, exactly as 'addDocuments' does. A
-- non-empty metadata list must hold one object per text, otherwise the
-- operation fails with 'StoreMetadataCountMismatch' before changing the store.
-- A text without metadata gets the empty object. The optional identifier list
-- follows the rules of 'addDocuments': it wins over the document identifier in
-- document order, and an absent or empty list leaves the generated identifier
-- to the document.
addTexts :: InMemoryVectorStore -> [Text] -> Maybe [Map Text Value] -> Maybe [Text] -> IO [Text]
addTexts store texts maybeMetadata maybeIdentifiers = do
  checkMetadataCount texts maybeMetadata
  let documents =
        zipWith
          (\text metadata -> Document Nothing text metadata)
          texts
          (resolveMetadata (length texts) maybeMetadata)
  addDocuments store documents maybeIdentifiers

-- | Create a store from texts with the given embedding model, optional metadata
-- list and optional identifier list.
--
-- This is 'newInMemoryVectorStore' followed by 'addTexts', so the rules and
-- failures of the add are those of 'addTexts'.
fromTexts :: Embeddings -> [Text] -> Maybe [Map Text Value] -> Maybe [Text] -> IO InMemoryVectorStore
fromTexts model texts maybeMetadata maybeIdentifiers = do
  store <- newInMemoryVectorStore model
  _ <- addTexts store texts maybeMetadata maybeIdentifiers
  pure store

-- | Get the documents at the given identifiers.
--
-- The result follows the order of the requested identifiers and skips the
-- identifiers that do not exist. Each returned document carries the stored
-- identifier, text and metadata, and a repeated identifier returns its document
-- again.
getByIds :: InMemoryVectorStore -> [Text] -> IO [Document]
getByIds store identifiers = do
  entries <- readIORef (storeEntries store)
  pure
    [ Document
        { documentId = Just (entryId entry)
        , documentContent = entryText entry
        , documentMetadata = entryMetadata entry
        }
    | identifier <- identifiers
    , Just entry <- [Map.lookup identifier entries]
    ]

-- | Delete the entries at the given identifiers.
--
-- Every requested identifier that exists is removed and an identifier that
-- does not exist is ignored. An absent or empty list leaves the store
-- unchanged.
deleteByIds :: InMemoryVectorStore -> Maybe [Text] -> IO ()
deleteByIds store maybeIdentifiers =
  case maybeIdentifiers of
    Just identifiers | not (null identifiers) ->
      atomicModifyIORef' (storeEntries store) $ \current ->
        (foldr Map.delete current identifiers, ())
    _ -> pure ()

-- | Refuse a model result that does not hold one vector per document, which
-- would otherwise silently drop documents when zipping the vectors with the
-- identifiers.
checkVectorCount :: [[Double]] -> [Document] -> IO ()
checkVectorCount vectors documents =
  if length vectors /= length documents
    then throwIO (StoreVectorCountMismatch (length vectors) (length documents))
    else pure ()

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

-- | Refuse a non-empty metadata list that does not hold one object per text.
-- An absent or empty list is accepted, as every text then gets empty metadata.
checkMetadataCount :: [Text] -> Maybe [Map Text Value] -> IO ()
checkMetadataCount texts maybeMetadata =
  case maybeMetadata of
    Just metadata
      | not (null metadata)
      , length metadata /= length texts ->
          throwIO (StoreMetadataCountMismatch (length metadata) (length texts))
    _ -> pure ()

-- | Resolve the metadata of every text: the given list when it is non-empty,
-- otherwise one empty object per text.
resolveMetadata :: Int -> Maybe [Map Text Value] -> [Map Text Value]
resolveMetadata count maybeMetadata =
  case maybeMetadata of
    Just metadata | not (null metadata) -> metadata
    _ -> replicate count Map.empty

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
