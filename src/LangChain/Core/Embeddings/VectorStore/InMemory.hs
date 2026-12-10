-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The in-memory vector store: add, delete and get documents, search by
-- similarity, search with maximal marginal relevance, and save or load.
--
-- This module ports @libs/core/langchain_core/vectorstores/in_memory.py@ of
-- @langchain-core@ 1.8.6.
--
-- A similarity search compares the query vector with the vector of every
-- matching document by cosine similarity. A zero vector has no direction, so a
-- zero query vector, or a store whose every matching document holds the zero
-- vector, leaves every score not a number and makes the search fail with
-- 'StoreCosineError' wrapping @CosineAllNaN@: a model must not return a zero
-- vector for a search to succeed.
module LangChain.Core.Embeddings.VectorStore.InMemory
  ( InMemoryVectorStore (..)
  , newInMemoryVectorStore
  , StoreError (..)
  , addDocuments
  , addTexts
  , fromTexts
  , getByIds
  , deleteByIds
  , DocumentFilter
  , similaritySearchWithScoreByVector
  , similaritySearchByVector
  , similaritySearchWithScore
  , similaritySearch
  , maxMarginalRelevanceSearchByVector
  , maxMarginalRelevanceSearch
  , dumpStore
  , loadStore
  ) where

import Control.Exception (Exception, throwIO)
import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import LangChain.Core.Embeddings (Embeddings (..))
import LangChain.Core.Embeddings.VectorStore.Types (Document (..), VectorEntry (..))
import LangChain.Core.Embeddings.VectorStore.Utils
  ( CosineError
  , cosineSimilarity
  , maximalMarginalRelevance
  )
import LangChain.Core.Load (DumpsOptions (..), dumps)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)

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
  | -- | A cosine similarity helper failed during a search, as when the query
    -- vector is the zero vector.
    StoreCosineError !CosineError
  | -- | The store could not be turned into JSON and written to its file, or a
    -- loaded value does not have the saved entry shape.
    StoreJsonError !Text
  | -- | The store file could not be parsed as JSON, carrying the reason.
    StoreLoadError !Text
  deriving stock (Eq, Show)

-- | A store failure can be thrown and caught as an exception.
instance Exception StoreError

-- | A predicate over a document as a search returns it: its identifier, text
-- and metadata.
type DocumentFilter = Document -> Bool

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

-- | Search by a query vector and return each matching document with its score.
--
-- The optional filter is applied to every stored document before any score is
-- computed, so a document that does not satisfy it is neither scored nor
-- returned, and when no document satisfies it the result is empty without a
-- call to the cosine helper. The surviving documents are scored by the cosine
-- similarity between the query vector and the vector of the document, sorted by
-- descending score and then by ascending identifier, and the first @k@ pairs
-- are returned. A @k@ of zero or less returns nothing, and a @k@ larger than
-- the number of matches returns every match. The store is not changed.
similaritySearchWithScoreByVector
  :: InMemoryVectorStore
  -> [Double]
  -> Int
  -> Maybe DocumentFilter
  -> IO [(Document, Double)]
similaritySearchWithScoreByVector store query k maybeFilter = do
  entries <- Map.elems <$> readIORef (storeEntries store)
  let matching =
        [ (entryVector entry, entryDocument entry)
        | entry <- entries
        , satisfiesFilter maybeFilter (entryDocument entry)
        ]
  case matching of
    [] -> pure []
    _ -> do
      scores <-
        case cosineSimilarity query (map fst matching) of
          Left err -> throwIO (StoreCosineError err)
          Right values -> pure values
      let scored =
            [ (document, score)
            | ((_, document), score) <- zip matching scores
            ]
      pure (take (max 0 k) (sortBy descendingScoreThenIdentifier scored))

-- | Search by a query vector and return the matching documents.
--
-- This is 'similaritySearchWithScoreByVector' with the scores dropped, so the
-- filter, the ordering and the @k@ cut follow the same rules. The given vector
-- is used as it is and the embedding model is not called.
similaritySearchByVector
  :: InMemoryVectorStore
  -> [Double]
  -> Int
  -> Maybe DocumentFilter
  -> IO [Document]
similaritySearchByVector store query k maybeFilter =
  map fst <$> similaritySearchWithScoreByVector store query k maybeFilter

-- | Search by a query text and return each matching document with its score.
--
-- The query is embedded exactly once with the query operation of the store's
-- model, then the search is the one of 'similaritySearchWithScoreByVector'.
-- The score is the cosine similarity between the query vector and the vector of
-- the document, so the results are in descending score order.
similaritySearchWithScore
  :: InMemoryVectorStore
  -> Text
  -> Int
  -> Maybe DocumentFilter
  -> IO [(Document, Double)]
similaritySearchWithScore store query k maybeFilter = do
  queryVector <- embedQuery (storeEmbeddingModel store) query
  similaritySearchWithScoreByVector store queryVector k maybeFilter

-- | Search by a query text and return the matching documents.
--
-- The query is embedded exactly once with the query operation of the store's
-- model, then the search is the one of 'similaritySearchByVector'. The result
-- holds the documents in the same order as 'similaritySearchWithScore', without
-- the scores.
similaritySearch
  :: InMemoryVectorStore
  -> Text
  -> Int
  -> Maybe DocumentFilter
  -> IO [Document]
similaritySearch store query k maybeFilter = do
  scored <- similaritySearchWithScore store query k maybeFilter
  pure (map fst scored)

-- | Search by a query vector with maximal marginal relevance.
--
-- The best @fetchK@ matching documents are taken first by
-- 'similaritySearchWithScoreByVector' with the optional filter applied, so a
-- document the filter refuses is never a candidate. 'maximalMarginalRelevance'
-- then selects at most @k@ candidates, and the result holds those documents in
-- selection order rather than in the score order of the prefetch. A @k@ of zero
-- or less returns nothing, and a @k@ larger than the number of candidates
-- returns every candidate. The store is not changed and the embedding model is
-- not called.
maxMarginalRelevanceSearchByVector
  :: InMemoryVectorStore
  -> [Double]
  -> Int
  -> Int
  -> Double
  -> Maybe DocumentFilter
  -> IO [Document]
maxMarginalRelevanceSearchByVector store query k fetchK lambdaMult maybeFilter = do
  candidates <- prefetchByVector store query fetchK maybeFilter
  case maximalMarginalRelevance query (map fst candidates) lambdaMult k of
    Left err -> throwIO (StoreCosineError err)
    Right indices ->
      pure
        [ document
        | index <- indices
        , (_, document) <- take 1 (drop index candidates)
        ]

-- | Search by a query text with maximal marginal relevance.
--
-- The query is embedded exactly once with the query operation of the store's
-- model, then the search is the one of 'maxMarginalRelevanceSearchByVector'.
-- The result is in selection order and not in score order.
maxMarginalRelevanceSearch
  :: InMemoryVectorStore
  -> Text
  -> Int
  -> Int
  -> Double
  -> Maybe DocumentFilter
  -> IO [Document]
maxMarginalRelevanceSearch store query k fetchK lambdaMult maybeFilter = do
  queryVector <- embedQuery (storeEmbeddingModel store) query
  maxMarginalRelevanceSearchByVector store queryVector k fetchK lambdaMult maybeFilter

-- | Save the store to a JSON file.
--
-- The file is one object keyed by identifier, and each value holds the fields
-- @id@, @vector@, @text@ and @metadata@ of the entry. The parent directories
-- are created when they are missing, and the text is written with the JSON
-- writer of "LangChain.Core.Load" using its two-space pretty printing.
dumpStore :: FilePath -> InMemoryVectorStore -> IO ()
dumpStore path store = do
  entries <- readIORef (storeEntries store)
  let contents =
        object
          [ Key.fromText identifier .= entryObject entry
          | (identifier, entry) <- Map.toList entries
          ]
      options =
        DumpsOptions
          { dumpsPretty = True
          , dumpsIndent = 2
          , dumpsSortKeys = True
          }
  case dumps options contents of
    Left err -> throwIO (StoreJsonError (Text.pack (show err)))
    Right text -> do
      createDirectoryIfMissing True (takeDirectory path)
      ByteString.writeFile path (Text.Encoding.encodeUtf8 text)

-- | Load a store from a JSON file with a supplied embedding model.
--
-- The file is parsed as JSON and each entry object is restored from its @id@,
-- @vector@, @text@ and @metadata@ fields. The stored vectors, texts and
-- metadata come from the file, so the embedding model is kept for later
-- searches but is never called. A file that does not parse as JSON fails with
-- 'StoreLoadError', and a value that does not have the saved shape fails with
-- 'StoreJsonError'. The entry map is rebuilt completely before the store is
-- returned, so a failed load leaves no partial store.
loadStore :: FilePath -> Embeddings -> IO InMemoryVectorStore
loadStore path model = do
  decoded <- Aeson.eitherDecodeFileStrict path
  case decoded of
    Left err -> throwIO (StoreLoadError (Text.pack err))
    Right value ->
      case entriesFromValue value of
        Left err -> throwIO (StoreJsonError err)
        Right entries -> InMemoryVectorStore model <$> newIORef entries

-- | The JSON object a stored entry becomes when the store is saved.
entryObject :: VectorEntry -> Value
entryObject entry =
  object
    [ "id" .= entryId entry
    , "vector" .= entryVector entry
    , "text" .= entryText entry
    , "metadata" .= entryMetadata entry
    ]

-- | Rebuild the entry map from the JSON object a saved store becomes.
entriesFromValue :: Value -> Either Text (Map Text VectorEntry)
entriesFromValue value =
  case value of
    Aeson.Object objectValue ->
      Map.fromList <$> traverse entryPair (KeyMap.toList objectValue)
    _ -> Left "the store file is not a JSON object"
  where
    entryPair (_, entryValue) = do
      entry <- entryFromValue entryValue
      pure (entryId entry, entry)

-- | Rebuild one entry from the JSON object a saved entry becomes.
entryFromValue :: Value -> Either Text VectorEntry
entryFromValue value =
  case value of
    Aeson.Object objectValue ->
      VectorEntry
        <$> requiredField "id" objectValue
        <*> requiredField "vector" objectValue
        <*> requiredField "text" objectValue
        <*> requiredField "metadata" objectValue
    _ -> Left "a store entry is not a JSON object"

-- | Read one required field of an entry object, naming the field when it is
-- missing or has the wrong shape.
requiredField :: Aeson.FromJSON a => Key.Key -> KeyMap.KeyMap Value -> Either Text a
requiredField key objectValue =
  case KeyMap.lookup key objectValue of
    Nothing -> Left ("a store entry has no " <> Key.toText key <> " field")
    Just fieldValue ->
      case Aeson.fromJSON fieldValue of
        Aeson.Error message -> Left (Text.pack message)
        Aeson.Success result -> Right result

-- | Take the best @fetchK@ matching documents by similarity search, together
-- with the vector of each candidate in the same order, so that maximal marginal
-- relevance can score a candidate against the query and against the selected
-- candidates.
prefetchByVector
  :: InMemoryVectorStore
  -> [Double]
  -> Int
  -> Maybe DocumentFilter
  -> IO [([Double], Document)]
prefetchByVector store query fetchK maybeFilter = do
  hits <- similaritySearchWithScoreByVector store query fetchK maybeFilter
  entries <- readIORef (storeEntries store)
  pure
    [ (entryVector entry, document)
    | (document, _) <- hits
    , Just identifier <- [documentId document]
    , Just entry <- [Map.lookup identifier entries]
    ]

-- | Whether a document satisfies an optional search filter.
satisfiesFilter :: Maybe DocumentFilter -> Document -> Bool
satisfiesFilter Nothing _ = True
satisfiesFilter (Just predicate) document = predicate document

-- | Order search results by descending score and then by ascending identifier.
descendingScoreThenIdentifier :: (Document, Double) -> (Document, Double) -> Ordering
descendingScoreThenIdentifier (documentA, scoreA) (documentB, scoreB) =
  compare scoreB scoreA <> compare (documentId documentA) (documentId documentB)

-- | The document a store entry answers with, carrying its stored identifier,
-- text and metadata.
entryDocument :: VectorEntry -> Document
entryDocument entry =
  Document
    { documentId = Just (entryId entry)
    , documentContent = entryText entry
    , documentMetadata = entryMetadata entry
    }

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
