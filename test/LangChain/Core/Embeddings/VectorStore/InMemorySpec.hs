module LangChain.Core.Embeddings.VectorStore.InMemorySpec (spec) where

import Control.Exception (bracket, throwIO)
import Data.Aeson ((.=), object)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LazyByteString
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import LangChain.Core.Embeddings (Embeddings (..))
import LangChain.Core.Embeddings.Fake
  ( DeterministicFakeEmbedding (..)
  , deterministicEmbeddingModel
  )
import LangChain.Core.Embeddings.VectorStore.InMemory
  ( StoreError (..)
  , addDocuments
  , addTexts
  , deleteByIds
  , dumpStore
  , fromTexts
  , getByIds
  , loadStore
  , maxMarginalRelevanceSearch
  , maxMarginalRelevanceSearchByVector
  , newInMemoryVectorStore
  , similaritySearch
  , similaritySearchByVector
  , similaritySearchWithScore
  , similaritySearchWithScoreByVector
  , storeEmbeddingModel
  , storeEntries
  )
import LangChain.Core.Embeddings.VectorStore.Types (Document (..), VectorEntry (..))
import System.Directory
  ( createDirectory
  , doesFileExist
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.IO (hClose, openTempFile)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldMatchList
  , shouldSatisfy
  , shouldThrow
  )

-- | Run the action with a new empty directory that is removed afterwards.
withTempDirectory :: (FilePath -> IO a) -> IO a
withTempDirectory action = bracket create removeDirectoryRecursive action
  where
    create = do
      base <- getTemporaryDirectory
      (path, handle) <- openTempFile base "a2a-langgraph-embeddings-dump"
      hClose handle
      removeFile path
      createDirectory path
      pure path

-- | Whether a store error is the JSON or load failure a bad store file raises.
isStoreJsonOrLoadError :: StoreError -> Bool
isStoreJsonOrLoadError (StoreJsonError _) = True
isStoreJsonOrLoadError (StoreLoadError _) = True
isStoreJsonOrLoadError _ = False

-- | The tests of the in-memory vector store.
spec :: Spec
spec = do
  describe "The in-memory store and its entries" $ do
    it "stores hello with the vector the model gives, the text hello and empty metadata" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      identifiers <-
        addDocuments store [Document (Just "1") "hello" Map.empty] Nothing
      identifiers `shouldBe` ["1"]
      expectedVectors <- embedDocuments model ["hello"]
      entries <- readIORef (storeEntries store)
      case expectedVectors of
        expectedVector : _ ->
          Map.lookup "1" entries
            `shouldBe` Just (VectorEntry "1" expectedVector "hello" Map.empty)
        [] -> expectationFailure "the model returned no vector for hello"

    it "replaces the entry at identifier 1 with baz and its metadata on a second add" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
          metadata = Map.fromList [("metadata", Aeson.String "value")]
      store <- newInMemoryVectorStore model
      _ <- addDocuments store [Document (Just "1") "bar" Map.empty] Nothing
      identifiers <- addDocuments store [Document (Just "1") "baz" metadata] Nothing
      identifiers `shouldBe` ["1"]
      entries <- readIORef (storeEntries store)
      Map.size entries `shouldBe` 1
      fmap entryText (Map.lookup "1" entries) `shouldBe` Just "baz"
      fmap entryMetadata (Map.lookup "1" entries) `shouldBe` Just metadata

    it "exposes the embedding model the store was created with" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      exposedVector <- embedQuery (storeEmbeddingModel store) "hello"
      expectedVector <- embedQuery model "hello"
      exposedVector `shouldBe` expectedVector
  describe "Adding documents, texts and metadata" $ do
    it "returns the given identifiers 1, 2, 3 in document order and stores exactly them" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      let documents =
            [ Document Nothing "foo" Map.empty
            , Document Nothing "bar" Map.empty
            , Document Nothing "baz" Map.empty
            ]
      identifiers <- addDocuments store documents (Just ["1", "2", "3"])
      identifiers `shouldBe` ["1", "2", "3"]
      entries <- readIORef (storeEntries store)
      Map.keys entries `shouldBe` ["1", "2", "3"]
      map (fmap entryText . (`Map.lookup` entries)) identifiers
        `shouldBe` map (Just . documentContent) documents

    it "uses the document identifiers 1, 2, 3 when no identifier list is given" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      let documents =
            [ Document (Just "1") "foo" Map.empty
            , Document (Just "2") "bar" Map.empty
            , Document (Just "3") "baz" Map.empty
            ]
      identifiers <- addDocuments store documents Nothing
      identifiers `shouldBe` ["1", "2", "3"]
      entries <- readIORef (storeEntries store)
      Map.keys entries `shouldBe` ["1", "2", "3"]

    it "lets identifier 6 override the document identifier 7 and leaves the document unchanged" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      let document = Document (Just "7") "foo" Map.empty
      identifiers <- addDocuments store [document] (Just ["6"])
      identifiers `shouldBe` ["6"]
      documentId document `shouldBe` Just "7"
      entries <- readIORef (storeEntries store)
      Map.member "7" entries `shouldBe` False
      fmap entryId (Map.lookup "6" entries) `shouldBe` Just "6"
      fmap entryText (Map.lookup "6" entries) `shouldBe` Just "foo"

    it "generates one non-empty identifier for a document without one and reads it back" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      identifiers <- addDocuments store [Document Nothing "foo" Map.empty] Nothing
      entries <- readIORef (storeEntries store)
      case identifiers of
        [identifier] -> do
          Text.null identifier `shouldBe` False
          fmap entryText (Map.lookup identifier entries) `shouldBe` Just "foo"
        _ -> expectationFailure "expected exactly one generated identifier"

    it "treats an empty identifier list as no list" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      identifiers <-
        addDocuments store [Document (Just "1") "foo" Map.empty] (Just [])
      identifiers `shouldBe` ["1"]

    it "adds texts with metadata [{id:1},{id:2}] and builds a store from foo, bar, baz" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      let metadata =
            [ Map.fromList [("id", Aeson.Number 1)]
            , Map.fromList [("id", Aeson.Number 2)]
            ]
      store <- newInMemoryVectorStore model
      identifiers <- addTexts store ["foo", "bar"] (Just metadata) (Just ["1", "2"])
      identifiers `shouldBe` ["1", "2"]
      entries <- readIORef (storeEntries store)
      fmap entryText (Map.lookup "1" entries) `shouldBe` Just "foo"
      fmap entryMetadata (Map.lookup "1" entries) `shouldBe` Just (metadata !! 0)
      fmap entryText (Map.lookup "2" entries) `shouldBe` Just "bar"
      fmap entryMetadata (Map.lookup "2" entries) `shouldBe` Just (metadata !! 1)
      built <- fromTexts model ["foo", "bar", "baz"] Nothing (Just ["1", "2", "3"])
      builtEntries <- readIORef (storeEntries built)
      Map.keys builtEntries `shouldBe` ["1", "2", "3"]
      map (fmap entryText . (`Map.lookup` builtEntries)) ["1", "2", "3"]
        `shouldBe` [Just "foo", Just "bar", Just "baz"]
      map (fmap entryMetadata . (`Map.lookup` builtEntries)) ["1", "2", "3"]
        `shouldBe` [Just Map.empty, Just Map.empty, Just Map.empty]

    it "refuses one identifier for two texts and changes nothing" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      _ <- addDocuments store [Document (Just "kept") "kept" Map.empty] Nothing
      before <- readIORef (storeEntries store)
      addTexts store ["foo", "bar"] Nothing (Just ["1"])
        `shouldThrow` (== StoreIdCountMismatch 1 2)
      after <- readIORef (storeEntries store)
      after `shouldBe` before

    it "refuses one metadata object for two texts and changes nothing" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      _ <- addDocuments store [Document (Just "kept") "kept" Map.empty] Nothing
      before <- readIORef (storeEntries store)
      addTexts store ["foo", "bar"] (Just [Map.empty]) Nothing
        `shouldThrow` (== StoreMetadataCountMismatch 1 2)
      after <- readIORef (storeEntries store)
      after `shouldBe` before

    it "refuses a model that returns one vector for two texts with StoreVectorCountMismatch" $ do
      let oneVectorModel =
            Embeddings
              { embedDocuments = \_ -> pure [[0, 0, 0]]
              , embedQuery = \_ -> pure [0, 0, 0]
              }
      store <- newInMemoryVectorStore oneVectorModel
      _ <- addDocuments store [Document (Just "kept") "kept" Map.empty] Nothing
      before <- readIORef (storeEntries store)
      addTexts store ["foo", "bar"] Nothing (Just ["1", "2"])
        `shouldThrow` (== StoreVectorCountMismatch 1 2)
      after <- readIORef (storeEntries store)
      after `shouldBe` before

  describe "Delete by identifier" $ do
    it "deletes 3 and leaves 1 and 2, and ignores 999" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      _ <- addTexts store ["foo", "bar", "baz"] Nothing (Just ["1", "2", "3"])
      deleteByIds store (Just ["3"])
      entries <- readIORef (storeEntries store)
      Map.keys entries `shouldBe` ["1", "2"]
      fmap entryText (Map.lookup "1" entries) `shouldBe` Just "foo"
      fmap entryText (Map.lookup "2" entries) `shouldBe` Just "bar"
      before <- readIORef (storeEntries store)
      deleteByIds store (Just ["999"])
      after <- readIORef (storeEntries store)
      after `shouldBe` before

    it "leaves the store unchanged for no identifier list and for an empty list" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      _ <- addTexts store ["foo", "bar", "baz"] Nothing (Just ["1", "2", "3"])
      before <- readIORef (storeEntries store)
      deleteByIds store Nothing
      afterNoList <- readIORef (storeEntries store)
      afterNoList `shouldBe` before
      deleteByIds store (Just [])
      afterEmptyList <- readIORef (storeEntries store)
      afterEmptyList `shouldBe` before
  describe "Get documents by identifier" $ do
    it "returns foo for 1 and baz for 3 with their metadata and nothing for 5" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      let metadata = Map.fromList [("metadata", Aeson.String "value")]
      store <- newInMemoryVectorStore model
      _ <-
        addDocuments
          store
          [ Document (Just "1") "foo" metadata
          , Document (Just "2") "bar" Map.empty
          , Document (Just "3") "baz" Map.empty
          ]
          Nothing
      documents <- getByIds store ["1", "3", "5"]
      documents
        `shouldBe` [ Document (Just "1") "foo" metadata
                   , Document (Just "3") "baz" Map.empty
                   ]

    it "returns a duplicated identifier twice" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      _ <- addDocuments store [Document (Just "1") "foo" Map.empty] Nothing
      documents <- getByIds store ["1", "1"]
      documents
        `shouldBe` [ Document (Just "1") "foo" Map.empty
                   , Document (Just "1") "foo" Map.empty
                   ]
  describe "Similarity search" $ do
    it "calls the query operation exactly once for a text search" $ do
      calls <- newIORef (0 :: Int)
      let model =
            Embeddings
              { embedDocuments = \texts -> pure (replicate (length texts) [1, 0])
              , embedQuery = \_ -> do
                  atomicModifyIORef' calls (\count -> (count + 1, ()))
                  pure [1, 0]
              }
      store <- newInMemoryVectorStore model
      _ <- addTexts store ["foo", "bar"] Nothing (Just ["1", "2"])
      _ <- similaritySearch store "foo" 1 Nothing
      readIORef calls >>= \count -> count `shouldBe` 1
      writeIORef calls 0
      _ <- similaritySearchWithScore store "foo" 1 Nothing
      readIORef calls >>= \count -> count `shouldBe` 1

    it "searches by vector and returns foo when the query operation throws" $ do
      let documentModel = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
          failingModel =
            Embeddings
              { embedDocuments = embedDocuments documentModel
              , embedQuery = \_ -> throwIO (userError "the query operation must not be called")
              }
      store <-
        fromTexts failingModel ["foo", "bar", "baz"] Nothing (Just ["1", "2", "3"])
      queryVector <- embedQuery documentModel "foo"
      results <- similaritySearchByVector store queryVector 1 Nothing
      map documentContent results `shouldBe` ["foo"]

    it "returns foo first for query foo with k 1" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <-
        fromTexts model ["foo", "bar", "baz"] Nothing (Just ["1", "2", "3"])
      results <- similaritySearch store "foo" 1 Nothing
      map documentContent results `shouldBe` ["foo"]

    it "returns all three documents in descending score order for k 10 with foo first" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <-
        fromTexts model ["foo", "bar", "baz"] Nothing (Just ["1", "2", "3"])
      results <- similaritySearch store "foo" 10 Nothing
      map documentContent results `shouldBe` ["foo", "bar", "baz"]

    it "returns nothing from an empty store" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      results <- similaritySearch store "foo" 4 Nothing
      results `shouldBe` []
  describe "Similarity search with scores" $ do
    it "filters before scoring, sorts by descending score and breaks a tie by ascending identifier" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 2)
          kept = Map.fromList [("keep", Aeson.Bool True)]
          filteredOut = Map.fromList [("keep", Aeson.Bool False)]
          entries =
            Map.fromList
              [ ("a", VectorEntry "a" [1, 0] "alpha" kept)
              , ("b", VectorEntry "b" [1, 0] "beta" kept)
              , ("c", VectorEntry "c" [0, 1] "gamma" kept)
              , ("d", VectorEntry "d" [-1, 0] "delta" kept)
              , ("e", VectorEntry "e" [1, 0] "excluded" filteredOut)
              ]
      store <- newInMemoryVectorStore model
      writeIORef (storeEntries store) entries
      results <-
        similaritySearchWithScoreByVector
          store
          [1, 0]
          3
          ( Just
              ( \document ->
                  Map.lookup "keep" (documentMetadata document)
                    == Just (Aeson.Bool True)
              )
          )
      results
        `shouldBe` [ (Document (Just "a") "alpha" kept, 1)
                   , (Document (Just "b") "beta" kept, 1)
                   , (Document (Just "c") "gamma" kept, 0)
                   ]

    it "scores foo 1 and gives a first score greater than the second for bar with k 2" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <-
        fromTexts model ["foo", "bar", "baz"] Nothing (Just ["1", "2", "3"])
      fooResults <- similaritySearchWithScore store "foo" 1 Nothing
      case fooResults of
        [(fooDocument, fooScore)] -> do
          documentContent fooDocument `shouldBe` "foo"
          fooScore `shouldBe` 1
        _ -> expectationFailure "expected exactly one scored result for foo"
      barResults <- similaritySearchWithScore store "bar" 2 Nothing
      case barResults of
        [(firstDocument, firstScore), (secondDocument, secondScore)] -> do
          documentContent firstDocument `shouldBe` "bar"
          firstScore `shouldBe` 1
          firstScore `shouldSatisfy` (> secondScore)
          documentContent secondDocument `shouldBe` "foo"
        _ -> expectationFailure "expected exactly two scored results for bar"
  describe "Filtering a search" $ do
    it "keeps foo with metadata id 1 for query fee" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
          metadata =
            [ Map.fromList [("id", Aeson.Number 1)]
            , Map.fromList [("id", Aeson.Number 2)]
            ]
      store <- newInMemoryVectorStore model
      _ <- addTexts store ["foo", "bar"] (Just metadata) (Just ["1", "2"])
      results <-
        similaritySearch
          store
          "fee"
          4
          ( Just
              ( \document ->
                  Map.lookup "id" (documentMetadata document)
                    == Just (Aeson.Number 1)
              )
          )
      results `shouldBe` [Document (Just "1") "foo" (metadata !! 0)]

    it "returns nothing for metadata id 3" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
          metadata =
            [ Map.fromList [("id", Aeson.Number 1)]
            , Map.fromList [("id", Aeson.Number 2)]
            ]
      store <- newInMemoryVectorStore model
      _ <- addTexts store ["foo", "bar"] (Just metadata) (Just ["1", "2"])
      results <-
        similaritySearch
          store
          "fee"
          4
          ( Just
              ( \document ->
                  Map.lookup "id" (documentMetadata document)
                    == Just (Aeson.Number 3)
              )
          )
      results `shouldBe` []

    it "returns second document for id doc_2 and doc_1 plus doc_3 for the set" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <-
        fromTexts
          model
          ["first document", "second document", "third document"]
          Nothing
          (Just ["doc_1", "doc_2", "doc_3"])
      byIdentifier <-
        similaritySearch
          store
          "document"
          4
          (Just (\document -> documentId document == Just "doc_2"))
      byIdentifier
        `shouldBe` [Document (Just "doc_2") "second document" Map.empty]
      bySet <-
        similaritySearch
          store
          "document"
          4
          ( Just
              ( \document ->
                  maybe
                    False
                    (`elem` ["doc_1", "doc_3"])
                    (documentId document)
              )
          )
      bySet
        `shouldMatchList` [ Document (Just "doc_1") "first document" Map.empty
                          , Document (Just "doc_3") "third document" Map.empty
                          ]
  describe "Maximal marginal relevance search" $ do
    it "returns the MMR documents in selection order and not in score order" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 2)
          entries =
            Map.fromList
              [ ("1", VectorEntry "1" [1, 0] "alpha" Map.empty)
              , ("2", VectorEntry "2" [1, 0] "beta" Map.empty)
              , ("3", VectorEntry "3" [0, 1] "gamma" Map.empty)
              ]
      store <- newInMemoryVectorStore model
      writeIORef (storeEntries store) entries
      results <-
        maxMarginalRelevanceSearchByVector store [1, 0] 3 20 0.1 Nothing
      map documentContent results `shouldBe` ["alpha", "gamma", "beta"]

    it "pins the stub vectors [[1,0],[1,0],[0,1]] to the index order 0, 2, 1" $ do
      let model =
            Embeddings
              { embedDocuments = \texts ->
                  pure (take (length texts) [[1, 0], [1, 0], [0, 1]])
              , embedQuery = \_ -> pure [1, 0]
              }
      store <-
        fromTexts
          model
          ["index 0", "index 1", "index 2"]
          Nothing
          (Just ["0", "1", "2"])
      results <- maxMarginalRelevanceSearch store "stub query" 3 20 0.1 Nothing
      map documentId results `shouldBe` [Just "0", Just "2", Just "1"]
      map documentContent results `shouldBe` ["index 0", "index 2", "index 1"]

    it "searches by text and returns the same selection order as the vector search" $ do
      let model =
            Embeddings
              { embedDocuments = \texts -> pure (replicate (length texts) [1, 0])
              , embedQuery = \_ -> pure [1, 0]
              }
          entries =
            Map.fromList
              [ ("1", VectorEntry "1" [1, 0] "alpha" Map.empty)
              , ("2", VectorEntry "2" [1, 0] "beta" Map.empty)
              , ("3", VectorEntry "3" [0, 1] "gamma" Map.empty)
              ]
      store <- newInMemoryVectorStore model
      writeIORef (storeEntries store) entries
      byVector <-
        maxMarginalRelevanceSearchByVector store [1, 0] 3 20 0.1 Nothing
      byText <- maxMarginalRelevanceSearch store "ignored" 3 20 0.1 Nothing
      map documentId byText `shouldBe` map documentId byVector
      map documentContent byText `shouldBe` ["alpha", "gamma", "beta"]

    it "prefetches only the best fetch-k candidates before selecting" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 2)
          entries =
            Map.fromList
              [ ("1", VectorEntry "1" [1, 0] "alpha" Map.empty)
              , ("2", VectorEntry "2" [1, 0] "beta" Map.empty)
              , ("3", VectorEntry "3" [0, 1] "gamma" Map.empty)
              ]
      store <- newInMemoryVectorStore model
      writeIORef (storeEntries store) entries
      results <-
        maxMarginalRelevanceSearchByVector store [1, 0] 3 2 0.5 Nothing
      map documentId results `shouldBe` [Just "1", Just "2"]

    it "applies the filter during the MMR prefetch so a filtered document is never selected" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 2)
          entries =
            Map.fromList
              [ ("1", VectorEntry "1" [1, 0] "alpha" Map.empty)
              , ("2", VectorEntry "2" [1, 0] "beta" Map.empty)
              , ("3", VectorEntry "3" [0, 1] "gamma" Map.empty)
              ]
      store <- newInMemoryVectorStore model
      writeIORef (storeEntries store) entries
      results <-
        maxMarginalRelevanceSearchByVector
          store
          [1, 0]
          3
          20
          0.1
          (Just (\document -> documentId document /= Just "1"))
      map documentContent results `shouldBe` ["beta", "gamma"]

    it "returns four documents with foo first and not foo second for k 10 and lambda 0.1" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 6)
      store <- fromTexts model ["foo", "foo", "fou", "foy"] Nothing Nothing
      results <- maxMarginalRelevanceSearch store "foo" 10 20 0.1 Nothing
      map documentContent results `shouldMatchList` ["foo", "foo", "fou", "foy"]
      case map documentContent results of
        firstText : secondText : _ -> do
          firstText `shouldBe` "foo"
          secondText `shouldSatisfy` (/= "foo")
        _ -> expectationFailure "expected four documents"

    it "returns nothing for k 0" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 6)
      store <- fromTexts model ["foo", "foo", "fou", "foy"] Nothing Nothing
      results <- maxMarginalRelevanceSearch store "foo" 0 20 0.1 Nothing
      results `shouldBe` []
  describe "Saving and loading the store" $ do
    it "writes a JSON object keyed by identifier with id, vector, text and metadata" $
      withTempDirectory $ \directory -> do
        let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
            metadata = Map.fromList [("metadata", Aeson.String "value")]
            path = directory <> "/store.json"
        store <- newInMemoryVectorStore model
        _ <- addDocuments store [Document (Just "1") "hello" metadata] Nothing
        dumpStore path store
        entries <- readIORef (storeEntries store)
        case Map.lookup "1" entries of
          Nothing -> expectationFailure "the store lost the entry at identifier 1"
          Just entry -> do
            let expectedEntry =
                  object
                    [ "id" .= entryId entry
                    , "vector" .= entryVector entry
                    , "text" .= entryText entry
                    , "metadata" .= entryMetadata entry
                    ]
                expectedStore = object ["1" .= expectedEntry]
            parsed <- Aeson.eitherDecodeFileStrict path
            parsed `shouldBe` Right expectedStore

    it "creates a missing parent directory for the dump" $
      withTempDirectory $ \directory -> do
        let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
            path = directory <> "/missing/parent/store.json"
        store <- newInMemoryVectorStore model
        _ <- addDocuments store [Document (Just "1") "hello" Map.empty] Nothing
        dumpStore path store
        exists <- doesFileExist path
        exists `shouldBe` True
        parsed <- Aeson.eitherDecodeFileStrict path
        case parsed :: Either String Aeson.Value of
          Right (Aeson.Object _) -> pure ()
          Right _ -> expectationFailure "the dump is not a JSON object"
          Left err -> expectationFailure ("the dump is not valid JSON: " <> err)

    it "round-trips foo, bar, baz and returns the same first search result for foo" $
      withTempDirectory $ \directory -> do
        let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 6)
            path = directory <> "/store.json"
        store <- fromTexts model ["foo", "bar", "baz"] Nothing (Just ["1", "2", "3"])
        expected <- similaritySearch store "foo" 1 Nothing
        dumpStore path store
        loaded <- loadStore path model
        actual <- similaritySearch loaded "foo" 1 Nothing
        actual `shouldBe` expected
        map documentContent actual `shouldBe` ["foo"]

    it "loads a saved store with a failing document operation and reads a document by identifier" $
      withTempDirectory $ \directory -> do
        let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 6)
            failingModel =
              Embeddings
                { embedDocuments = \_ -> throwIO (userError "the document operation must not be called")
                , embedQuery = \_ -> throwIO (userError "the query operation must not be called")
                }
            path = directory <> "/store.json"
        store <- fromTexts model ["foo", "bar", "baz"] Nothing (Just ["1", "2", "3"])
        dumpStore path store
        loaded <- loadStore path failingModel
        documents <- getByIds loaded ["1", "3"]
        documents
          `shouldBe` [ Document (Just "1") "foo" Map.empty
                     , Document (Just "3") "baz" Map.empty
                     ]

    it "throws StoreJsonError or StoreLoadError on a malformed file and leaves no partial store" $
      withTempDirectory $ \directory -> do
        let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
            path = directory <> "/malformed.json"
        LazyByteString.writeFile path "{ this is not valid JSON"
        loadStore path model `shouldThrow` isStoreJsonOrLoadError

    it "throws StoreJsonError or StoreLoadError on a wrong-shaped file and leaves no partial store" $
      withTempDirectory $ \directory -> do
        let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
            path = directory <> "/wrong-shape.json"
            wrongShape =
              object
                [ "1" .= object
                    [ "id" .= ("1" :: Text.Text)
                    , "vector" .= ([0.1, 0.2, 0.3] :: [Double])
                    , "text" .= ("hello" :: Text.Text)
                    , "metadata" .= (Map.empty :: Map.Map Text.Text Aeson.Value)
                    ]
                , "2" .= object
                    [ "id" .= ("2" :: Text.Text)
                    , "text" .= ("broken" :: Text.Text)
                    ]
                ]
        LazyByteString.writeFile path (Aeson.encode wrongShape)
        loadStore path model `shouldThrow` isStoreJsonOrLoadError

    it "builds, saves, loads, filters and runs MMR over the same documents" $
      withTempDirectory $ \directory -> do
        let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 6)
            keptMetadata = Map.fromList [("group", Aeson.String "kept")]
            droppedMetadata = Map.fromList [("group", Aeson.String "dropped")]
            expectedDocuments =
              [ Document (Just "1") "foo" keptMetadata
              , Document (Just "2") "bar" keptMetadata
              , Document (Just "3") "baz" keptMetadata
              ]
            keptFilter document =
              Map.lookup "group" (documentMetadata document)
                == Just (Aeson.String "kept")
            path = directory <> "/integration/store.json"
            identifierList = ["1", "2", "3"]
        store <- newInMemoryVectorStore model
        _ <-
          addDocuments
            store
            (expectedDocuments ++ [Document (Just "4") "qux" droppedMetadata])
            Nothing
        builtDocuments <- getByIds store identifierList
        dumpStore path store
        loaded <- loadStore path model
        loadedDocuments <- getByIds loaded identifierList
        builtSearch <- similaritySearch store "foo" 10 (Just keptFilter)
        loadedSearch <- similaritySearch loaded "foo" 10 (Just keptFilter)
        builtMmr <-
          maxMarginalRelevanceSearch store "foo" 10 20 0.5 (Just keptFilter)
        loadedMmr <-
          maxMarginalRelevanceSearch loaded "foo" 10 20 0.5 (Just keptFilter)
        loadedDocuments `shouldBe` builtDocuments
        builtDocuments `shouldMatchList` expectedDocuments
        loadedSearch `shouldBe` builtSearch
        builtSearch `shouldMatchList` expectedDocuments
        loadedMmr `shouldBe` builtMmr
        builtMmr `shouldMatchList` expectedDocuments
