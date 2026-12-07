module LangChain.Core.Embeddings.LicenseSpec (spec) where

import Control.Monad (forM_)
import Test.Hspec (Spec, describe, it, shouldContain)

-- | The tests that the LangChain.Core.Embeddings modules and the license keep the LangChain notice.
spec :: Spec
spec = describe "LangChain.Core.Embeddings copyright notices" $ do
  forM_ portedModules $ \path ->
    it (path <> " carries the LangChain notice in its header") $ do
      header <- headerOf path
      mapM_ (header `shouldContain`) noticeFragments
  it "LICENSE keeps the LangChain notice and the MIT permission text" $ do
    license <- readFile "LICENSE"
    mapM_ (license `shouldContain`) licenseFragments

-- | The modules copied or adapted from the langchain-core embeddings and vector store sources.
portedModules :: [FilePath]
portedModules =
  [ "src/LangChain/Core/Embeddings.hs"
  , "src/LangChain/Core/Embeddings/Fake.hs"
  , "src/LangChain/Core/Embeddings/VectorStore.hs"
  , "src/LangChain/Core/Embeddings/VectorStore/Types.hs"
  , "src/LangChain/Core/Embeddings/VectorStore/InMemory.hs"
  , "src/LangChain/Core/Embeddings/VectorStore/Utils.hs"
  ]

-- | The fragments of the LangChain copyright notice a module header must carry.
noticeFragments :: [String]
noticeFragments =
  [ "Copyright (c) 2024 LangChain, Inc."
  , "https://github.com/langchain-ai/langchain"
  , "commit b76f7c3"
  , "MIT License"
  ]

-- | The fragments of the LangChain notice and the MIT permission text of the license.
licenseFragments :: [String]
licenseFragments =
  [ "MIT License"
  , "Copyright (c) 2026 jeremie de pas"
  , "Copyright (c) 2024 LangChain, Inc."
  , "https://github.com/langchain-ai/langchain"
  , "commit b76f7c3"
  , "Permission is hereby granted, free of charge, to any person obtaining a copy"
  , "The above copyright notice and this permission notice shall be included in all"
  , "THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND"
  , "IN NO EVENT SHALL THE"
  , "AUTHORS OR COPYRIGHT HOLDERS BE LIABLE"
  ]

-- | The first lines of a module, where its copyright notice lives.
headerOf :: FilePath -> IO String
headerOf path = unlines . take 3 . lines <$> readFile path
