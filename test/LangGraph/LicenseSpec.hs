module LangGraph.LicenseSpec (spec) where

import Control.Monad (forM_)
import Test.Hspec (Spec, describe, it, shouldContain)

-- | The tests that the serializer and cache modules and the license keep the LangGraph notice.
spec :: Spec
spec = describe "a2a-langgraph copyright notices" $ do
  forM_ portedModules $ \path ->
    it (path <> " carries the LangGraph notice in its header") $ do
      header <- headerOf path
      mapM_ (header `shouldContain`) noticeFragments
  it "LICENSE keeps the LangGraph notice and the MIT permission text" $ do
    license <- readFile "LICENSE"
    mapM_ (license `shouldContain`) licenseFragments

-- | The modules copied or adapted from the LangGraph serializer and cache sources.
portedModules :: [FilePath]
portedModules =
  [ "src/LangGraph/Checkpoint/Serde/Base.hs"
  , "src/LangGraph/Checkpoint/Serde/JsonPlus.hs"
  , "src/LangGraph/Checkpoint/Serde/Allowlist.hs"
  , "src/LangGraph/Checkpoint/Serde/Encrypted.hs"
  , "src/LangGraph/Checkpoint/Serde/EventHooks.hs"
  , "src/LangGraph/Cache/Base.hs"
  , "src/LangGraph/Cache/Memory.hs"
  , "src/LangGraph/Cache/Sqlite.hs"
  ]

-- | The fragments of the LangGraph copyright notice a module header must carry.
noticeFragments :: [String]
noticeFragments =
  [ "Copyright (c) 2024 LangChain, Inc."
  , "https://github.com/langchain-ai/langgraph"
  , "commit 3e3dbd4"
  , "MIT License"
  ]

-- | The fragments of the LangGraph notice and the MIT permission text of the license.
licenseFragments :: [String]
licenseFragments =
  [ "MIT License"
  , "Copyright (c) 2026 jeremie de pas"
  , "Copyright (c) 2024 LangChain, Inc."
  , "https://github.com/langchain-ai/langgraph"
  , "commit 3e3dbd4"
  , "Permission is hereby granted, free of charge, to any person obtaining a copy"
  , "The above copyright notice and this permission notice shall be included in all"
  , "THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND"
  , "IN NO EVENT SHALL THE"
  , "AUTHORS OR COPYRIGHT HOLDERS BE LIABLE"
  ]

-- | The first lines of a module, where its copyright notice lives.
headerOf :: FilePath -> IO String
headerOf path = unlines . take 3 . lines <$> readFile path
