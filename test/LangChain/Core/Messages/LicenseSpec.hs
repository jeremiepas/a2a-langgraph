module LangChain.Core.Messages.LicenseSpec (spec) where

import Control.Monad (forM_)
import Test.Hspec (Spec, describe, it, shouldContain)

-- | The tests that the content-block modules and the license keep the LangChain notice.
spec :: Spec
spec = describe "LangChain.Core.Messages.Content copyright notices" $ do
  forM_ portedModules $ \path ->
    it (path <> " carries the LangChain notice in its header") $ do
      header <- headerOf path
      mapM_ (header `shouldContain`) noticeFragments
  it "LICENSE keeps both copyrights and the MIT permission text" $ do
    license <- readFile "LICENSE"
    mapM_ (license `shouldContain`) licenseFragments

-- | The content-block modules adapted from langchain-core, including the aggregator.
portedModules :: [FilePath]
portedModules =
  [ "src/LangChain/Core/Messages/Content.hs"
  , "src/LangChain/Core/Messages/Content/Translate.hs"
  , "src/LangChain/Core/Messages/Content/OpenAI.hs"
  , "src/LangChain/Core/Messages/Content/Anthropic.hs"
  , "src/LangChain/Core/Messages/Content/Bedrock.hs"
  , "src/LangChain/Core/Messages/Content/BedrockConverse.hs"
  , "src/LangChain/Core/Messages/Content/GoogleGenAI.hs"
  , "src/LangChain/Core/Messages/Content/GoogleVertexAI.hs"
  , "src/LangChain/Core/Messages/Content/Groq.hs"
  , "src/LangChain/Core/Messages/Content/LangChainV0.hs"
  , "src/LangChain/Core/Messages/Content/Registry.hs"
  , "src/LangChain/Core/Messages/Content/Normalize.hs"
  ]

-- | The fragments of the LangChain copyright notice a module header must carry.
noticeFragments :: [String]
noticeFragments =
  [ "Copyright (c) 2024 LangChain, Inc."
  , "https://github.com/langchain-ai/langchain"
  , "commit b76f7c3"
  , "MIT License"
  ]

-- | The fragments of both copyrights and the MIT permission text of the license.
licenseFragments :: [String]
licenseFragments =
  [ "MIT License"
  , "Copyright (c) 2026 jeremie de pas"
  , "Copyright (c) 2024 LangChain, Inc."
  , "https://github.com/langchain-ai/langchain"
  , "commit b76f7c3"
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
