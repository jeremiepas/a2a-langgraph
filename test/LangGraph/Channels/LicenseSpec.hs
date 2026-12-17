module LangGraph.Channels.LicenseSpec (spec) where

import Control.Monad (forM_)
import Test.Hspec (Spec, describe, it, shouldContain)

-- | The tests that the channel modules and the license keep the LangGraph notice.
spec :: Spec
spec = describe "LangGraph.Channels copyright notices" $ do
  forM_ channelModules $ \path ->
    it (path <> " carries the LangGraph notice in its header") $ do
      header <- headerOf path
      mapM_ (header `shouldContain`) noticeFragments
  it "LICENSE keeps the LangGraph notice and the MIT permission text" $ do
    license <- readFile "LICENSE"
    mapM_ (license `shouldContain`) licenseFragments

-- | The modules copied or adapted from the LangGraph channels, errors and checkpoint sources.
channelModules :: [FilePath]
channelModules =
  [ "src/LangGraph/Errors.hs"
  , "src/LangGraph/Channels.hs"
  , "src/LangGraph/Channels/Base.hs"
  , "src/LangGraph/Channels/LastValue.hs"
  , "src/LangGraph/Channels/Topic.hs"
  , "src/LangGraph/Channels/BinaryOperatorAggregate.hs"
  , "src/LangGraph/Channels/EphemeralValue.hs"
  , "src/LangGraph/Channels/AnyValue.hs"
  , "src/LangGraph/Channels/UntrackedValue.hs"
  , "src/LangGraph/Channels/NamedBarrierValue.hs"
  , "src/LangGraph/Channels/Delta.hs"
  , "src/LangGraph/Channels/Declare.hs"
  , "src/LangGraph/Channels/Checkpoint.hs"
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
