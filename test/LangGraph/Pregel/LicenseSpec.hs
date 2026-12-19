module LangGraph.Pregel.LicenseSpec (spec) where

import Control.Monad (forM_)
import Test.Hspec (Spec, describe, it, shouldContain)

-- | The tests that the node-io and task-execution modules and the license keep the LangGraph notice.
spec :: Spec
spec = describe "LangGraph node-io and task-execution copyright notices" $ do
  forM_ nodeModules $ \path ->
    it (path <> " carries the LangGraph notice in its header") $ do
      header <- headerOf path
      mapM_ (header `shouldContain`) noticeFragments
  forM_ taskExecutionModules $ \path ->
    it (path <> " carries the LangGraph notice in its header") $ do
      header <- headerOf path
      mapM_ (header `shouldContain`) noticeFragments
  forM_ pregelLoopModules $ \path ->
    it (path <> " carries the LangGraph notice in its header") $ do
      header <- headerOf path
      mapM_ (header `shouldContain`) noticeFragments
  it "LICENSE keeps the LangGraph notice and the MIT permission text" $ do
    license <- readFile "LICENSE"
    mapM_ (license `shouldContain`) licenseFragments

-- | The modules adapted from the LangGraph node, branch and functional API sources.
nodeModules :: [FilePath]
nodeModules =
  [ "src/LangGraph/Pregel.hs"
  , "src/LangGraph/Pregel/Node.hs"
  , "src/LangGraph/Pregel/Read.hs"
  , "src/LangGraph/Pregel/Write.hs"
  , "src/LangGraph/Pregel/Call.hs"
  , "src/LangGraph/Pregel/Timeout.hs"
  , "src/LangGraph/Graph/Branch.hs"
  , "src/LangGraph/Func.hs"
  ]

-- | The modules adapted from the LangGraph runner, executor, future helpers,
-- scratchpad, managed values and validation sources.
taskExecutionModules :: [FilePath]
taskExecutionModules =
  [ "src/LangGraph/Pregel/Runner.hs"
  , "src/LangGraph/Pregel/Executor.hs"
  , "src/LangGraph/Concurrency.hs"
  , "src/LangGraph/Scratchpad.hs"
  , "src/LangGraph/Managed/Base.hs"
  , "src/LangGraph/Managed/IsLastStep.hs"
  , "src/LangGraph/Pregel/Validate.hs"
  ]

-- | The modules adapted from the LangGraph Pregel loop, step algorithm and public graph operations.
pregelLoopModules :: [FilePath]
pregelLoopModules =
  [ "src/LangGraph/Pregel/Constants.hs"
  , "src/LangGraph/Pregel/IO.hs"
  , "src/LangGraph/Pregel/Algo.hs"
  , "src/LangGraph/Pregel/TaskStatus.hs"
  , "src/LangGraph/Pregel/Debug.hs"
  , "src/LangGraph/Pregel/Replay.hs"
  , "src/LangGraph/Pregel/Start.hs"
  , "src/LangGraph/Pregel/Loop.hs"
  , "src/LangGraph/Pregel/Graph.hs"
  ]

-- | The fragments of the LangGraph copyright notice and the MIT permission text a module header must carry.
noticeFragments :: [String]
noticeFragments =
  [ "Copyright (c) 2024 LangChain, Inc."
  , "https://github.com/langchain-ai/langgraph"
  , "commit 3e3dbd4"
  , "MIT License"
  , "Permission is hereby granted, free of charge, to any person obtaining a copy"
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

-- | The header of a module, where its copyright notice lives.
headerOf :: FilePath -> IO String
headerOf path = unlines . take 12 . lines <$> readFile path
