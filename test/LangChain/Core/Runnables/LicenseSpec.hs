-- | The test that the modules of the runnable layer keep the LangChain notice.
module LangChain.Core.Runnables.LicenseSpec (spec) where

import Control.Monad (forM_)
import Test.Hspec (Spec, describe, it, shouldContain)

spec :: Spec
spec = describe "LangChain.Core.Runnables copyright notices" $
  forM_ portedModules $ \path ->
    it (path <> " carries the langchain-core notice at commit b76f7c3 in its header") $ do
      header <- unlines . take 3 . lines <$> readFile path
      mapM_ (header `shouldContain`) noticeFragments

-- | The modules ported from @langchain_core/runnables@ and @utils/iter.py@.
portedModules :: [FilePath]
portedModules =
  [ "src/LangChain/Core/Runnables.hs"
  , "src/LangChain/Core/Runnables/Base.hs"
  , "src/LangChain/Core/Runnables/Branch.hs"
  , "src/LangChain/Core/Runnables/Fallbacks.hs"
  , "src/LangChain/Core/Runnables/Graph/Ascii.hs"
  , "src/LangChain/Core/Runnables/Graph/Mermaid.hs"
  , "src/LangChain/Core/Runnables/Graph/Types.hs"
  , "src/LangChain/Core/Runnables/History.hs"
  , "src/LangChain/Core/Runnables/Iter.hs"
  , "src/LangChain/Core/Runnables/Node.hs"
  , "src/LangChain/Core/Runnables/Passthrough.hs"
  , "src/LangChain/Core/Runnables/Retry.hs"
  , "src/LangChain/Core/Runnables/Router.hs"
  , "src/LangChain/Core/Runnables/Types.hs"
  , "src/LangChain/Core/Runnables/Utils.hs"
  ]

-- | The fragments of the LangChain copyright notice a module header must carry.
noticeFragments :: [String]
noticeFragments =
  [ "Copyright (c) 2024 LangChain, Inc."
  , "Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3."
  , "MIT License"
  ]
