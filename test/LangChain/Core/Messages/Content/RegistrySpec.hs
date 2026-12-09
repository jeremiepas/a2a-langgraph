module Test.LangChain.Core.Messages.Content.RegistrySpec (RegistrySpecTest) where

import Test.Hspec (spec)
import Test.Hspec.QuickCheck (quickCheck)

it "answers both translations for the seven providers and omits langchain_v0" :: SpecTest
  where
    main = hspec $ do
      -- placeholder for the actual test scenarios
