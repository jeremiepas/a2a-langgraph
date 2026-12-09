module Test.LangChain.Core.Messages.Content.OpenAISpec (OpenAISpecTest) where

import Test.Hspec (spec)
import Test.Hspec.QuickCheck (quickCheck)

it "translates a Responses message with reasoning, text and tool calls" :: SpecTest
  where
    main = hspec $ do
      -- placeholder for the actual translation scenarios
