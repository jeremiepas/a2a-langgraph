module LangChain.Core.Callbacks.FakeModelsSpec (spec) where

import Control.Monad (forM)
import GHC.Clock (getMonotonicTime)
import LangChain.Core.Callbacks.FakeModels
  ( FakeMessagesListModelOptions (..)
  , defaultFakeMessagesListModelOptions
  , newFakeMessagesListModel
  , newFakeMessagesListModelWith
  )
import LangChain.Core.LanguageModels.ChatModels
  ( ModelInput (..)
  , defaultCallOptions
  , invokeChatModel
  )
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , aiMessage
  , messageText
  )
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldBe
  , shouldSatisfy
  )

-- | The tests of the fake chat models: the cycling position of the
-- message-list model and its optional sleep.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.FakeModels" $ do
  describe "FakeMessagesListModel" $ do
    it "cycles a message list over two messages as first, second, first" $ do
      model <-
        newFakeMessagesListModel
          [ AI (aiMessage (TextContent "first"))
          , AI (aiMessage (TextContent "second"))
          ]
      messages <- forM [1 .. 3 :: Int] $ \_ ->
        invokeChatModel model (ModelText "hello") defaultCallOptions
      map messageText messages `shouldBe` ["first", "second", "first"]

    it "waits for the optional sleep before every response" $ do
      started <- getMonotonicTime
      model <-
        newFakeMessagesListModelWith
          defaultFakeMessagesListModelOptions {fakeMessagesListSleep = Just 0.05}
          [AI (aiMessage (TextContent "first"))]
      messages <- forM [1 .. 3 :: Int] $ \_ ->
        invokeChatModel model (ModelText "hello") defaultCallOptions
      map messageText messages `shouldBe` ["first", "first", "first"]
      finished <- getMonotonicTime
      finished - started `shouldSatisfy` (>= 0.10)
