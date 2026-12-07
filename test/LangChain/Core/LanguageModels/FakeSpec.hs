module LangChain.Core.LanguageModels.FakeSpec (spec) where

import Control.Monad (forM)
import Data.Proxy (Proxy (..))
import LangChain.Core.LanguageModels.ChatModels
  ( ModelInput (..)
  , defaultCallOptions
  , invokeChatModel
  )
import LangChain.Core.LanguageModels.Fake
  ( FakeChatModel
  , FakeListChatModelError
  , FakeListModel
  , FakeMessagesListModel
  , GenericFakeChatModel
  , ParrotFakeChatModel
  , fakeChatModel
  , genericFakeChatModel
  , newFakeListModel
  , newFakeMessagesListModel
  , parrotFakeChatModel
  )
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , aiMessage
  , messageText
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | The tests of the fake chat models and their re-export.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Fake" $ do
  it "returns a, b, a for three invocations of a fake holding a and b" $ do
    model <- newFakeListModel ["a", "b"]
    messages <- forM [1 .. 3 :: Int] $ \_ ->
      invokeChatModel model (ModelText "hello") defaultCallOptions
    map messageText messages `shouldBe` ["a", "b", "a"]

  it "re-exports every fake name through the LanguageModels.Fake module" $ do
    let witnesses =
          ( Proxy :: Proxy FakeMessagesListModel
          , Proxy :: Proxy FakeListModel
          , Proxy :: Proxy FakeChatModel
          , Proxy :: Proxy GenericFakeChatModel
          , Proxy :: Proxy ParrotFakeChatModel
          , Proxy :: Proxy FakeListChatModelError
          )
    witnesses `shouldSatisfy` const True

    messagesModel <-
      newFakeMessagesListModel [AI (aiMessage (TextContent "message"))]
    messagesMessage <-
      invokeChatModel messagesModel (ModelText "hello") defaultCallOptions
    messageText messagesMessage `shouldBe` "message"

    listModel <- newFakeListModel ["response"]
    listMessage <-
      invokeChatModel listModel (ModelText "hello") defaultCallOptions
    messageText listMessage `shouldBe` "response"

    chatMessage <-
      invokeChatModel fakeChatModel (ModelText "hello") defaultCallOptions
    messageText chatMessage `shouldBe` "fake response"

    let producer = pure (AI (aiMessage (TextContent "generic")))
    genericMessage <-
      invokeChatModel
        (genericFakeChatModel producer)
        (ModelText "hello")
        defaultCallOptions
    messageText genericMessage `shouldBe` "generic"

    parrotMessage <-
      invokeChatModel parrotFakeChatModel (ModelText "hello") defaultCallOptions
    messageText parrotMessage `shouldBe` "hello"
