module LangChain.Core.LanguageModels.FakeSpec (spec) where

import Control.Exception (evaluate, try)
import Control.Monad (forM)
import Data.Maybe (listToMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Clock (getMonotonicTime)
import LangChain.Core.LanguageModels.ChatModels
  ( AIMessageChunk (..)
  , ChatModel (..)
  , ChunkPosition (..)
  , Content (..)
  , Message (..)
  , MessageChunk (..)
  , ModelInput (..)
  , aiMessage
  , defaultCallOptions
  , defaultGenerateRequest
  , invokeChatModel
  , messageContent
  , messageText
  )
import LangChain.Core.LanguageModels.Fake
  ( FakeChatModel
  , FakeListChatModelError
  , FakeListModel
  , FakeListModelOptions (..)
  , FakeMessagesListModel
  , GenericFakeChatModel
  , ParrotFakeChatModel
  , defaultFakeListModelOptions
  , fakeChatModel
  , genericFakeChatModel
  , newFakeListModel
  , newFakeListModelWith
  , newFakeMessagesListModel
  , parrotFakeChatModel
  )
import LangChain.Core.Outputs.ChatGeneration (ChatGenerationChunk (..))
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
  )

-- | The tests of the fake chat models and their re-export.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Fake" $ do
  it "A list of responses wraps around: returns a, b, a for three invocations of a fake holding a and b" $ do
    model <- newFakeListModel ["a", "b"]
    messages <- forM [1 .. 3 :: Int] $ \_ ->
      invokeChatModel model (ModelText "hello") defaultCallOptions
    map messageText messages `shouldBe` ["a", "b", "a"]

  it "splits the response into pieces, marks the last piece and sleeps before each piece" $ do
    started <- getMonotonicTime
    model <-
      newFakeListModelWith
        defaultFakeListModelOptions {fakeListSleep = Just 0.05}
        ["abc"]
    chunks <- fakeListStreamChunks model
    length chunks `shouldBe` 3
    map chunkText chunks `shouldBe` ["a", "b", "c"]
    map chunkPosition chunks
      `shouldBe` [Nothing, Nothing, Just ChunkLast]
    finished <- getMonotonicTime
    finished - started `shouldSatisfy` (>= 0.10)

  it "A chosen streamed piece fails the call: delivers the first piece then raises FakeListChatModelError on piece one" $ do
    model <-
      newFakeListModelWith
        defaultFakeListModelOptions {fakeListErrorOnChunkNumber = Just 1}
        ["abc"]
    chunks <- fakeListStreamChunks model
    case chunks of
      (first : rest) -> do
        chunkText first `shouldBe` "a"
        outcome <-
          try (evaluate (listToMaybe rest)) ::
            IO (Either FakeListChatModelError (Maybe ChatGenerationChunk))
        case outcome of
          Left _ -> pure ()
          Right Nothing ->
            expectationFailure "expected a second streamed piece"
          Right (Just _) ->
            expectationFailure "expected FakeListChatModelError on piece one"
      [] -> expectationFailure "expected at least one streamed piece"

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
      newFakeMessagesListModel [MessageAI (aiMessage (TextContent "message"))]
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

    let producer = pure (MessageAI (aiMessage (TextContent "generic")))
    genericMessage <-
      invokeChatModel
        (genericFakeChatModel producer)
        (ModelText "hello")
        defaultCallOptions
    messageText genericMessage `shouldBe` "generic"

    parrotMessage <-
      invokeChatModel parrotFakeChatModel (ModelText "hello") defaultCallOptions
    messageText parrotMessage `shouldBe` "hello"

-- | Read the provider chunks of a fake list model stream.
fakeListStreamChunks :: FakeListModel -> IO [ChatGenerationChunk]
fakeListStreamChunks model =
  case chatModelStream model of
    Just stream -> stream defaultGenerateRequest
    Nothing -> do
      expectationFailure "the fake list model has no stream operation"
      pure []

-- | The text content of one streamed chat generation chunk.
chunkText :: ChatGenerationChunk -> Text
chunkText chunk =
  case chatGenerationChunkMessage chunk of
    AIChunk assistant ->
      case messageContent (MessageAI (aiChunkMessage assistant)) of
        TextContent text -> text
        BlockContent _ -> ""
    HumanChunk _ -> ""
    _ -> ""

-- | The chunk position of one streamed chat generation chunk.
chunkPosition :: ChatGenerationChunk -> Maybe ChunkPosition
chunkPosition chunk =
  case chatGenerationChunkMessage chunk of
    AIChunk assistant -> aiChunkPosition assistant
    HumanChunk _ -> Nothing
    _ -> Nothing
