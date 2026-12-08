module LangChain.Core.Callbacks.FakeModelsSpec (spec) where

import Control.Exception (evaluate, try)
import Control.Monad (forM)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import GHC.Clock (getMonotonicTime)
import LangChain.Core.Callbacks.FakeModels
  ( FakeListChatModelError
  , FakeListModelOptions (..)
  , FakeMessagesListModelOptions (..)
  , defaultFakeListModelOptions
  , defaultFakeMessagesListModelOptions
  , newFakeListModel
  , newFakeListModelWith
  , newFakeMessagesListModel
  , newFakeMessagesListModelWith
  )
import LangChain.Core.LanguageModels.ChatModels
  ( ChatModel (..)
  , ModelInput (..)
  , batchChatModel
  , defaultCallOptions
  , defaultGenerateRequest
  , invokeChatModel
  )
import LangChain.Core.Messages
  ( AIMessageChunk (..)
  , ChunkPosition (..)
  , Content (..)
  , Message (..)
  , MessageChunk (..)
  , aiMessage
  , messageContent
  , messageText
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

-- | The tests of the fake chat models: the cycling position of the
-- message-list and string-list models, their optional sleep, the streamed
-- chunks and their configured failure, and the order of a batch.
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

  describe "FakeListModel" $ do
    it "cycles a FakeListModel over a and b as a, b, a" $ do
      model <- newFakeListModel ["a", "b"]
      messages <- forM [1 .. 3 :: Int] $ \_ ->
        invokeChatModel model (ModelText "hello") defaultCallOptions
      map messageText messages `shouldBe` ["a", "b", "a"]

    it "streams abc as a, b, c and marks the last chunk as the last position" $ do
      model <- newFakeListModel ["abc"]
      chunks <- fakeListStreamChunks model
      map chunkText chunks `shouldBe` ["a", "b", "c"]
      map chunkPosition chunks
        `shouldBe` [Nothing, Nothing, Just ChunkPositionLast]

    it "yields a then fails with FakeListChatModelError on chunk 1 of abc" $ do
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
              expectationFailure "expected a second streamed chunk"
            Right (Just _) ->
              expectationFailure
                "expected FakeListChatModelError on chunk 1"
        [] -> expectationFailure "expected at least one streamed chunk"

    it "keeps the batch order without concurrency" $ do
      model <- newFakeListModel ["a", "b", "c"]
      messages <-
        batchChatModel
          model
          [ModelText "first", ModelText "second", ModelText "third"]
          defaultCallOptions
      map messageText messages `shouldBe` ["a", "b", "c"]

-- | Read the provider chunks of a fake list model stream.
fakeListStreamChunks :: ChatModel -> IO [ChatGenerationChunk]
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
      case messageContent (AI (aiChunkMessage assistant)) of
        TextContent text -> text
        BlockContent _ -> ""
    HumanChunk _ -> ""

-- | The chunk position of one streamed chat generation chunk.
chunkPosition :: ChatGenerationChunk -> Maybe ChunkPosition
chunkPosition chunk =
  case chatGenerationChunkMessage chunk of
    AIChunk assistant -> aiChunkPosition assistant
    HumanChunk _ -> Nothing
