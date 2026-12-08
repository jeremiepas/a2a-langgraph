module LangChain.Core.Callbacks.FakeModelsSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A string-list model cycles
-- * A configured chunk number fails the stream
-- * A generic model splits on whitespace and reports tokens
-- * A parrot model returns the last message

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import GHC.Clock (getMonotonicTime)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackSpec (..)
  )
import LangChain.Core.Callbacks.Config
  ( RunnableConfig (..)
  , defaultRunnableConfig
  )
import LangChain.Core.Callbacks.FakeModels
  ( FakeListChatModelError
  , FakeListModelOptions (..)
  , FakeMessagesListModelOptions (..)
  , defaultFakeListModelOptions
  , defaultFakeMessagesListModelOptions
  , fakeChatModel
  , genericFakeChatModel
  , newFakeListModel
  , newFakeListModelWith
  , newFakeMessagesListModel
  , newFakeMessagesListModelWith
  , parrotFakeChatModel
  )
import LangChain.Core.Callbacks.TestSupport (recordingHandler)
import LangChain.Core.LanguageModels.ChatModels
  ( CallOptions (..)
  , ChatModel (..)
  , ModelInput (..)
  , batchChatModel
  , defaultCallOptions
  , defaultGenerateRequest
  , invokeChatModel
  , streamChatModel
  )
import LangChain.Core.Messages
  ( AIMessageChunk (..)
  , ChunkPosition (..)
  , Content (..)
  , Message (..)
  , MessageChunk (..)
  , aiMessage
  , humanMessage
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
-- chunks and their configured failure, the generic model's producer, whitespace
-- split, new-token dispatch and last-chunk marker, and the order of a batch.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.FakeModels" $ do
  describe "FakeMessagesListModel" $ do
    it "cycles a message list over two messages as first, second, first" $ do
      model <-
        newFakeMessagesListModel
          [ MessageAI (aiMessage (TextContent "first"))
          , MessageAI (aiMessage (TextContent "second"))
          ]
      messages <- forM [1 .. 3 :: Int] $ \_ ->
        invokeChatModel model (ModelText "hello") defaultCallOptions
      map messageText messages `shouldBe` ["first", "second", "first"]

    it "waits for the optional sleep before every response" $ do
      started <- getMonotonicTime
      model <-
        newFakeMessagesListModelWith
          defaultFakeMessagesListModelOptions {fakeMessagesListSleep = Just 0.05}
          [MessageAI (aiMessage (TextContent "first"))]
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
        `shouldBe` [Nothing, Nothing, Just ChunkLast]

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

  describe "FakeChatModel" $ do
    it "always answers fake response and names itself fake-chat-model" $ do
      message <- invokeChatModel fakeChatModel (ModelText "hello") defaultCallOptions
      messageText message `shouldBe` "fake response"
      chatModelType fakeChatModel `shouldBe` "fake-chat-model"

  describe "GenericFakeChatModel" $ do
    it "returns the next message of its producer" $ do
      messagesRef <-
        newIORef
          [ MessageAI (aiMessage (TextContent "first"))
          , MessageAI (aiMessage (TextContent "second"))
          ]
      let producer =
            atomicModifyIORef' messagesRef $ \case
              (next : rest) -> (rest, next)
              [] -> ([], MessageAI (aiMessage (TextContent "exhausted")))
          model = genericFakeChatModel producer
      messages <- forM [1 .. 2 :: Int] $ \_ ->
        invokeChatModel model (ModelText "hello") defaultCallOptions
      map messageText messages `shouldBe` ["first", "second"]

    it "splits hello world into hello, space and world and marks the last chunk" $ do
      eventsRef <- newIORef []
      let config =
            defaultRunnableConfig
              { rcCallbacks = HandlerList [recordingHandler eventsRef]
              }
          options = defaultCallOptions {callConfig = config}
          producer = pure (MessageAI (aiMessage (TextContent "hello world")))
      chunks <-
        streamChatModel
          (genericFakeChatModel producer)
          (ModelText "hello")
          options
      map messageChunkText chunks `shouldBe` ["hello", " ", "world"]
      map messageChunkPosition chunks
        `shouldBe` [Nothing, Nothing, Just ChunkLast]
      events <- reverse <$> readIORef eventsRef
      let tokens = [token | EvLlmNewToken _ token _ <- events]
      length tokens `shouldBe` length chunks
      tokens `shouldBe` ["hello", " ", "world"]

  describe "ParrotFakeChatModel" $ do
    it "returns the last message two from a parrot model" $ do
      message <-
        invokeChatModel
          parrotFakeChatModel
          ( ModelMessages
              [ MessageHuman (humanMessage (TextContent "one"))
              , MessageHuman (humanMessage (TextContent "two"))
              ]
          )
          defaultCallOptions
      messageText message `shouldBe` "two"

    it "fails when the message list is empty" $ do
      outcome <-
        try (invokeChatModel parrotFakeChatModel (ModelMessages []) defaultCallOptions) ::
          IO (Either SomeException Message)
      case outcome of
        Left failure ->
          "messages list cannot be empty"
            `isInfixOf` displayException failure
            `shouldBe` True
        Right _ ->
          expectationFailure "expected an empty message list to fail"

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
      case messageContent (MessageAI (aiChunkMessage assistant)) of
        TextContent text -> text
        BlockContent _ -> ""
    HumanChunk _ -> ""
    SystemChunk _ -> ""
    ToolChunk _ -> ""
    ChatChunk _ -> ""
    FunctionChunk _ -> ""

-- | The chunk position of one streamed chat generation chunk.
chunkPosition :: ChatGenerationChunk -> Maybe ChunkPosition
chunkPosition chunk =
  case chatGenerationChunkMessage chunk of
    AIChunk assistant -> aiChunkPosition assistant
    HumanChunk _ -> Nothing
    SystemChunk _ -> Nothing
    ToolChunk _ -> Nothing
    ChatChunk _ -> Nothing
    FunctionChunk _ -> Nothing

-- | The text content of one streamed message chunk.
messageChunkText :: MessageChunk -> Text
messageChunkText (AIChunk assistant) =
  case messageContent (MessageAI (aiChunkMessage assistant)) of
    TextContent text -> text
    BlockContent _ -> ""
messageChunkText (HumanChunk _) = ""
messageChunkText (SystemChunk _) = ""
messageChunkText (ToolChunk _) = ""
messageChunkText (ChatChunk _) = ""
messageChunkText (FunctionChunk _) = ""

-- | The chunk position of one streamed message chunk.
messageChunkPosition :: MessageChunk -> Maybe ChunkPosition
messageChunkPosition (AIChunk assistant) = aiChunkPosition assistant
messageChunkPosition (HumanChunk _) = Nothing
messageChunkPosition (SystemChunk _) = Nothing
messageChunkPosition (ToolChunk _) = Nothing
messageChunkPosition (ChatChunk _) = Nothing
messageChunkPosition (FunctionChunk _) = Nothing
