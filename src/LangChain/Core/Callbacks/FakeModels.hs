-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The fake chat models for tests, exposed as public test support.
--
-- This module ports @libs/core/langchain_core/language_models/fake_chat_models.py@
-- of @langchain-core@ 1.8.6. Every fake model is a 'ChatModel' value whose
-- responses are a list consumed in order and wrapping back to the first after
-- the last. A message-list model cycles through its messages; a string-list
-- model cycles through its texts, streams their characters and can fail at a
-- configured chunk number; the simple model answers @fake response@; the
-- generic model consumes an IO message producer and splits a streamed AI
-- message on whitespace while keeping the whitespace, reporting every piece
-- through the run manager's new-token event and marking the last piece; and the
-- parrot model returns the last input message and refuses an empty message
-- list. The models need no network, provider client or tokenizer.
module LangChain.Core.Callbacks.FakeModels
  ( FakeListChatModelError
    -- ^ The failure raised by a fake list model at a chosen streamed piece.
  , FakeListModelOptions (..)
    -- ^ The delay and the failure piece of a fake list model stream.
  , defaultFakeListModelOptions
    -- ^ The stream options with no delay and no failure.
  , FakeMessagesListModel
    -- ^ A fake model holding a list of messages.
  , FakeMessagesListModelOptions (..)
    -- ^ The delay of a fake messages list model call.
  , defaultFakeMessagesListModelOptions
    -- ^ The message-list options with no delay.
  , newFakeMessagesListModel
    -- ^ Build a fake model that cycles through a message list.
  , newFakeMessagesListModelWith
    -- ^ Build a fake model that cycles through a message list with options.
  , FakeListModel
    -- ^ A fake model holding a list of texts.
  , newFakeListModel
    -- ^ Build a fake model that cycles through a text list and can stream it.
  , newFakeListModelWith
    -- ^ Build a fake list model with a configured stream delay and failure.
  , FakeChatModel
    -- ^ The fake model that always answers @fake response@.
  , fakeChatModel
    -- ^ The constant fake chat model.
  , GenericFakeChatModel
    -- ^ A fake model that consumes an IO message producer.
  , genericFakeChatModel
    -- ^ Build a fake model from an IO message producer.
  , ParrotFakeChatModel
    -- ^ The fake model that returns the last input message.
  , parrotFakeChatModel
    -- ^ The constant parrot fake chat model.
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, throwIO)
import Data.Char (isSpace)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.LanguageModels.ChatModels
  ( ChatModel (..)
  , GenerateRequest (..)
  , defaultChatModel
  , simpleChatModel
  )
import LangChain.Core.Messages
  ( AIMessage (..)
  , AIMessageChunk (..)
  , ChunkPosition (..)
  , Content (..)
  , Message (..)
  , MessageChunk (..)
  , aiMessage
  , aiMessageChunk
  , messageContent
  )
import LangChain.Core.Outputs.ChatGeneration
  ( ChatGenerationChunk (..)
  , chatGeneration
  )
import LangChain.Core.Outputs.ChatResult (ChatResult (..))
import System.IO.Unsafe (unsafeInterleaveIO)

-- | The failure of a fake list model.
--
-- The Python @FakeListChatModelError@ carries no message; a call raises it when
-- the configured streamed piece number is reached.
data FakeListChatModelError = FakeListChatModelError
  deriving stock (Eq, Show)

-- | A fake stream failure can abort a call.
instance Exception FakeListChatModelError

-- | The options of a fake list model stream.
--
-- A delay runs before each piece, following the Python @sleep@ field. The
-- failure index is zero-based: when it names a piece, the delay of that piece
-- runs and then 'FakeListChatModelError' is raised before the piece is
-- delivered, so the pieces before it were already delivered.
data FakeListModelOptions = FakeListModelOptions
  { fakeListSleep :: !(Maybe Double)
  -- ^ The delay before every streamed piece, in seconds.
  , fakeListErrorOnChunkNumber :: !(Maybe Int)
  -- ^ The zero-based index of the streamed piece that fails the call.
  }
  deriving stock (Eq, Show)

-- | The stream options with no delay and no failure.
defaultFakeListModelOptions :: FakeListModelOptions
defaultFakeListModelOptions = FakeListModelOptions Nothing Nothing

-- | A fake model holding a list of messages.
type FakeMessagesListModel = ChatModel

-- | The options of a fake messages list model call.
--
-- A delay runs before each call, following the Python @sleep@ field.
data FakeMessagesListModelOptions = FakeMessagesListModelOptions
  { fakeMessagesListSleep :: !(Maybe Double)
  -- ^ The delay before every call, in seconds.
  }
  deriving stock (Eq, Show)

-- | The message-list options with no delay.
defaultFakeMessagesListModelOptions :: FakeMessagesListModelOptions
defaultFakeMessagesListModelOptions = FakeMessagesListModelOptions Nothing

-- | Build a fake model that cycles through a message list.
--
-- Every call returns the current response and advances the cursor, wrapping
-- back to the first response after the last. It uses
-- 'defaultFakeMessagesListModelOptions': no delay.
newFakeMessagesListModel :: [Message] -> IO FakeMessagesListModel
newFakeMessagesListModel = newFakeMessagesListModelWith defaultFakeMessagesListModelOptions

-- | Build a fake model that cycles through a message list with options.
--
-- Every call waits for the delay of 'fakeMessagesListSleep' when one is set,
-- returns the current response and advances the cursor, wrapping back to the
-- first response after the last.
newFakeMessagesListModelWith ::
  FakeMessagesListModelOptions ->
  [Message] ->
  IO FakeMessagesListModel
newFakeMessagesListModelWith options responses = do
  position <- newIORef 0
  pure $
    simpleChatModel "fake-messages-list-chat-model" $ \_ -> do
      case fakeMessagesListSleep options of
        Nothing -> pure ()
        Just seconds -> threadDelay (max 0 (round (seconds * 1.0e6)))
      nextResponse position responses

-- | A fake model holding a list of texts.
type FakeListModel = ChatModel

-- | Build a fake model that cycles through a text list and can stream it.
--
-- The generation operation returns the current response as one assistant
-- message. The stream operation splits the response into its characters and
-- marks the last character as 'ChunkPositionLast'. It uses
-- 'defaultFakeListModelOptions': no delay and no failure.
newFakeListModel :: [Text] -> IO FakeListModel
newFakeListModel = newFakeListModelWith defaultFakeListModelOptions

-- | Build a fake list model with a configured stream delay and failure.
--
-- The model cycles through its responses in order and wraps back to the first.
-- The stream operation splits the current response into its characters, runs
-- the delay of 'fakeListSleep' before every piece, marks the last piece as
-- 'ChunkPositionLast' and raises 'FakeListChatModelError' at the piece named by
-- 'fakeListErrorOnChunkNumber', after the pieces before it were delivered.
newFakeListModelWith :: FakeListModelOptions -> [Text] -> IO FakeListModel
newFakeListModelWith options responses = do
  position <- newIORef 0
  let nextText = nextResponse position responses
      model =
        ( simpleChatModel "fake-list-chat-model" $ \_ -> do
            text <- nextText
            pure (AI (aiMessage (TextContent text)))
        )
          { chatModelStream =
              Just $ \_ -> do
                text <- nextText
                streamTextWithOptions options text
          }
  pure model

-- | The fake model that always answers @fake response@.
type FakeChatModel = ChatModel

-- | The constant fake chat model.
fakeChatModel :: FakeChatModel
fakeChatModel =
  simpleChatModel "fake-chat-model" $ \_ ->
    pure (AI (aiMessage (TextContent "fake response")))

-- | A fake model that consumes an IO message producer.
type GenericFakeChatModel = ChatModel

-- | Build a fake model from an IO message producer.
--
-- Every generation consumes the next message from the producer. Streaming
-- consumes one message and splits its text on whitespace, keeping the
-- whitespace pieces, marks the last piece as 'ChunkPositionLast' and reports
-- each piece through the run manager's new-token event when the stream runs
-- through 'LangChain.Core.LanguageModels.ChatModels.streamChatModel'.
genericFakeChatModel :: IO Message -> GenericFakeChatModel
genericFakeChatModel nextMessage =
  (simpleChatModel "generic-fake-chat-model" (\_ -> nextMessage))
    { chatModelStream =
        Just $ \_ -> do
          message <- nextMessage
          case message of
            AI assistant -> streamMessage assistant
            _ -> throwIO (userError "Expected invoke to return an AIMessage")
    }

-- | The fake model that returns the last input message.
type ParrotFakeChatModel = ChatModel

-- | The constant parrot fake chat model.
--
-- The generation operation returns the last message of the request and fails
-- when the message list is empty.
parrotFakeChatModel :: ParrotFakeChatModel
parrotFakeChatModel =
  defaultChatModel "parrot-fake-chat-model" $ \request ->
    case reverse (generateMessages request) of
      [] -> throwIO (userError "messages list cannot be empty.")
      (message : _) ->
        pure
          ChatResult
            { chatResultGenerations = [chatGeneration message Nothing]
            , chatResultOutput = Nothing
            }

-- | Return the current response and advance the cycling cursor.
nextResponse :: IORef Int -> [a] -> IO a
nextResponse position responses =
  case responses of
    [] -> throwIO (userError "the fake model has no response")
    _ -> do
      index <- readIORef position
      let bounded = index `mod` length responses
      writeIORef position ((bounded + 1) `mod` length responses)
      pure (responses !! bounded)

-- | Split one response into its character chunks.
streamText :: Text -> [ChatGenerationChunk]
streamText text =
  let characters = Text.unpack text
      total = length characters
   in [ chunkAt index total (Text.singleton character)
      | (index, character) <- zip [0 ..] characters
      ]

-- | Split one response into its character chunks with the stream options.
--
-- The returned list is lazy: the delay of a piece runs when that piece is
-- forced, so a consumer that stops early only waits for the pieces it
-- consumed. The delay runs before the failure check, following the Python
-- loop, and the failure piece is not delivered.
streamTextWithOptions :: FakeListModelOptions -> Text -> IO [ChatGenerationChunk]
streamTextWithOptions options text = go 0 (streamText text)
  where
    go _ [] = pure []
    go index (chunk : rest) = do
      case fakeListSleep options of
        Nothing -> pure ()
        Just seconds -> threadDelay (max 0 (round (seconds * 1.0e6)))
      if fakeListErrorOnChunkNumber options == Just index
        then throwIO FakeListChatModelError
        else do
          remaining <- unsafeInterleaveIO (go (index + 1) rest)
          pure (chunk : remaining)

-- | Split one assistant message on whitespace and keep the separators.
streamMessage :: AIMessage -> IO [ChatGenerationChunk]
streamMessage assistant =
  case messageContent (AI assistant) of
    TextContent text ->
      let pieces = splitKeepingWhitespace text
          total = length pieces
       in pure
            [ chunkAt index total piece
            | (index, piece) <- zip [0 ..] pieces
            ]
    BlockContent _ -> throwIO (userError "Expected content to be a string.")

-- | Build one streamed chunk of a response.
chunkAt :: Int -> Int -> Text -> ChatGenerationChunk
chunkAt index total piece =
  let message =
        (aiMessageChunk (TextContent piece))
          { aiChunkPosition =
              if index == total - 1
                then Just ChunkPositionLast
                else Nothing
          }
   in ChatGenerationChunk
        { chatGenerationChunkMessage = AIChunk message
        , chatGenerationChunkInfo = Nothing
        }

-- | Split a text on whitespace while keeping every whitespace character.
splitKeepingWhitespace :: Text -> [Text]
splitKeepingWhitespace text =
  case Text.uncons text of
    Nothing -> []
    Just (character, rest)
      | isSpace character ->
          Text.singleton character : splitKeepingWhitespace rest
      | otherwise ->
          let (word, remaining) = Text.span (not . isSpace) text
           in word : splitKeepingWhitespace remaining
