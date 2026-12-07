-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The fake chat models for tests.
--
-- This module ports @libs/core/langchain_core/language_models/fake_chat_models.py@
-- of @langchain-core@ 1.8.6. Every fake model is a 'ChatModel' value whose
-- responses are a list consumed in order and wrapping back to the first after
-- the last. The models need no network, provider client or tokenizer.
module LangChain.Core.Callbacks.FakeModels
  ( FakeListChatModelError
    -- ^ The failure raised by a fake list model at a chosen streamed piece.
  , FakeMessagesListModel
    -- ^ A fake model holding a list of messages.
  , newFakeMessagesListModel
    -- ^ Build a fake model that cycles through a message list.
  , FakeListModel
    -- ^ A fake model holding a list of texts.
  , newFakeListModel
    -- ^ Build a fake model that cycles through a text list and can stream it.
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

-- | The failure of a fake list model.
--
-- The Python @FakeListChatModelError@ carries no message; a call raises it when
-- the configured streamed piece number is reached.
data FakeListChatModelError = FakeListChatModelError
  deriving stock (Eq, Show)

-- | A fake stream failure can abort a call.
instance Exception FakeListChatModelError

-- | A fake model holding a list of messages.
type FakeMessagesListModel = ChatModel

-- | Build a fake model that cycles through a message list.
--
-- Every call returns the current response and advances the cursor, wrapping
-- back to the first response after the last.
newFakeMessagesListModel :: [Message] -> IO FakeMessagesListModel
newFakeMessagesListModel responses = do
  position <- newIORef 0
  pure $
    simpleChatModel "fake-messages-list-chat-model" $ \_ ->
      nextResponse position responses

-- | A fake model holding a list of texts.
type FakeListModel = ChatModel

-- | Build a fake model that cycles through a text list and can stream it.
--
-- The generation operation returns the current response as one assistant
-- message. The stream operation splits the response into its characters and
-- marks the last character as 'ChunkPositionLast'.
newFakeListModel :: [Text] -> IO FakeListModel
newFakeListModel responses = do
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
                pure (streamText text)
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
-- Every generation consumes one message from the producer. Streaming consumes
-- one message and splits its text on whitespace, keeping the whitespace pieces,
-- and marks the last piece as 'ChunkPositionLast'.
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
