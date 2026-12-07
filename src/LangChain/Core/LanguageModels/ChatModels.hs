-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The chat model surface the stream adapter consumes.
--
-- This module supplies the small part of
-- @libs/core/langchain_core/language_models/chat_models.py@ that the typed
-- stream needs: the model record, its input and call options, the error of a
-- call that returns no chunk, and the two stream entry points. A model owns a
-- chunk stream that it produces under a caller-supplied 'RunManager';
-- 'streamChatModelWithManager' exposes that stream without opening a run or
-- reporting callbacks, while 'streamChatModel' supplies a fresh run manager.
--
-- 'MessageChunk' lives here because it is the currency between a chat model
-- and the compatibility bridge. The bridge re-exports it so its consumers see
-- the same name they saw before.
module LangChain.Core.LanguageModels.ChatModels
  ( ChatModel (..)
  , ModelInput (..)
  , CallOptions (..)
  , defaultCallOptions
  , ChatModelStreamError (..)
  , MessageChunk (..)
  , mkChatModel
  , streamChatModel
  , streamChatModelWithManager
  , RunManager (..)
  , LlmResponse (..)
  , emptyLlmResponse
  , llmEnd
  , llmError
  , noopRunManager
  ) where

import Control.Exception (Exception)
import Data.Aeson (Value)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Callbacks.Manager
  ( LlmResponse (..)
  , RunManager (..)
  , emptyLlmResponse
  , llmEnd
  , llmError
  , noopRunManager
  )
import LangChain.Core.LanguageModels.Stream.Model
  ( Message
  , Stream
  )
import LangChain.Core.LanguageModels.Stream.Types
  ( ContentBlock
  , UsageMetadata
  )

-- | One chunk of a streamed assistant message.
--
-- A chunk carries the content blocks seen in one pull, the identifier the
-- producer set on the message, and the response metadata, usage and additional
-- keyword arguments that accumulate across the chunks of a call. The source
-- index of a block lives on the block itself, so the bridge can group the
-- pieces of a block without a separate side table.
data MessageChunk = MessageChunk
  { messageChunkContent :: ![ContentBlock]
  -- ^ The content blocks of the chunk, in provider order.
  , messageChunkId :: !(Maybe Text)
  -- ^ The identifier of the message, when the producer set one.
  , messageChunkResponseMetadata :: !(Map Text Value)
  -- ^ The response metadata the provider set on the chunk.
  , messageChunkUsageMetadata :: !(Maybe UsageMetadata)
  -- ^ The token usage of the chunk, when the provider reported one.
  , messageChunkAdditionalKwargs :: !(Map Text Value)
  -- ^ The additional keyword arguments the provider set on the chunk.
  }
  deriving stock (Eq, Show)

-- | The input of a model call.
--
-- A text is the whole prompt; a message list is kept as is. The messages
-- change extends the message shape, but a chat model only needs to carry the
-- list through to its provider.
data ModelInput
  = ModelText !Text
  -- ^ A text prompt.
  | ModelMessages ![Message]
  -- ^ A message list used unchanged.
  deriving stock (Eq, Show)

-- | The options of one model call.
--
-- The stop words cut the provider output and the call parameters travel to
-- the provider unchanged. The tools and the run configuration belong to the
-- providers that need them and are not part of the stream adapter.
data CallOptions = CallOptions
  { callStop :: ![Text]
  -- ^ The stop words that cut the output at the first occurrence.
  , callParams :: !(Map Text Value)
  -- ^ The call parameters passed to the provider.
  }
  deriving stock (Eq, Show)

-- | The default call options: no stop words and no call parameters.
defaultCallOptions :: CallOptions
defaultCallOptions = CallOptions [] Map.empty

-- | A failure of a streaming chat model call.
data ChatModelStreamError
  = -- | The stream operation returned no generation chunk.
    NoGenerationChunks
  deriving stock (Eq)

-- | Show the Python message of a streaming chat model failure.
instance Show ChatModelStreamError where
  show NoGenerationChunks = "No generation chunks were returned"

-- | A streaming chat model failure can abort a call.
instance Exception ChatModelStreamError

-- | A chat model that produces a chunk stream.
--
-- The chunk stream receives the run manager of the call, so a provider can
-- read the run identity and report its own tracing events. The adapter that
-- wants the typed call events calls 'streamChatModelWithManager' and feeds
-- the chunks to the bridge.
data ChatModel = ChatModel
  { chatModelName :: !Text
  -- ^ The name of the model, used for the run identity.
  , chatModelChunkStream :: RunManager -> ModelInput -> CallOptions -> Stream MessageChunk
  -- ^ The chunk stream of a call under its run manager.
  }

-- | Build a chat model from its name and its chunk stream.
mkChatModel ::
  Text ->
  (RunManager -> ModelInput -> CallOptions -> Stream MessageChunk) ->
  ChatModel
mkChatModel name chunkStream =
  ChatModel
    { chatModelName = name
    , chatModelChunkStream = chunkStream
    }

-- | Stream one chat model call under a caller-supplied run manager.
--
-- The run manager belongs to the caller, which also owns the run and its
-- callbacks. This entry point only asks the model for its chunk stream, so the
-- stream adapter can report the end or the failure exactly once itself.
streamChatModelWithManager ::
  RunManager ->
  ChatModel ->
  ModelInput ->
  CallOptions ->
  Stream MessageChunk
streamChatModelWithManager runManager model input options =
  chatModelChunkStream model runManager input options

-- | Stream one chat model call under a fresh run manager.
--
-- The manager carries the model-derived run identity and no-op callbacks,
-- because this entry point returns the raw chunks without opening a traced
-- run. Callers that need tracing use 'streamChatModelWithManager'.
streamChatModel ::
  ChatModel ->
  ModelInput ->
  CallOptions ->
  Stream MessageChunk
streamChatModel model input options =
  streamChatModelWithManager runManager model input options
  where
    runManager =
      noopRunManager
        { runManagerId = "lc_run-" <> chatModelName model
        }
