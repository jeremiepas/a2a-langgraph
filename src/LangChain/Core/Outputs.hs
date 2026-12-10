-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The result types of a model call.
--
-- This module ports the re-export surface of
-- @libs/core/langchain_core/outputs/__init__.py@ of @langchain-core@ 1.8.6.
-- 'LLMResult' is the top container: it holds one candidate list per prompt,
-- the raw provider output and the run information. The chat and plain
-- generation types describe the candidates, and 'ChatResult' is the result of
-- one chat model call.
module LangChain.Core.Outputs
  ( ChatGeneration (..)
  , ChatGenerationChunk (..)
  , ChatResult (..)
  , Generation (..)
  , GenerationChunk (..)
  , GenerationValue (..)
  , LLMResult (..)
  , RunId (..)
  , RunInfo (..)
  , addChatGenerationChunk
  , chatGeneration
  , flattenLLMResult
  , mergeChatGenerationChunks
  , mergeGenerationInfo
  , LCId
  , LCSerializable (..)
  , lcNamespace
  , AIMessage (..)
  , AIMessageChunk (..)
  , BaseMessage (..)
  , ChunkPosition (..)
  , Content (..)
  , HumanMessage (..)
  , HumanMessageChunk (..)
  , Message (..)
  , MessageChunk (..)
  , SystemMessage (..)
  , ToolCallChunk (..)
  , aiMessage
  , aiMessageChunk
  , humanMessage
  , humanMessageChunk
  , messageBase
  , messageContent
  , messageText
  , systemMessage
  ) where

import LangChain.Core.Load.Serializable (LCId, LCSerializable (..), lcNamespace)
import LangChain.Core.Messages
import LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration (..)
  , ChatGenerationChunk (..)
  , addChatGenerationChunk
  , chatGeneration
  , mergeChatGenerationChunks
  )
import LangChain.Core.Outputs.ChatResult
  ( ChatResult (..)
  , GenerationValue (..)
  )
import LangChain.Core.Outputs.Generation
  ( Generation (..)
  , GenerationChunk (..)
  , mergeGenerationInfo
  )
import LangChain.Core.Outputs.LLMResult
  ( LLMResult (..)
  , flattenLLMResult
  )
import LangChain.Core.Outputs.RunInfo
  ( RunId (..)
  , RunInfo (..)
  )
