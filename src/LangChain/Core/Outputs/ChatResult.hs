-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The result type of one chat model call and the sum of the two generation
-- kinds.
--
-- This module ports @libs/core/langchain_core/outputs/chat_result.py@ of
-- @langchain-core@ 1.8.6. A 'ChatResult' holds the candidate chat generations
-- of one prompt together with the raw provider output. The 'GenerationValue'
-- sum is used where a result may hold either a plain generation or a chat
-- generation, as the Python @LLMResult@ does.
module LangChain.Core.Outputs.ChatResult
  ( GenerationValue (..)
  , ChatResult (..)
  ) where

import Data.Aeson (Value)
import LangChain.Core.Outputs.ChatGeneration (ChatGeneration)
import LangChain.Core.Outputs.Generation (Generation)

-- | One candidate result of a model call.
--
-- The sum keeps the two generation kinds apart, following the Python
-- @Generation | ChatGeneration@ union of the @LLMResult@ generations.
data GenerationValue
  = PlainGeneration !Generation
  -- ^ A plain text generation.
  | ChatGenerationValue !ChatGeneration
  -- ^ A chat generation holding a message.
  deriving stock (Eq, Show)

-- | The result of a chat model call for a single prompt.
--
-- The generation list allows multiple candidates for one input prompt. The
-- provider output is the free-form dictionary the provider returned, when it
-- returned one.
data ChatResult = ChatResult
  { chatResultGenerations :: ![ChatGeneration]
  -- ^ The candidate chat generations.
  , chatResultOutput :: !(Maybe Value)
  -- ^ The raw provider output, if any.
  }
  deriving stock (Eq, Show)
