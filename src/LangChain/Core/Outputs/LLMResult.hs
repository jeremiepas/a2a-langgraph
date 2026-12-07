{-# OPTIONS_GHC -Wno-orphans #-}

-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The result of a model call over several prompts.
--
-- This module ports @libs/core/langchain_core/outputs/llm_result.py@ of
-- @langchain-core@ 1.8.6. An 'LLMResult' holds one generation list per prompt,
-- the raw provider output and the run information of the prompts. Equality
-- ignores the run information, and 'flattenLLMResult' projects the result to
-- one result per prompt while keeping token usage on the first prompt only.
module LangChain.Core.Outputs.LLMResult
  ( LLMResult (..)
  , flattenLLMResult
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import LangChain.Core.Load.Serializable (LCSerializable (..))
import LangChain.Core.Outputs.ChatResult (GenerationValue)
import LangChain.Core.Outputs.RunInfo (RunInfo)

-- | The result of a model call over one or more prompts.
--
-- The first dimension of the generation list is one list per prompt and the
-- second dimension is the candidate generations of that prompt. The provider
-- output and the run information are absent when the call supplied none.
data LLMResult = LLMResult
  { llmResultGenerations :: ![[GenerationValue]]
  -- ^ One candidate list per prompt.
  , llmResultOutput :: !(Maybe Value)
  -- ^ The raw provider output, if any.
  , llmResultRun :: !(Maybe [RunInfo])
  -- ^ The run information of the prompts, if any.
  }
  deriving stock (Show)

-- | Compare two results by their generations and their provider output.
--
-- The run information is deliberately ignored, following the Python
-- @LLMResult.__eq__@: two results that differ only by run information compare
-- equal.
instance Eq LLMResult where
  left == right =
    llmResultGenerations left == llmResultGenerations right
      && llmResultOutput left == llmResultOutput right

-- | Flatten a result into one result per prompt.
--
-- The first result keeps the provider output unchanged. Every later result
-- copies the provider output with @token_usage@ set to the empty object, so
-- token usage is counted on the first prompt only. When there was no provider
-- output the later results have none either. The flattened results carry no
-- run information, following the Python @LLMResult.flatten@.
flattenLLMResult :: LLMResult -> [LLMResult]
flattenLLMResult result =
  [ LLMResult
      { llmResultGenerations = [generations]
      , llmResultOutput = outputAt index
      , llmResultRun = Nothing
      }
  | (index, generations) <- zip [0 :: Int ..] (llmResultGenerations result)
  ]
  where
    outputAt 0 = llmResultOutput result
    outputAt _ = fmap withoutTokenUsage (llmResultOutput result)

-- | Copy a provider output with an empty @token_usage@ member.
--
-- The Python code assumes an object and overwrites its @token_usage@ key; a
-- value that is not an object is left unchanged here rather than failing.
withoutTokenUsage :: Value -> Value
withoutTokenUsage (Object object) =
  Object (KeyMap.insert "token_usage" (Object KeyMap.empty) object)
withoutTokenUsage value = value

-- | The LangChain identifier of a result over several prompts.
instance LCSerializable LLMResult where
  lcId _ = ["langchain", "schema", "output", "LLMResult"]
  lcIsSerializable _ = True
