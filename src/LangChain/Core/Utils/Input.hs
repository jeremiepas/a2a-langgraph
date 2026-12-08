-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The colour and print helpers at the path the message change expects.
--
-- This module re-exports the public names of
-- 'LangChain.Core.Callbacks.Input'. It exists because
-- @a2a-langgraph-core-messages@ already imports 'getBoldedText' from this
-- path; new code may import 'LangChain.Core.Callbacks.Input' directly.
module LangChain.Core.Utils.Input
  ( getColorMapping
  -- ^ Map item names to colour names, repeating the colours in order.
  , getColoredText
  -- ^ Wrap a text in the escape sequence of its colour and in bold.
  , getBoldedText
  -- ^ Wrap a text in the bold escape sequence.
  , printText
  -- ^ Write a text and an end text to a handle with an optional colour.
  ) where

import LangChain.Core.Callbacks.Input
  ( getBoldedText
  , getColorMapping
  , getColoredText
  , printText
  )
