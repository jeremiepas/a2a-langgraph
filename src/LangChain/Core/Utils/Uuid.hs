-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | UUIDv7 generation, re-exported from the stream modules.
--
-- This is the name @langchain_core.utils.uuid@ has in Python; the tracers and
-- callbacks modules import 'uuid7' from here. The layout and the monotonic
-- counter are documented in "LangChain.Core.Tracers.Stream.Uuid".
module LangChain.Core.Utils.Uuid
  ( uuid7
  , uuid7FromNanos
  ) where

import LangChain.Core.Tracers.Stream.Uuid (uuid7, uuid7FromNanos)
