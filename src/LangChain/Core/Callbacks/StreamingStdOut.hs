-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The streaming standard-output callback handler.
--
-- 'streamingStdOutHandler' writes every new language-model token to standard
-- output and flushes after each token, following
-- @callbacks/streaming_stdout.py@. The other events have no streaming output
-- and leave standard output unchanged.
module LangChain.Core.Callbacks.StreamingStdOut
  ( streamingStdOutHandler
  -- ^ Build the callback handler that streams tokens to standard output.
  ) where

import qualified Data.Text.IO as TextIO
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , defaultHandlerIgnore
  )
import System.IO (hFlush, stdout)

-- | Build the callback handler that streams tokens to standard output.
--
-- Each new token is written to standard output and flushed immediately, so a
-- caller sees a token as soon as it arrives. The handler is named
-- @StreamingStdOutCallbackHandler@ and handles every event category.
streamingStdOutHandler :: CallbackHandler
streamingStdOutHandler =
  CallbackHandler
    { handlerName = "StreamingStdOutCallbackHandler"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \case
        EvLlmNewToken _ token _ -> do
          TextIO.hPutStr stdout token
          hFlush stdout
        _ -> pure ()
    }
