-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The run manager a chat model call reports to.
--
-- This module is the small surface of
-- @libs/core/langchain_core/callbacks/manager.py@ that the stream adapter
-- needs. A 'RunManager' names one run and carries the two callbacks the
-- adapter fires once per call: 'llmEnd' with the assembled response, or
-- 'llmError' with the failure. The stream itself stays callback-free, so a
-- cache replay can feed the same events without reporting a second call.
module LangChain.Core.Callbacks.Manager
  ( RunManager (..)
  , LlmResponse (..)
  , emptyLlmResponse
  , llmEnd
  , llmError
  , noopRunManager
  ) where

import Control.Exception (SomeException)
import Data.Text (Text)
import LangChain.Core.LanguageModels.Stream.Model (Message)

-- | One run of a chat model call.
--
-- The identifier names the run for tracing. The end callback receives the
-- assembled response of a finished call and the error callback receives the
-- failure of a call or of a close that arrived before its message finish.
data RunManager = RunManager
  { runManagerId :: !Text
  -- ^ The identifier of the run.
  , runManagerOnEnd :: LlmResponse -> IO ()
  -- ^ Report the successful end of the run.
  , runManagerOnError :: SomeException -> IO ()
  -- ^ Report a failure of the run.
  }

-- | The response reported at the end of a call.
--
-- The assembled message is kept when the call produced one. A caller that
-- only counts the end of a call may ignore it.
newtype LlmResponse = LlmResponse
  { llmResponseMessage :: Maybe Message
  -- ^ The assembled message of the call, when it produced one.
  }

-- | The response of a call that produced no message.
emptyLlmResponse :: LlmResponse
emptyLlmResponse = LlmResponse Nothing

-- | Report the successful end of a run.
llmEnd :: RunManager -> LlmResponse -> IO ()
llmEnd = runManagerOnEnd

-- | Report a failure of a run.
llmError :: RunManager -> SomeException -> IO ()
llmError = runManagerOnError

-- | A run manager whose callbacks do nothing.
noopRunManager :: RunManager
noopRunManager =
  RunManager
    { runManagerId = ""
    , runManagerOnEnd = \_ -> pure ()
    , runManagerOnError = \_ -> pure ()
    }
