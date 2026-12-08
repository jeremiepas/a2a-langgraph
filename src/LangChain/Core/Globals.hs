-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The process-wide settings of a model call.
--
-- This module ports @libs/core/langchain_core/globals.py@ of @langchain-core@
-- 1.8.6. The global response cache, the verbose flag and the debug flag are
-- held in 'IORef's, because a model constructed before a setter must see the
-- new value. A cache set to 'Nothing' disables the global cache.
module LangChain.Core.Globals
  ( setLlmCache
  , getLlmCache
  , setVerbose
  , getVerbose
  , setDebug
  , getDebug
  ) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import LangChain.Core.Caches (Cache)
import System.IO.Unsafe (unsafePerformIO)

-- | The process-wide response cache used when a model names no cache.
--
-- The initial value is 'Nothing', which disables the global cache.
llmCacheRef :: IORef (Maybe Cache)
llmCacheRef = unsafePerformIO (newIORef Nothing)
{-# NOINLINE llmCacheRef #-}

-- | Set the process-wide response cache, overwriting the previous value.
--
-- Setting it to 'Nothing' disables the global cache.
setLlmCache :: Maybe Cache -> IO ()
setLlmCache = writeIORef llmCacheRef

-- | Read the process-wide response cache; 'Nothing' when it is disabled.
getLlmCache :: IO (Maybe Cache)
getLlmCache = readIORef llmCacheRef

-- | The process-wide verbose flag, initially 'False'.
verboseRef :: IORef Bool
verboseRef = unsafePerformIO (newIORef False)
{-# NOINLINE verboseRef #-}

-- | Set the process-wide verbose flag.
setVerbose :: Bool -> IO ()
setVerbose = writeIORef verboseRef

-- | Read the process-wide verbose flag.
getVerbose :: IO Bool
getVerbose = readIORef verboseRef

-- | The process-wide debug flag, initially 'False'.
debugRef :: IORef Bool
debugRef = unsafePerformIO (newIORef False)
{-# NOINLINE debugRef #-}

-- | Set the process-wide debug flag.
setDebug :: Bool -> IO ()
setDebug = writeIORef debugRef

-- | Read the process-wide debug flag.
getDebug :: IO Bool
getDebug = readIORef debugRef
