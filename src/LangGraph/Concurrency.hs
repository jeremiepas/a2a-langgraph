-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
{-# LANGUAGE ScopedTypeVariables #-}

-- | Structured concurrency helpers and the chaining of action handles.
module LangGraph.Concurrency
  ( AsyncHandle (..)
  , submitAsync
  , waitAsync
  , chainAsync
  , WaitOutcome (..)
  , waitOutcome
  , waitAny
  , cancelHandles
  ) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent (throwTo)
import Control.Concurrent.Async (Async, AsyncCancelled (..), asyncThreadId, asyncWithUnmask, cancel, wait, waitAnyCatch, waitCatch)
import Control.Exception (SomeException, fromException, onException, uninterruptibleMask_)

-- | A handle on a running action; it can be waited on. It wraps an 'Async', so
-- no second future type is exposed.
newtype AsyncHandle a = AsyncHandle {handleAsync :: Async a}

-- | Start an action in a new task and return its handle at once. The action
-- runs unmasked even when it is submitted from inside 'Control.Exception.mask',
-- so a caller can submit and record the handle atomically and still cancel the
-- action later.
submitAsync :: IO a -> IO (AsyncHandle a)
submitAsync action = AsyncHandle <$> asyncWithUnmask (\unmask -> unmask action)

-- | Wait for the action of a handle; return its result or re-throw its failure.
waitAsync :: AsyncHandle a -> IO a
waitAsync (AsyncHandle a) = wait a

-- | How a waited action ended; cancellation is its own case, not a failure.
data WaitOutcome a
  = -- | The action returned this result.
    Completed a
  | -- | The action was cancelled.
    Cancelled
  | -- | The action raised this exception, which is not a cancellation.
    Failed SomeException
  deriving (Show)

classify :: Either SomeException a -> WaitOutcome a
classify (Right a) = Completed a
classify (Left e) = case fromException e of
  Just (_ :: AsyncCancelled) -> Cancelled
  Nothing -> Failed e

-- | Wait for the action of a handle and report how it ended, without throwing:
-- a result, a cancellation, or a failure.
waitOutcome :: AsyncHandle a -> IO (WaitOutcome a)
waitOutcome (AsyncHandle a) = classify <$> waitCatch a

-- | Wait until any of the handles has finished and return that handle with how
-- it ended; cancellation is reported as 'Cancelled', not as a failure. The list
-- must not be empty.
waitAny :: [AsyncHandle a] -> IO (AsyncHandle a, WaitOutcome a)
waitAny handles = do
  (finished, result) <- waitAnyCatch (map handleAsync handles)
  pure (AsyncHandle finished, classify result)

-- | Chain a source handle to a new destination handle. The destination receives
-- the source's result or re-throws the source's failure; cancelling the
-- destination while it is still pending cancels the source too; the source is
-- observed as cancelled once the destination's cancellation has returned.
chainAsync :: AsyncHandle a -> IO (AsyncHandle a)
chainAsync (AsyncHandle source) = do
  -- Return only once the destination has installed its cancellation handler,
  -- so a cancel issued at once cannot slip in before the source is guarded.
  ready <- newEmptyMVar
  destination <-
    asyncWithUnmask
      (\unmask -> (putMVar ready () >> unmask (wait source)) `onException` cancel source)
  takeMVar ready
  pure (AsyncHandle destination)

-- | Cancel every handle and wait until each action has ended. The cancellation
-- is sent to all the actions before the first wait, and the whole operation is
-- uninterruptible, as the @uninterruptibleCancel@ of @async@ is, so a second
-- asynchronous exception cannot leave an action running. A handle whose action
-- has already ended is left as it is. Like @uninterruptibleCancel@, it blocks
-- for as long as an action stays in 'Control.Exception.uninterruptibleMask'
-- itself, and nothing can interrupt that wait.
cancelHandles :: [AsyncHandle a] -> IO ()
cancelHandles handles = uninterruptibleMask_ $ do
  mapM_ (\(AsyncHandle a) -> throwTo (asyncThreadId a) AsyncCancelled) handles
  mapM_ (\(AsyncHandle a) -> () <$ waitCatch a) handles
