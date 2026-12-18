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
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The scoped background executor.
module LangGraph.Pregel.Executor
  ( SubmitFlags (..)
  , withBackgroundExecutor
  , withBackgroundExecutorLimit
  ) where

import Control.Concurrent.Async (cancel)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (SomeAsyncException, SomeException, bracket_, fromException, mask, mask_, onException, throwIO, try)
import Control.Monad (forM_, when)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import LangGraph.Concurrency (AsyncHandle (..), WaitOutcome (..), cancelHandles, submitAsync, waitOutcome)
import LangGraph.Errors (isBubbleUp)

-- | How the executor treats a submitted action when its scope exits.
data SubmitFlags = SubmitFlags
  { -- | Cancel the action when the scope exits.
    cancelOnExit :: Bool
  , -- | Re-raise the failure of the action when the scope exits.
    reraiseOnExit :: Bool
  }
  deriving (Eq, Show)

-- | A submitted action with its result type erased, and its flags.
data Entry = Entry
  { entryHandle :: AsyncHandle ()
  , entryFlags :: SubmitFlags
  }

-- | Run a body with a scoped background executor. The body receives a submit
-- function that starts an action in a new task and returns its handle. When the
-- body ends, whether it returns or fails, the executor cancels every task
-- flagged 'cancelOnExit' and waits for every submitted task. If the body
-- returned, it then re-raises the first failure, in submission order, of a task
-- flagged 'reraiseOnExit'; a cancellation, an interrupt and any other bubble-up
-- signal are not failures. If the body failed, its own failure is raised and no
-- second failure is.
--
-- The scope is exception-safe. When the body is ended by an asynchronous
-- exception (the run is cancelled, or an outer timeout fires) every submitted
-- task is cancelled, flagged or not, before the exception is re-raised; and an
-- asynchronous exception that arrives while the scope waits for its tasks on
-- exit cancels the tasks still running instead of leaving them behind.
withBackgroundExecutor ::
  ((forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)) -> IO b) ->
  IO b
withBackgroundExecutor = withBackgroundExecutorLimit Nothing

-- | Like 'withBackgroundExecutor' with an optional concurrency limit. With
-- @Just n@ no more than @n@ submitted actions run at the same time; the others
-- wait for a free slot, and can be cancelled while they wait. With 'Nothing'
-- there is no limit.
withBackgroundExecutorLimit ::
  Maybe Int ->
  ((forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)) -> IO b) ->
  IO b
withBackgroundExecutorLimit limit body = mask $ \restore -> do
  entries <- newIORef []
  sem <- traverse newQSem limit
  let limited :: forall a. IO a -> IO a
      limited action = case sem of
        Nothing -> action
        Just q -> bracket_ (waitQSem q) (signalQSem q) action
      -- The handle is recorded in the same masked region that starts the
      -- action, so an asynchronous exception cannot leave an unrecorded task.
      submit :: forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)
      submit flags action = mask_ $ do
        handle <- submitAsync (limited action)
        let entry = Entry {entryHandle = AsyncHandle (() <$ handleAsync handle), entryFlags = flags}
        atomicModifyIORef' entries (\es -> (entry : es, ()))
        pure handle
      cancelAll = readIORef entries >>= cancelHandles . map entryHandle
  result <- try (restore (body submit))
  case result of
    Left (e :: SomeException)
      | isAsync e -> cancelAll >> throwIO e
    _ -> pure ()
  submitted <- reverse <$> readIORef entries
  outcomes <-
    restore
      ( do
          forM_ submitted $ \e -> when (cancelOnExit (entryFlags e)) (cancel (handleAsync (entryHandle e)))
          mapM (\e -> (,) (entryFlags e) <$> waitOutcome (entryHandle e)) submitted
      )
      `onException` cancelAll
  case result of
    Left (e :: SomeException) -> throwIO e
    Right value -> do
      case [err | (flags, Failed err) <- outcomes, reraiseOnExit flags, not (isBubbleUp err)] of
        err : _ -> throwIO err
        [] -> pure value

-- | Whether an exception is an asynchronous one, such as a cancellation or the
-- expiry of an outer timeout.
isAsync :: SomeException -> Bool
isAsync e = isJust (fromException e :: Maybe SomeAsyncException)
