-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The tracer that calls the listeners of the root run.
--
-- A 'RootListeners' holds one optional listener for the start of the root run,
-- one for its successful end and one for its failure. 'rootListenersTracer'
-- builds a 'Tracer' that records the identifier of the first run it sees as
-- the root: the start listener fires once for that run and the end or the
-- error listener fires when that same run is updated. A run that is not the
-- root calls no listener. Every listener receives the run and the
-- configuration of the call, so a listener that needs only the run ignores the
-- configuration argument.
--
-- The 'Run' and 'Tracer' records below mirror the contract of the tracers
-- change; the root listeners only inspect the identifier, the failure and the
-- outputs of a run and only use the create and update hooks of a tracer.
module LangChain.Core.Callbacks.RootListeners
  ( RootListeners (..)
  , Run (..)
  , Tracer (..)
  , rootListenersTracer
  ) where

import Data.Aeson (Value)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import LangChain.Core.Callbacks.Base (RunId)
import LangChain.Core.Callbacks.Config (RunnableConfig)
import System.IO.Unsafe (unsafePerformIO)

-- | The listeners of the root run of a call.
--
-- Each field is optional. A listener receives the run and the configuration of
-- the call; a listener that takes only the run simply ignores the
-- configuration argument.
data RootListeners = RootListeners
  { listenersOnStart :: Maybe (Run -> RunnableConfig -> IO ())
  -- ^ The listener called once when the root run is created.
  , listenersOnEnd :: Maybe (Run -> RunnableConfig -> IO ())
  -- ^ The listener called once when the root run ends without an error.
  , listenersOnError :: Maybe (Run -> RunnableConfig -> IO ())
  -- ^ The listener called once when the root run ends with an error.
  }

-- | The part of a run the root listeners observe.
--
-- The identifier decides whether the run is the root, the failure decides
-- between the end and the error listener, and the outputs and the child runs
-- complete the record. This mirrors the @Run@ of the tracers change.
data Run = Run
  { runId :: !RunId
  -- ^ The identifier of the run.
  , runParentId :: !(Maybe RunId)
  -- ^ The identifier of the parent run, when there is one.
  , runError :: !(Maybe Text)
  -- ^ The failure of the run, when it ended with one.
  , runOutputs :: !(Maybe Value)
  -- ^ The outputs of the run, when it ended without an error.
  , runChildRuns :: ![Run]
  -- ^ The runs that started under this run.
  }
  deriving stock (Eq, Show)

-- | The two hooks of a tracer the root listeners use.
--
-- This is the part of the tracers change the root listener tracer relies on:
-- the hook called when a run is created and the hook called when a run is
-- updated.
data Tracer = Tracer
  { tracerOnRunCreate :: Run -> IO ()
  -- ^ The hook called when a run is created.
  , tracerOnRunUpdate :: Run -> IO ()
  -- ^ The hook called when a run is updated.
  }

-- | Build the tracer that calls the listeners of the root run.
--
-- The first run seen by the create hook is the root and its identifier is
-- remembered; every later run is a child and calls no listener. The start
-- listener is called once, with the root run and the configuration. The update
-- hook calls the end listener once when the root run carries no error and the
-- error listener once when it carries one; an update of a child run calls no
-- listener. The listeners receive the configuration of the call.
rootListenersTracer :: RunnableConfig -> RootListeners -> Tracer
rootListenersTracer config listeners =
  unsafePerformIO $ do
    rootIdRef <- newIORef Nothing
    endedRef <- newIORef False
    pure
      Tracer
        { tracerOnRunCreate = \run -> do
            rootId <- readIORef rootIdRef
            case rootId of
              Just _ -> pure ()
              Nothing -> do
                writeIORef rootIdRef (Just (runId run))
                callListener (listenersOnStart listeners) run
        , tracerOnRunUpdate = \run -> do
            rootId <- readIORef rootIdRef
            ended <- readIORef endedRef
            case rootId of
              Just identifier
                | identifier == runId run && not ended -> do
                    writeIORef endedRef True
                    case runError run of
                      Nothing -> callListener (listenersOnEnd listeners) run
                      Just _ -> callListener (listenersOnError listeners) run
              _ -> pure ()
        }
  where
    callListener listener run =
      case listener of
        Just onEvent -> onEvent run config
        Nothing -> pure ()
{-# NOINLINE rootListenersTracer #-}
