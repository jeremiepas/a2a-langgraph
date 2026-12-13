-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The fallbacks of a runnable, following @RunnableWithFallbacks@ of
-- @runnables/fallbacks.py@.
--
-- 'withFallbacks' tries a runnable and then each fallback in order. A failure
-- that 'fallbackHandles' accepts (a predicate on the real exception, so a
-- caller matches on exception types with 'Control.Exception.fromException')
-- moves to the next runnable; any other failure is raised at once. When every
-- runnable fails, the first handled failure is raised. The call is one chain
-- run named @RunnableWithFallbacks@, and each attempt is a child of it.
--
-- With an exception key the input must be a map, and each attempt after a
-- failure receives the last failure under that key as 'failureValue': an
-- object with the type name and the message of the exception. The Python
-- exception object itself cannot cross the JSON boundary of a value runnable.
--
-- The batch handles each input on its own, so the failures of one input never
-- change another. A stream moves to the next runnable when the failing one
-- raises before its first chunk; a failure after the first chunk is raised.
module LangChain.Core.Runnables.Fallbacks
  ( withFallbacks
  , FallbackSettings (..)
  , defaultFallbackSettings
  , failureValue
  ) where

import Control.Exception (Exception (..), SomeException (..), throwIO, try)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Typeable (typeOf)
import LangChain.Core.Callbacks.Config (RunnableConfig)
import LangChain.Core.Callbacks.Manager (RunManager)
import LangChain.Core.Runnables.Base
  ( childConfig
  , defaultBatch
  , defaultTransform
  , streamWithChainRun
  , withChainRun
  )
import LangChain.Core.Runnables.Types
  ( Runnable (..)
  , RunnablesError (..)
  , ValueRunnable
  )
import LangChain.Core.Tracers.Stream.Source (Stream (..))

-- | How a runnable with fallbacks treats a failure.
data FallbackSettings = FallbackSettings
  { fallbackHandles :: SomeException -> Bool
  -- ^ Whether a failure moves to the next runnable; any other failure is
  -- raised at once. The default handles every failure.
  , fallbackExceptionKey :: Maybe Text
  -- ^ The key under which an attempt receives the last failure; when set,
  -- the input must be a map.
  }

-- | Handle every failure and pass no failure along.
defaultFallbackSettings :: FallbackSettings
defaultFallbackSettings =
  FallbackSettings {fallbackHandles = const True, fallbackExceptionKey = Nothing}

-- | The value an attempt receives for a failure: an object with the type name
-- of the exception and its message.
failureValue :: SomeException -> Value
failureValue failure@(SomeException inner) =
  object
    [ "type" .= Text.pack (show (typeOf inner))
    , "message" .= Text.pack (displayException failure)
    ]

-- | Try a runnable and then its fallbacks, in order.
withFallbacks :: FallbackSettings -> ValueRunnable -> [ValueRunnable] -> ValueRunnable
withFallbacks settings primary fallbacks =
  Runnable
    { runnableName = name
    , runnableInvoke = call
    , runnableBatch = defaultBatch call
    , runnableStream = streamIt
    , runnableTransform = defaultTransform streamIt
    }
  where
    name = "RunnableWithFallbacks"
    candidates = primary : fallbacks
    call input config = do
      checkInput input
      withChainRun config name input id $ \run ->
        attempts run config input candidates Nothing Nothing
    attempts _ _ _ [] firstFailure _ = throwIO (maybe (toException NoFailureLeft) id firstFailure)
    attempts run config input (candidate : rest) firstFailure lastFailure = do
      outcome <- try (runnableInvoke candidate (attemptInput input lastFailure) (childConfig run Nothing config))
      case outcome of
        Right output -> pure output
        Left failure
          | fallbackHandles settings failure ->
              attempts run config input rest (Just (maybe failure id firstFailure)) (Just failure)
          | otherwise -> throwIO failure
    attemptInput input lastFailure = case (fallbackExceptionKey settings, lastFailure, input) of
      (Just key, Just failure, Object fields) ->
        Object (KeyMap.insert (Key.fromText key) (failureValue failure) fields)
      _ -> input
    checkInput input = case (fallbackExceptionKey settings, input) of
      (Just _, Object _) -> pure ()
      (Just _, _) -> throwIO ExceptionKeyNeedsMap
      _ -> pure ()
    streamIt input config = do
      checkInput input
      streamWithChainRun config name input id $ \run ->
        streamAttempts run config input candidates Nothing Nothing
    streamAttempts :: RunManager -> RunnableConfig -> Value -> [ValueRunnable] -> Maybe SomeException -> Maybe SomeException -> IO (Stream Value)
    streamAttempts _ _ _ [] firstFailure _ = throwIO (maybe (toException NoFailureLeft) id firstFailure)
    streamAttempts run config input (candidate : rest) firstFailure lastFailure = do
      outcome <- try $ do
        opened <- runnableStream candidate (attemptInput input lastFailure) (childConfig run Nothing config)
        first <- streamNext opened
        pure (opened, first)
      case outcome of
        Right (opened, first) -> do
          pending <- newIORef (Just first)
          pure . Stream $ do
            buffered <- readIORef pending
            case buffered of
              Just item -> writeIORef pending Nothing >> pure item
              Nothing -> streamNext opened
        Left failure
          | fallbackHandles settings failure ->
              streamAttempts run config input rest (Just (maybe failure id firstFailure)) (Just failure)
          | otherwise -> throwIO failure
