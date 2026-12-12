-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.

-- | The fallbacks of a runnable, following @RunnableWithFallbacks@ of
-- @langchain_core/runnables/fallbacks.py@.
--
-- 'withFallbacks' wraps a runnable and a list of fallbacks. The runnable is
-- tried first and then each fallback in order. A failure the @FallbackSettings@
-- handle moves to the next runnable; any other failure is raised at once. When
-- every runnable fails, the first handled failure is raised. The whole call is
-- one chain run named @RunnableWithFallbacks@ and each attempt runs with the
-- child configuration of that run. When an exception key is set the input must
-- be a map, and each attempt after a failure receives the last failure under
-- that key, as a JSON object with its type name and its message ('failureValue').
--
-- The batch handles each input independently, through the default batch of the
-- wrapper, so the failures of one input never change another. A stream moves to
-- the next runnable when the failing one raises before its first chunk.
module LangChain.Core.Runnables.Fallbacks
  ( withFallbacks
  , FallbackSettings (..)
  , defaultFallbackSettings
  , failureValue
  ) where

import Control.Exception (SomeException, fromException, throwIO, try)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Runnables.Base (Runnable (..), invoke, runnableStream, withChainRun)
import LangChain.Core.Runnables.Iter (Stream (..))
import LangChain.Core.Runnables.Callbacks (CallbackHandler)
import LangChain.Core.Runnables.Config (Error (..), RunnableConfig)
import System.IO.Unsafe (unsafePerformIO)

-- | How a runnable with fallbacks decides what to do with a failure.
data FallbackSettings = FallbackSettings
  { -- | Whether a failure belongs to the handled types: a handled failure moves
    -- to the next runnable, any other failure is raised at once.
    fallbackHandles :: Error -> Bool
  , -- | The key under which a fallback receives the last failure. When set, the
    -- input must be a map.
    fallbackExceptionKey :: Maybe Text
  }

-- | Handle every failure and pass no failure along.
defaultFallbackSettings :: FallbackSettings
defaultFallbackSettings = FallbackSettings {fallbackHandles = const True, fallbackExceptionKey = Nothing}

-- | The value a fallback receives for a failure: an object with the type name
-- of the failure and its message. The type name is the text before the first
-- @": "@ of the message, or @Error@ when the message has none.
failureValue :: Error -> Value
failureValue (Error message) =
  object ["type" .= typeName, "message" .= message]
  where
    (prefix, rest) = Text.breakOn ": " message
    typeName = if Text.null rest then "Error" else prefix

-- | Try a runnable and then its fallbacks in order.
--
-- Only a failure the settings handle moves to the next runnable; any other
-- failure is raised at once, and when every runnable fails the first handled
-- failure is raised. With an exception key, each attempt after the first
-- failure receives the last failure under that key. An input that is not a map
-- fails when an exception key is set.
withFallbacks ::
  FallbackSettings ->
  Runnable Value Value CallbackHandler ->
  [Runnable Value Value CallbackHandler] ->
  Runnable Value Value CallbackHandler
withFallbacks settings primary fallbacks =
  Runnable
    { run = Nothing
    , step = \input config -> case (fallbackExceptionKey settings, input) of
        (Just _, Object _) -> chainRun input config
        (Just _, _) -> Left (Error "RunnableWithFallbacks requires dict input when exception_key is set.")
        (Nothing, _) -> chainRun input config
    , stream = Just (\config input -> fallbackStream settings (primary : fallbacks) config input)
    , customBatch = Nothing
    }
  where
    chainRun input config = unsafePerformIO $ do
      outcome <-
        try
          ( withChainRun config "RunnableWithFallbacks" input Nothing
              (\_manager childConfig -> attempts settings (primary : fallbacks) childConfig input)
          )
      pure (either (Left . toError) Right outcome)

-- | Run the runnables in order, keeping the first and the last handled failure.
attempts ::
  FallbackSettings ->
  [Runnable Value Value CallbackHandler] ->
  RunnableConfig CallbackHandler ->
  Value ->
  IO Value
attempts settings runnables config input = go runnables Nothing Nothing
  where
    go [] firstFailure _ = throwIO (maybe (Error "No runnables to try.") id firstFailure)
    go (candidate : rest) firstFailure lastFailure =
      case invoke candidate config (inputFor lastFailure) of
        Right output -> pure output
        Left failure
          | fallbackHandles settings failure ->
              go rest (maybe (Just failure) Just firstFailure) (Just failure)
          | otherwise -> throwIO failure
    inputFor = attemptInput settings input

-- | The input of an attempt: the original input, plus the last failure under
-- the exception key when there is one.
attemptInput :: FallbackSettings -> Value -> Maybe Error -> Value
attemptInput settings input lastFailure = case (fallbackExceptionKey settings, lastFailure, input) of
  (Just key, Just failure, Object fields) ->
    Object (KeyMap.insert (Key.fromText key) (failureValue failure) fields)
  _ -> input

-- | Stream a runnable with its fallbacks.
--
-- Each runnable is opened and its first chunk read. A handled failure raised
-- before that first chunk (while opening the stream or reading the chunk) moves
-- to the next runnable, with the last failure under the exception key when one is
-- set. Once a chunk has been produced the runnable is kept: the chunk is yielded
-- first, then the rest of its stream, and a later failure is raised as it is. An
-- unhandled failure is raised at once, and when every runnable fails the first
-- handled failure is raised. Unlike 'withFallbacks' on an invoke, the attempts
-- are not reported as a chain run, because the run of a stream outlives the call
-- that opens it.
fallbackStream ::
  FallbackSettings ->
  [Runnable Value Value CallbackHandler] ->
  RunnableConfig CallbackHandler ->
  Value ->
  IO (Stream Value)
fallbackStream settings runnables config input = case (fallbackExceptionKey settings, input) of
  (Just _, Object _) -> go runnables Nothing Nothing
  (Just _, _) -> throwIO (Error "RunnableWithFallbacks requires dict input when exception_key is set.")
  (Nothing, _) -> go runnables Nothing Nothing
  where
    go [] firstFailure _ = throwIO (maybe (Error "No runnables to try.") id firstFailure)
    go (candidate : rest) firstFailure lastFailure = do
      outcome <- try $ do
        opened <- runnableStream candidate config (attemptInput settings input lastFailure)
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
        Left exception ->
          let failure = toError exception
          in if fallbackHandles settings failure
               then go rest (maybe (Just failure) Just firstFailure) (Just failure)
               else throwIO failure

-- | The runnable error carried by a failure, or the text of a failure that is
-- not a runnable error.
toError :: SomeException -> Error
toError failure = case fromException failure of
  Just err -> err
  Nothing -> Error (Text.pack (show failure))
