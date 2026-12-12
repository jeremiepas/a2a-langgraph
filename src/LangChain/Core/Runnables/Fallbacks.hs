-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.

-- | The fallbacks of a runnable, following @RunnableWithFallbacks@ of
-- @langchain_core/runnables/fallbacks.py@.
--
-- 'withFallbacks' wraps a runnable and a list of fallbacks. The runnable is
-- tried first and then each fallback in order. A failure the 'FallbackSettings'
-- handle moves to the next runnable; any other failure is raised at once. When
-- every runnable fails, the first handled failure is raised. The whole call is
-- one chain run named @RunnableWithFallbacks@ and each attempt runs with the
-- child configuration of that run. When an exception key is set the input must
-- be a map, and each attempt after a failure receives the last failure under
-- that key, as a JSON object with its type name and its message ('failureValue').
--
-- The batch handles each input independently, through the default batch of the
-- wrapper, so the failures of one input never change another. Streaming keeps
-- the default stream of one chunk derived from the invoke, which already falls
-- back.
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
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Runnables.Base (Runnable (..), invoke, withChainRun)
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
    , stream = Nothing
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
    -- The input of an attempt: the original input, plus the last failure under
    -- the exception key when there is one.
    inputFor lastFailure = case (fallbackExceptionKey settings, lastFailure, input) of
      (Just key, Just failure, Object fields) ->
        Object (KeyMap.insert (Key.fromText key) (failureValue failure) fields)
      _ -> input

-- | The runnable error carried by a failure, or the text of a failure that is
-- not a runnable error.
toError :: SomeException -> Error
toError failure = case fromException failure of
  Just err -> err
  Nothing -> Error (Text.pack (show failure))
