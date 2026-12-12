-- | Tests for the fallbacks layer: a failing runnable falls back, the exception
-- key passes the last failure along, an unhandled failure stops the chain, and
-- each attempt runs as a child run of the fallback run.
module LangChain.Core.Runnables.FallbacksSpec (spec) where

import Control.Exception (SomeException, throwIO, try)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Text as Text
import LangChain.Core.Runnables.Base
  ( BatchMode (..)
  , BatchResult (..)
  , Runnable (..)
  , batchResults
  , invoke
  , runnableStream
  , withChainRun
  )
import LangChain.Core.Runnables.Iter (Stream (..), streamOfList)
import LangChain.Core.Runnables.Callbacks
  ( CallbackEvent (EvChainStart)
  , CallbackHandler (..)
  , EventMeta (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Runnables.Config
  ( Error (..)
  , RunnableConfig (..)
  , defaultRunnableConfig
  )
import LangChain.Core.Runnables.Fallbacks
  ( FallbackSettings (..)
  , defaultFallbackSettings
  , withFallbacks
  )
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The configuration the tests invoke with: no callbacks, no tags.
emptyConfig :: RunnableConfig CallbackHandler
emptyConfig = defaultRunnableConfig

-- | A runnable made from a step.
stepRunnable ::
  (Value -> RunnableConfig CallbackHandler -> Either Error Value) ->
  Runnable Value Value CallbackHandler
stepRunnable f = Runnable {run = Nothing, step = f, stream = Nothing, customBatch = Nothing}

-- | A runnable that always fails with a 'ValueError'.
failing :: Runnable Value Value CallbackHandler
failing = stepRunnable (\_ _ -> Left (Error "ValueError: boom"))

-- | A runnable that always returns the given text.
returning :: Text.Text -> Runnable Value Value CallbackHandler
returning text = stepRunnable (\_ _ -> Right (String text))

-- | The runnable of the exception-key scenario. Without an @exception@ key it
-- fails with a 'ValueError'; with a 'ValueError' under the key it raises a
-- 'RuntimeError'; with anything else it returns @"third"@. The text @foo@ gives
-- @"first"@ and @bar@ gives @"second"@, whatever the key.
exceptionRunnable :: Runnable Value Value CallbackHandler
exceptionRunnable = stepRunnable $ \input _ -> case input of
  Object fields -> case (KeyMap.lookup "text" fields, KeyMap.lookup "exception" fields) of
    (Just (String "foo"), _) -> Right (String "first")
    (_, Nothing) -> Left (Error "ValueError: missing exception")
    (Just (String "bar"), _) -> Right (String "second")
    (_, Just (Object failure))
      | KeyMap.lookup "type" failure == Just (String "ValueError") ->
          Left (Error "RuntimeError: second attempt")
    _ -> Right (String "third")
  _ -> Left (Error "TypeError: not a map")

-- | The settings of the exception-key scenario, handling the given failures.
withExceptionKey :: (Error -> Bool) -> FallbackSettings
withExceptionKey handled =
  defaultFallbackSettings {fallbackHandles = handled, fallbackExceptionKey = Just "exception"}

-- | The input of the exception-key scenario.
textInput :: Text.Text -> Value
textInput text = object ["text" .= text]

-- | Whether the message of a failure names a 'ValueError'.
isValueError :: Error -> Bool
isValueError (Error message) = "ValueError" `Text.isPrefixOf` message

-- | A callback handler that records every event it receives, newest first.
recordingHandler :: IORef [CallbackEvent] -> CallbackHandler
recordingHandler events =
  CallbackHandler
    { handlerName = "recorder"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = True
    , handlerOn = \event -> modifyIORef' events (event :)
    }

-- | A runnable whose attempt starts its own chain run with the configuration it
-- is given, so the run is a child of the run that gave the configuration.
reportingRunnable :: Runnable Value Value CallbackHandler
reportingRunnable = stepRunnable $ \input config -> unsafePerformIO $ do
  outcome <-
    try (withChainRun config "attempt" input Nothing (\_ _ -> throwIO (Error "ValueError: attempt")))
  pure (either (\failure -> Left (failureError failure)) Right outcome)
  where
    failureError :: SomeException -> Error
    failureError _ = Error "ValueError: attempt"

-- | The tests of the fallbacks layer.
spec :: Spec
spec = describe "the fallbacks of a value runnable" $ do
  it "falls back to bar on hello and batches hi, hey, bye to three bars" $ do
    let wrapped = withFallbacks defaultFallbackSettings failing [returning "bar"]
    invoke wrapped emptyConfig (String "hello") `shouldBe` Right (String "bar")
    results <-
      batchResults wrapped emptyConfig RaiseOnError [String "hi", String "hey", String "bye"]
    results `shouldBe` replicate 3 (BatchOk (String "bar"))

  it "passes the last failure under exception, making the third attempt return third" $ do
    let wrapped = withFallbacks (withExceptionKey (const True)) exceptionRunnable [exceptionRunnable, exceptionRunnable]
    invoke wrapped emptyConfig (textInput "baz") `shouldBe` Right (String "third")

  it "fails the first attempt with missing exception when it is the only runnable" $ do
    let wrapped = withFallbacks (withExceptionKey (const True)) exceptionRunnable []
    invoke wrapped emptyConfig (textInput "baz") `shouldBe` Left (Error "ValueError: missing exception")

  it "stops at the RuntimeError from the second attempt when ValueError is the only handled type" $ do
    let wrapped = withFallbacks (withExceptionKey isValueError) exceptionRunnable [exceptionRunnable, exceptionRunnable]
    results <-
      batchResults wrapped emptyConfig ReturnErrors [textInput "foo", textInput "bar", textInput "baz"]
    results
      `shouldBe` [ BatchOk (String "first")
                 , BatchOk (String "second")
                 , BatchFailed (Error "RuntimeError: second attempt")
                 ]

  it "raises the first handled failure when every runnable fails" $ do
    let second = stepRunnable (\_ _ -> Left (Error "ValueError: second"))
        wrapped = withFallbacks defaultFallbackSettings failing [second]
    invoke wrapped emptyConfig (String "x") `shouldBe` Left (Error "ValueError: boom")

  it "raises an unhandled failure at once, without trying the fallback" $ do
    let unhandled = stepRunnable (\_ _ -> Left (Error "RuntimeError: stop"))
        wrapped =
          withFallbacks defaultFallbackSettings {fallbackHandles = isValueError} unhandled [returning "bar"]
    invoke wrapped emptyConfig (String "x") `shouldBe` Left (Error "RuntimeError: stop")

  it "refuses an input that is not a map when an exception key is set" $ do
    let wrapped = withFallbacks (withExceptionKey (const True)) failing [returning "bar"]
    invoke wrapped emptyConfig (String "x")
      `shouldBe` Left (Error "RunnableWithFallbacks requires dict input when exception_key is set.")

  it "restarts the stream on a failure before the first chunk" $ do
    let chunks = [String (Text.singleton c) | c <- "foo bar"]
        immediateError =
          (stepRunnable (\_ _ -> Left (Error "ValueError: immediate")))
            { stream = Just (\_ _ -> throwIO (Error "ValueError: immediate")) }
        lateRead =
          (stepRunnable (\_ _ -> Left (Error "ValueError: on first read")))
            { stream = Just (\_ _ -> pure (Stream (throwIO (Error "ValueError: on first read")))) }
        generator =
          (stepRunnable (\_ _ -> Right (String "foo bar")))
            { stream = Just (\_ _ -> streamOfList chunks) }
        drain s = do
          item <- streamNext s
          case item of
            Nothing -> pure []
            Just x -> (x :) <$> drain s
    fromImmediate <-
      runnableStream (withFallbacks defaultFallbackSettings immediateError [generator]) emptyConfig (String "x")
    drain fromImmediate >>= (`shouldBe` chunks)
    fromRead <-
      runnableStream (withFallbacks defaultFallbackSettings lateRead [generator]) emptyConfig (String "x")
    drain fromRead >>= (`shouldBe` chunks)

  it "raises a failure after the first chunk of a stream instead of falling back" $ do
    let midFailure =
          (stepRunnable (\_ _ -> Left (Error "ValueError: mid")))
            { stream = Just $ \_ _ -> do
                remaining <- newIORef [Just (String "a")]
                pure . Stream $ do
                  pending <- readIORef remaining
                  case pending of
                    (x : xs) -> modifyIORef' remaining (const xs) >> pure x
                    [] -> throwIO (Error "ValueError: mid")
            }
    opened <-
      runnableStream (withFallbacks defaultFallbackSettings midFailure [returning "bar"]) emptyConfig (String "x")
    streamNext opened >>= (`shouldBe` Just (String "a"))
    outcome <- try (streamNext opened)
    outcome `shouldBe` Left (Error "ValueError: mid")

  it "runs each attempt as a child run of the fallback run" $ do
    events <- newIORef []
    let wrapped = withFallbacks defaultFallbackSettings reportingRunnable [reportingRunnable]
        config = emptyConfig {callbacks = [recordingHandler events]}
    invoke wrapped config (String "x") `shouldBe` Left (Error "ValueError: attempt")
    recorded <- reverse <$> readIORef events
    -- One run for the fallback call, then one run per attempt, started with the
    -- callbacks of the child configuration the fallback run handed down.
    case [(meta, serialized) | EvChainStart meta serialized _ <- recorded] of
      [(root, rootName), (firstAttempt, firstName), (secondAttempt, secondName)] -> do
        rootName `shouldBe` object ["name" .= ("RunnableWithFallbacks" :: Text.Text)]
        firstName `shouldBe` object ["name" .= ("attempt" :: Text.Text)]
        secondName `shouldBe` object ["name" .= ("attempt" :: Text.Text)]
        eventRunId firstAttempt == eventRunId root `shouldBe` False
        eventRunId secondAttempt == eventRunId firstAttempt `shouldBe` False
      starts -> length starts `shouldBe` 3
