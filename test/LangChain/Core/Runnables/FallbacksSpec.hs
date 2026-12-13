-- | Tests for the fallbacks of a runnable.
module LangChain.Core.Runnables.FallbacksSpec (spec) where

import Control.Exception (SomeException, fromException, throwIO, try)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Runnables
import LangChain.Core.Runnables.TestSupport
import Test.Hspec hiding (parallel)
import Test.QuickCheck (ioProperty, property, (===))

-- | A value runnable that always raises the given failure.
raising :: IO Value -> ValueRunnable
raising failure = withName "raising" (runnableLambda (\_ _ -> failure))

-- | A value runnable that always returns the given text.
returning :: Text -> ValueRunnable
returning text = withName ("returning_" <> text) (runnableLambda (\_ _ -> pure (String text)))

-- | The runnable of the exception-key scenario of the Python tests.
exceptionRunnable :: ValueRunnable
exceptionRunnable = runnableLambda $ \input _ -> case input of
  Object fields -> case (KeyMap.lookup "text" fields, KeyMap.lookup "exception" fields) of
    (Just (String "foo"), _) -> pure (String "first")
    (_, Nothing) -> throwIO (ValueError "missing exception")
    (Just (String "bar"), _) -> pure (String "second")
    (_, Just (Object failure))
      | KeyMap.lookup "type" failure == Just (String "ValueError") -> throwIO (RuntimeError "second attempt")
    _ -> pure (String "third")
  _ -> throwIO (ValueError "not a map")

-- | The settings of the exception-key scenario, handling the given failures.
withExceptionKey :: (SomeException -> Bool) -> FallbackSettings
withExceptionKey handled =
  defaultFallbackSettings {fallbackHandles = handled, fallbackExceptionKey = Just "exception"}

-- | A text input.
textInput :: Text -> Value
textInput text = object ["text" .= text]

spec :: Spec
spec = describe "withFallbacks" $ do
  it "falls back to bar on hello and batches hi, hey, bye to three bars" $ do
    let wrapped = withFallbacks defaultFallbackSettings (raising (throwIO (ValueError "boom"))) [returning "bar"]
    invoke wrapped (String "hello") Nothing `shouldReturn` String "bar"
    batch wrapped (map String ["hi", "hey", "bye"]) Nothing `shouldReturn` replicate 3 (String "bar")
  it "passes the last failure under exception, making the third attempt return third" $ do
    let wrapped = withFallbacks (withExceptionKey (const True)) exceptionRunnable [exceptionRunnable, exceptionRunnable]
    invoke wrapped (textInput "baz") Nothing `shouldReturn` String "third"
  it "fails the first attempt with missing exception when it is the only runnable" $ do
    let wrapped = withFallbacks (withExceptionKey (const True)) exceptionRunnable []
    invoke wrapped (textInput "baz") Nothing `shouldThrow` (== ValueError "missing exception")
  it "stops at the RuntimeError from the second attempt when ValueError is the only handled type" $ do
    let wrapped = withFallbacks (withExceptionKey isValueError) exceptionRunnable [exceptionRunnable, exceptionRunnable]
    results <- batchResults wrapped (map textInput ["foo", "bar", "baz"]) Nothing
    length results `shouldBe` 3
    case results of
      [BatchOk first, BatchOk second, BatchFailed third] -> do
        (first, second) `shouldBe` (String "first", String "second")
        fromException third `shouldBe` Just (RuntimeError "second attempt")
      _ -> expectationFailure ("unexpected results: " <> show results)
  it "raises the first handled failure when every runnable fails" $ do
    let wrapped =
          withFallbacks
            defaultFallbackSettings
            (raising (throwIO (ValueError "first")))
            [raising (throwIO (ValueError "second"))]
    invoke wrapped (String "x") Nothing `shouldThrow` (== ValueError "first")
  it "raises an unhandled failure at once, without trying the fallback" $ do
    calls <- newIORef (0 :: Int)
    let counted = runnableLambda (\_ _ -> atomicModifyIORef' calls (\n -> (n + 1, ())) >> pure (String "bar"))
        wrapped =
          withFallbacks
            defaultFallbackSettings {fallbackHandles = isValueError}
            (raising (throwIO (RuntimeError "unhandled")))
            [counted]
    invoke wrapped (String "x") Nothing `shouldThrow` (== RuntimeError "unhandled")
    readIORef calls `shouldReturn` 0
  it "refuses an input that is not a map when an exception key is set" $
    invoke (withFallbacks (withExceptionKey (const True)) exceptionRunnable []) (String "x") Nothing
      `shouldThrow` (== ExceptionKeyNeedsMap)
  it "restarts the stream on a failure before the first chunk" $ do
    let chunks = [String (Text.singleton c) | c <- "foo bar"]
        generator = runnableGenerator (\_ _ -> streamOfList chunks)
        immediate = (raising (throwIO (ValueError "immediate"))) {runnableStream = \_ _ -> throwIO (ValueError "immediate")}
        onFirstRead = (raising (throwIO (ValueError "read"))) {runnableStream = \_ _ -> pure (Stream (throwIO (ValueError "read")))}
    (stream (withFallbacks defaultFallbackSettings immediate [generator]) (String "x") Nothing >>= streamToList)
      `shouldReturn` chunks
    (stream (withFallbacks defaultFallbackSettings onFirstRead [generator]) (String "x") Nothing >>= streamToList)
      `shouldReturn` chunks
  it "raises a failure after the first chunk of a stream instead of falling back" $ do
    remaining <- newIORef [Just (String "a")]
    let midFailure =
          (raising (throwIO (ValueError "mid")))
            { runnableStream = \_ _ ->
                pure . Stream $ do
                  next <- atomicModifyIORef' remaining (\case (x : xs) -> (xs, Just x); [] -> ([], Nothing))
                  maybe (throwIO (ValueError "mid")) pure next
            }
    opened <- stream (withFallbacks defaultFallbackSettings midFailure [returning "bar"]) (String "x") Nothing
    streamNext opened `shouldReturn` Just (String "a")
    try (streamNext opened) `shouldReturn` Left (ValueError "mid")
  it "runs each attempt as a child run of the fallback run" $ do
    (handler, events) <- recorder "fallbacks"
    let wrapped = withFallbacks defaultFallbackSettings (raising (throwIO (ValueError "boom"))) [returning "bar"]
    _ <- invoke wrapped (String "x") (Just (handlersConfig [handler]))
    starts <- chainStarts <$> events
    map startName starts `shouldBe` [Just "RunnableWithFallbacks", Just "raising", Just "returning_bar"]
    case starts of
      [root, first, second] -> map startParent [first, second] `shouldBe` replicate 2 (Just (startRunId root))
      _ -> expectationFailure "expected three chain starts"
  it "returns the output of the first runnable that succeeds" $
    property $ \(outcomes :: [Bool]) -> ioProperty $ do
      let candidate (i, ok) =
            if ok
              then returning (Text.pack (show i))
              else raising (throwIO (ValueError (Text.pack (show i))))
          numbered = zip [0 :: Int ..] (outcomes <> [True])
          expected = String (Text.pack (show (length (takeWhile not outcomes))))
      case map candidate numbered of
        first : rest -> do
          output <- invoke (withFallbacks defaultFallbackSettings first rest) Null Nothing
          pure (output === expected)
        [] -> pure (property True)
