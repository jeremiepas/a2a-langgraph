-- | Tests for the lifecycle listeners of a runnable: the start, end and error
-- listeners fire once for the run of the whole wrapped runnable, the run is
-- named after the wrapped chain, and the listeners fire inside a chain group
-- without replacing the callbacks already present in the configuration.
module LangChain.Core.Runnables.ListenersSpec (spec) where

import Control.Exception (throwIO)
import Data.Aeson (Value (..), object, (.=))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Callbacks.Base (CallbackSpec (..), emptyManager)
import LangChain.Core.Callbacks.Manager (ChainGroup (..), GroupOptions (..), RunManager (..), withChainGroup)
import LangChain.Core.Runnables
import LangChain.Core.Runnables.TestSupport
import LangChain.Core.Tracers.Schemas (Run (..))
import Test.Hspec hiding (parallel)
import Test.QuickCheck (ioProperty, property, (===))

-- | A step that returns its input, standing in for a prompt.
prompt :: ValueRunnable
prompt = withName "prompt" (runnableLambda (\value _ -> pure value))

-- | A step that returns @foo@, standing in for a chat model.
chatModel :: ValueRunnable
chatModel = withName "chat_model" (runnableLambda (\_ _ -> pure (String "foo")))

-- | The chain of the prompt and the chat model.
promptChat :: ValueRunnable
promptChat = sequenceToValue (runnableSequence (prompt :| [chatModel]))

-- | The input of the scenarios.
question :: Value
question = object ["question" .= ("Who are you?" :: Text)]

-- | Listeners that record the runs they receive, and the readers of the
-- start, end and error runs.
recording :: IO (Listeners, IO [Run], IO [Run], IO [Run])
recording = do
  starts <- newIORef []
  ends <- newIORef []
  errors <- newIORef []
  let record ref run = atomicModifyIORef' ref (\runs -> (run : runs, ()))
      readBack ref = reverse <$> readIORef ref
  pure
    ( Listeners (Just (record starts)) (Just (record ends)) (Just (record errors))
    , readBack starts
    , readBack ends
    , readBack errors
    )

-- | The one element of a list.
only :: IO [a] -> IO a
only action =
  action >>= \case
    [x] -> pure x
    other -> fail ("expected exactly one element, found " <> show (length other))

-- | Count the calls through a reference.
bump :: IORef Int -> IO ()
bump ref = atomicModifyIORef' ref (\n -> (n + 1, ()))

spec :: Spec
spec = describe "withListeners" $ do
  it "fires the start and end listeners once, with the run named RunnableSequence" $ do
    (listeners, starts, ends, errors) <- recording
    invoke (withListeners listeners promptChat) question Nothing `shouldReturn` String "foo"
    started <- only starts
    runName started `shouldBe` "RunnableSequence"
    runInputs started `shouldBe` question
    ended <- only ends
    runName ended `shouldBe` "RunnableSequence"
    runOutputs ended `shouldBe` Just (String "foo")
    errors `shouldReturn` []
  it "fires the error listener with the failure, and not the end listener" $ do
    (listeners, starts, ends, errors) <- recording
    let failing = withName "failing" (runnableLambda (\_ _ -> throwIO (ValueError "boom"))) :: ValueRunnable
    invoke (withListeners listeners failing) question Nothing `shouldThrow` (== ValueError "boom")
    started <- only starts
    runOutputs started `shouldBe` Nothing
    ends `shouldReturn` []
    failed <- only errors
    runName failed `shouldBe` "failing"
    runError failed `shouldBe` Just "ValueError \"boom\""
  it "fires the listeners once inside a chain group" $ do
    (listeners, starts, ends, _) <- recording
    groupId <- withChainGroup emptyManager "group" (GroupOptions (object []) [] Map.empty Nothing) $ \group -> do
      let config = defaultRunnableConfig {rcCallbacks = ManagerCallbacks (groupManager group)}
      invoke (withListeners listeners promptChat) question (Just config) `shouldReturn` String "foo"
      pure (runManagerId (groupRun group))
    started <- only starts
    runName started `shouldBe` "RunnableSequence"
    runParentId started `shouldBe` Just groupId
    _ <- only ends
    pure ()
  it "keeps the callbacks already present in the configuration" $ do
    (handler, events) <- recorder "present"
    (listeners, starts, ends, _) <- recording
    _ <- invoke (withListeners listeners promptChat) question (Just (handlersConfig [handler]))
    recorded <- events
    map startName (chainStarts recorded) `shouldBe` [Just "RunnableSequence", Just "prompt", Just "chat_model"]
    length (chainEnds recorded) `shouldBe` 3
    _ <- only starts
    _ <- only ends
    pure ()
  it "fires once per input of a batch" $
    property $ \(count :: Int) -> ioProperty $ do
      let inputs = replicate (count `mod` 6) question
      startCalls <- newIORef 0
      endCalls <- newIORef 0
      let listeners = Listeners (Just (const (bump startCalls))) (Just (const (bump endCalls))) Nothing
      _ <- batch (withListeners listeners promptChat) inputs Nothing
      fired <- (,) <$> readIORef startCalls <*> readIORef endCalls
      pure (fired === (length inputs, length inputs))
