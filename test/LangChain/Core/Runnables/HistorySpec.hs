-- | Tests for the message history of a runnable.
module LangChain.Core.Runnables.HistorySpec (spec) where

import Control.Exception (displayException, throwIO, try)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , aiMessage
  , humanMessage
  , messageFromValue
  , messageText
  , messageToValue
  )
import LangChain.Core.Runnables
import LangChain.Core.Runnables.TestSupport
import Test.Hspec hiding (parallel)
import Test.QuickCheck (ioProperty, property, (.&&.), (===))

-- | A human message.
human :: Text -> Message
human = MessageHuman . humanMessage . TextContent

-- | An AI message.
ai :: Text -> Message
ai = MessageAI . aiMessage . TextContent

-- | The configuration of a session.
session :: Text -> RunnableConfig
session name = defaultRunnableConfig {rcConfigurable = Map.fromList [("session_id", String name)]}

-- | The messages of a list value.
messagesIn :: Value -> [Message]
messagesIn = \case
  Array items -> mapMaybe messageFromValue (toList items)
  _ -> []

-- | The reply that repeats the human messages it is given.
echo :: [Message] -> Value
echo messages = String ("you said: " <> Text.intercalate "\n" [messageText m | m@(MessageHuman _) <- messages])

-- | A runnable that repeats the human messages of a list input.
echoList :: ValueRunnable
echoList = runnableLambda (\value _ -> pure (echo (messagesIn value)))

-- | A runnable that repeats the human messages under the @messages@ key.
echoMessagesKey :: ValueRunnable
echoMessagesKey = runnableLambda $ \value _ -> case value of
  Object fields | Just messages <- KeyMap.lookup "messages" fields -> pure (echo (messagesIn messages))
  _ -> pure (String "unexpected")

spec :: Spec
spec = describe "runnableWithMessageHistory" $ do
  it "builds and reads a hand-written history record" $ do
    store <- inMemoryHistory
    historyAddMessages store [human "a"]
    historyMessages store `shouldReturn` [human "a"]
    historyClear store
    historyMessages store `shouldReturn` []
  it "accumulates hello then good bye and stores human, AI, human, AI in session 1" $ do
    store <- inMemoryHistory
    let wrapped = runnableWithMessageHistory defaultHistoryOptions (const (pure store)) echoList
    invoke wrapped (String "hello") (Just (session "1")) `shouldReturn` String "you said: hello"
    invoke wrapped (String "good bye") (Just (session "1")) `shouldReturn` String "you said: hello\ngood bye"
    historyMessages store
      `shouldReturn` [human "hello", ai "you said: hello", human "good bye", ai "you said: hello\ngood bye"]
  it "passes the session_id configurable value to the factory" $ do
    seen <- inMemoryHistory
    let factory values = do
          historyAddMessages seen [human (Text.pack (show (Map.toList values)))]
          inMemoryHistory
        wrapped = runnableWithMessageHistory defaultHistoryOptions factory echoList
    _ <- invoke wrapped (String "hi") (Just (session "abc"))
    historyMessages seen `shouldReturn` [human "[(\"session_id\",String \"abc\")]"]
  it "reads a map input at messages and gives the wrapped runnable the map with history and new messages under that key" $ do
    store <- inMemoryHistory
    historyAddMessages store [human "old"]
    let options = defaultHistoryOptions {historyInputKey = Just "messages"}
        wrapped = runnableWithMessageHistory options (const (pure store)) echoMessagesKey
        input = object ["messages" .= [messageToValue (human "hello")], "other" .= (1 :: Int)]
    invoke wrapped input (Just (session "2")) `shouldReturn` String "you said: old\nhello"
    historyMessages store `shouldReturn` [human "old", human "hello", ai "you said: old\nhello"]
  it "reads input at input and puts old messages under history" $ do
    store <- inMemoryHistory
    let options = defaultHistoryOptions {historyInputKey = Just "input", historyMessagesKey = Just "history"}
        describeInput = runnableLambda $ \value _ -> case value of
          Object fields ->
            pure . String $
              Text.intercalate "|" $
                maybe [] (map messageText . messagesIn) (KeyMap.lookup "history" fields)
                  <> [text | Just (String text) <- [KeyMap.lookup "input" fields]]
          _ -> pure (String "unexpected")
        wrapped = runnableWithMessageHistory options (const (pure store)) describeInput
    invoke wrapped (object ["input" .= ("hello" :: Text)]) (Just (session "3")) `shouldReturn` String "hello"
    invoke wrapped (object ["input" .= ("good bye" :: Text)]) (Just (session "3"))
      `shouldReturn` String "hello|hello|good bye"
  it "converts a map output at its output key into an AI message" $ do
    store <- inMemoryHistory
    let options = defaultHistoryOptions {historyOutputKey = Just "answer"}
        answering = runnableLambda (\_ _ -> pure (object ["answer" .= ("yes" :: Text), "other" .= (1 :: Int)]))
        wrapped = runnableWithMessageHistory options (const (pure store)) answering
    _ <- invoke wrapped (String "hi") (Just (session "4"))
    historyMessages store `shouldReturn` [human "hi", ai "yes"]
  it "fails a missing session_id with the exact error message" $ do
    store <- inMemoryHistory
    let wrapped = runnableWithMessageHistory defaultHistoryOptions (const (pure store)) echoList
    outcome <- try (invoke wrapped (String "hi") Nothing)
    case outcome of
      Left failure ->
        displayException (failure :: RunnablesError)
          `shouldBe` "Missing keys ['session_id'] in config['configurable'] Expected keys are ['session_id'].When using via .invoke() or .stream(), pass in a config; e.g., chain.invoke({None: 'foo'}, {'configurable': {'session_id': '[your-value-here]'}})"
      Right _ -> expectationFailure "expected a failure"
  it "does not write to the store when the wrapped runnable fails" $ do
    store <- inMemoryHistory
    let failing = runnableLambda (\_ _ -> throwIO (ValueError "boom")) :: ValueRunnable
        wrapped = runnableWithMessageHistory defaultHistoryOptions (const (pure store)) failing
    invoke wrapped (String "hello") (Just (session "5")) `shouldThrow` (== ValueError "boom")
    historyMessages store `shouldReturn` []
  it "stores every input and every reply, in order" $
    property $ \(texts :: [String]) -> ioProperty $ do
      store <- inMemoryHistory
      let wrapped = runnableWithMessageHistory defaultHistoryOptions (const (pure store)) echoList
          inputs = map Text.pack texts
      mapM_ (\text -> invoke wrapped (String text) (Just (session "p"))) inputs
      stored <- historyMessages store
      let humans = [messageText m | m@(MessageHuman _) <- stored]
      pure (length stored === 2 * length inputs .&&. humans === inputs)
