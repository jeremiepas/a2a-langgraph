-- | Tests for the history layer.
module LangChain.Core.Runnables.HistorySpec (spec) where

import Control.Concurrent.MVar (newMVar, modifyMVar_, withMVar)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec (Spec, describe, it, shouldBe)

import LangChain.Core.Runnables.Base (Runnable (..), ValueRunnable, fromFunction, invoke)
import LangChain.Core.Runnables.Config (Error (..), RunnableConfig (..), defaultRunnableConfig)
import LangChain.Core.Runnables.History
  ( HistoryOptions (..)
  , MessageHistory (..)
  , aiMessage
  , defaultHistoryOptions
  , humanMessage
  , runnableWithMessageHistory
  )

-- | The configuration of session 1.
sessionConfig :: RunnableConfig ()
sessionConfig = defaultRunnableConfig { metadata = [("session_id", "1")] }

-- | The text of the messages of a given type, in a list of message values.
contents :: Text -> [Value] -> [Text]
contents ty msgs =
  [ c
  | Object m <- msgs
  , Just (String t) <- [KeyMap.lookup "type" m]
  , t == ty
  , Just (String c) <- [KeyMap.lookup "content" m]
  ]

-- | A runnable that repeats the human messages of a message list.
echoHuman :: ValueRunnable
echoHuman = fromFunction $ \v -> case v of
  Array items -> String ("you said: " <> T.intercalate "\n" (contents "human" (toList items)))
  _ -> String "unexpected"

-- | A runnable that always fails.
failingRunnable :: ValueRunnable
failingRunnable = Runnable Nothing (\_ _ -> Left (Error "boom")) Nothing Nothing

-- | A hand-written 'MessageHistory' over an in-memory list of messages.
newMemoryHistory :: [a] -> IO (MessageHistory a)
newMemoryHistory initial = do
  var <- newMVar initial
  return
    MessageHistory
      { historyMessages = withMVar var (pure . id)
      , historyAddMessages = \msgs -> modifyMVar_ var $ \current -> pure (current ++ msgs)
      , historyClear = modifyMVar_ var $ \_ -> pure []
      }

spec :: Spec
spec = describe "MessageHistory" $ do
  it "builds and reads a hand-written history record" $ do
    hist <- newMemoryHistory ["a", "b" :: Text]
    msgs <- historyMessages hist
    msgs `shouldBe` ["a", "b"]
  it "appends messages and reads them back" $ do
    hist <- newMemoryHistory ["a" :: Text]
    historyAddMessages hist ["b", "c"]
    msgs <- historyMessages hist
    msgs `shouldBe` ["a", "b", "c"]
  it "clears the store" $ do
    hist <- newMemoryHistory ["a", "b" :: Text]
    historyClear hist
    msgs <- historyMessages hist
    msgs `shouldBe` []
  describe "runnableWithMessageHistory" $ do
    it "accumulates hello then good bye and stores human, AI, human, AI in session 1" $ do
      store <- newMemoryHistory []
      let wrapped = runnableWithMessageHistory defaultHistoryOptions (const (pure store)) echoHuman
      first <- pure (invoke wrapped sessionConfig (String "hello"))
      first `shouldBe` Right (String "you said: hello")
      second <- pure (invoke wrapped sessionConfig (String "good bye"))
      second `shouldBe` Right (String "you said: hello\ngood bye")
      stored <- historyMessages store
      stored
        `shouldBe` [ humanMessage "hello"
                   , aiMessage "you said: hello"
                   , humanMessage "good bye"
                   , aiMessage "you said: hello\ngood bye"
                   ]
    it "reads a map input at messages and prepends the stored history" $ do
      store <- newMemoryHistory [humanMessage "old", aiMessage "older"]
      let opts = defaultHistoryOptions {historyInputKey = Just "messages"}
          wrapped = runnableWithMessageHistory opts (const (pure store)) echoHuman
          input = object ["messages" .= [humanMessage "hello"]]
      invoke wrapped sessionConfig input `shouldBe` Right (String "you said: old\nhello")
    it "reads input at input and puts old messages under history" $ do
      store <- newMemoryHistory []
      let opts =
            defaultHistoryOptions
              { historyInputKey = Just "input"
              , historyMessagesKey = Just "history"
              }
          describeInput = fromFunction $ \v -> case v of
            Object m ->
              String
                ( T.intercalate
                    "|"
                    ( [ c | Just (Array h) <- [KeyMap.lookup "history" m], c <- contents "human" (toList h) ++ contents "ai" (toList h)]
                        ++ [t | Just (String t) <- [KeyMap.lookup "input" m]]
                    )
                )
            _ -> String "unexpected"
          wrapped = runnableWithMessageHistory opts (const (pure store)) describeInput
      invoke wrapped sessionConfig (object ["input" .= ("hello" :: Text)])
        `shouldBe` Right (String "hello")
      invoke wrapped sessionConfig (object ["input" .= ("good bye" :: Text)])
        `shouldBe` Right (String "hello|hello|good bye")
    it "converts a string output to an AI message and a map output at its output key" $ do
      store <- newMemoryHistory []
      let opts = defaultHistoryOptions {historyOutputKey = Just "answer"}
          wrapped =
            runnableWithMessageHistory opts (const (pure store)) $
              fromFunction (const (object ["answer" .= ("yes" :: Text), "other" .= (1 :: Int)]))
      invoke wrapped sessionConfig (String "hi")
        `shouldBe` Right (object ["answer" .= ("yes" :: Text), "other" .= (1 :: Int)])
      stored <- historyMessages store
      stored `shouldBe` [humanMessage "hi", aiMessage "yes"]
    it "fails a missing session_id with the exact error message" $ do
      store <- newMemoryHistory []
      let wrapped = runnableWithMessageHistory defaultHistoryOptions (const (pure store)) echoHuman
      case invoke wrapped defaultRunnableConfig (String "hi") of
        Left (Error msg) ->
          msg
            `shouldBe`
            "Missing keys ['session_id'] in config['configurable'] Expected keys are ['session_id'].When using via .invoke() or .stream(), pass in a config; e.g., chain.invoke({None: 'foo'}, {'configurable': {'session_id': '[your-value-here]'}})"
        Right _ -> fail "expected a failure"
    it "does not write to the store when the wrapped runnable fails" $ do
      store <- newMemoryHistory []
      let wrapped = runnableWithMessageHistory defaultHistoryOptions (const (pure store)) failingRunnable
      invoke wrapped sessionConfig (String "hello") `shouldBe` Left (Error "boom")
      stored <- historyMessages store
      stored `shouldBe` []
  describe "HistoryOptions" $ do
    it "builds with its fields and reads them back" $ do
      let opts =
            HistoryOptions
              { historySessionField = "session_id"
              , historyFields = ["session_id"]
              , historyInputKey = Just "messages"
              , historyOutputKey = Just "answer"
              , historyMessagesKey = Nothing
              }
      historySessionField opts `shouldBe` "session_id"
      historyFields opts `shouldBe` ["session_id"]
      historyInputKey opts `shouldBe` Just "messages"
      historyOutputKey opts `shouldBe` Just "answer"
      historyMessagesKey opts `shouldBe` Nothing
