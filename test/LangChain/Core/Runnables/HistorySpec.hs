-- | Tests for the history layer.
module LangChain.Core.Runnables.HistorySpec (spec) where

import Control.Concurrent.MVar (newMVar, modifyMVar_, withMVar)
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

import LangChain.Core.Runnables.History
  ( HistoryOptions (..)
  , MessageHistory (..)
  )

-- | A hand-written 'MessageHistory' over an in-memory list of messages.
newMemoryHistory :: [Text] -> IO (MessageHistory Text)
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
    hist <- newMemoryHistory ["a", "b"]
    msgs <- historyMessages hist
    msgs `shouldBe` ["a", "b"]
  it "appends messages and reads them back" $ do
    hist <- newMemoryHistory ["a"]
    historyAddMessages hist ["b", "c"]
    msgs <- historyMessages hist
    msgs `shouldBe` ["a", "b", "c"]
  it "clears the store" $ do
    hist <- newMemoryHistory ["a", "b"]
    historyClear hist
    msgs <- historyMessages hist
    msgs `shouldBe` []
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
