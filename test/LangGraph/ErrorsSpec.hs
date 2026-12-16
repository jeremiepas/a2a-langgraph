module LangGraph.ErrorsSpec (spec) where

import Control.Exception (catch, throw)
import Control.Monad (forM_)
import Data.Text (Text)
import qualified Data.Text as T
import LangGraph.Errors
  ( ErrorCode (..)
  , LangGraphError (..)
  , errorCodeName
  , withTroubleshooting
  )
import LangGraph.Types (GraphError (InvalidUpdateError))
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

-- | The tests of the channel and loop errors.
spec :: Spec
spec = describe "LangGraph.Errors" $ do
  describe "ErrorCode" $ do
    it "enumerates the five error codes in the Python order" $ do
      [minBound :: ErrorCode .. maxBound] `shouldBe`
        [ GraphRecursionLimit
        , InvalidConcurrentGraphUpdate
        , InvalidGraphNodeReturnValue
        , MultipleSubgraphs
        , InvalidChatHistory
        ]
    it "renders each error code as its Python name" $ do
      let codes :: [(ErrorCode, Text)] =
            [ (GraphRecursionLimit, "GRAPH_RECURSION_LIMIT")
            , (InvalidConcurrentGraphUpdate, "INVALID_CONCURRENT_GRAPH_UPDATE")
            , (InvalidGraphNodeReturnValue, "INVALID_GRAPH_NODE_RETURN_VALUE")
            , (MultipleSubgraphs, "MULTIPLE_SUBGRAPHS")
            , (InvalidChatHistory, "INVALID_CHAT_HISTORY")
            ]
      forM_ codes $ \(code, name) -> errorCodeName code `shouldBe` name
  describe "withTroubleshooting" $ do
    it "builds the error message with the troubleshooting line" $ do
      let message = "At key 'count': Can receive only one value per step."
      withTroubleshooting InvalidConcurrentGraphUpdate message
        `shouldBe`
          message
            <> "\nFor troubleshooting, visit: https://docs.langchain.com/oss/python/langgraph/errors/INVALID_CONCURRENT_GRAPH_UPDATE"
    it "the invalid update message ends with the troubleshooting line" $ do
      let message = "At key 'count': Can receive only one value per step."
          full = withTroubleshooting InvalidConcurrentGraphUpdate message
          line = "For troubleshooting, visit: https://docs.langchain.com/oss/python/langgraph/errors/INVALID_CONCURRENT_GRAPH_UPDATE"
            :: Text
      -- The message and the newline precede the troubleshooting line.
      T.drop (T.length message + 1) full `shouldBe` line
  describe "LangGraphError" $ do
    it "shows a wrapped graph error as the message of the graph error" $ do
      let err = InvalidUpdateError "At key 'count': Can receive only one value per step."
      show (GraphError err) `shouldBe` show err
    it "reports an empty channel as its own error value, distinct from an invalid update" $ do
      let invalidUpdate =
            GraphError (InvalidUpdateError "At key 'count': Can receive only one value per step.")
      EmptyChannel `shouldNotBe` invalidUpdate
      show EmptyChannel `shouldNotBe` show invalidUpdate
      caught :: LangGraphError <- catch (throw EmptyChannel) (\c -> return c)
      caught `shouldBe` EmptyChannel
