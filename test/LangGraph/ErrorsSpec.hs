module LangGraph.ErrorsSpec (spec) where

import Control.Exception (catch, displayException, throw, toException)
import Control.Monad (forM_)
import Data.Text (Text)
import qualified Data.Text as T
import LangGraph.Checkpoint.Serde.Base (SerdeError (..))
import LangGraph.Errors
  ( ErrorCode (..)
  , LangGraphError (..)
  , NodeError (..)
  , UnknownInterruptReason (..)
  , errorCodeName
  , isBubbleUp
  , withTroubleshooting
  )
import LangGraph.Types
  ( Command (..)
  , Goto (GotoNodes)
  , GraphError (GraphInterrupt, InvalidUpdateError)
  )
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
  describe "UnknownInterruptReason" $ do
    it "renders each reason as its Python name" $ do
      show UnknownInterruptNotPending `shouldBe` "not_pending"
      show UnknownInterruptEmptyMap `shouldBe` "empty_map"
      show UnknownInterruptAmbiguous `shouldBe` "ambiguous"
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
    it "catches every case of the loop error" $ do
      let errors :: [LangGraphError] =
            [ GraphError (InvalidUpdateError "At key 'count': Can receive only one value per step.")
            , EmptyChannel
            , EmptyInput
            , GraphDrained "sigterm"
            , TaskNotFound "task-1"
            , UnknownInterrupt UnknownInterruptNotPending ["a1"] ["b2", "b3"]
            , ParentCommand (Command Nothing Nothing Nothing (GotoNodes []))
            , NodeCancelled "node-1"
            , ChannelRestoreFailed "chan-1" (UnknownEncoding "int")
            , DeltaHistoryMissing ["chan-1", "chan-2"]
            ]
      forM_ errors $ \err -> do
        caught <- catch (throw err) (\c -> return c)
        caught `shouldBe` err
    it "renders a drained run with its reason" $ do
      show (GraphDrained "sigterm") `shouldBe` "Graph drained: sigterm"
    it "renders a missing task with its identifier" $ do
      show (TaskNotFound "task-1") `shouldBe` "Task with id task-1 not found"
    it "renders a cancelled node with its name" $ do
      show (NodeCancelled "node-1") `shouldBe` "Node node-1 was cancelled"
    it "keeps the reason, the answer and the pending identifiers of an unknown interrupt" $ do
      let err = UnknownInterrupt UnknownInterruptNotPending ["a1"] ["b2", "b3"]
      caught :: LangGraphError <- catch (throw err) (\c -> return c)
      case caught of
        UnknownInterrupt reason answerIds pendingIds -> do
          reason `shouldBe` UnknownInterruptNotPending
          answerIds `shouldBe` ["a1"]
          pendingIds `shouldBe` ["b2", "b3"]
        _ -> error "expected an unknown interrupt"
  describe "NodeError" $ do
    it "catches a node error carrying the node name and its exception" $ do
      let ex = toException (InvalidUpdateError "boom")
      caught <- catch (throw (NodeError "node-1" ex)) (\c -> return c)
      nodeErrorName caught `shouldBe` "node-1"
      displayException (nodeErrorException caught) `shouldBe` displayException ex
    it "shows a node error with the node name and its exception" $ do
      let ex = toException (InvalidUpdateError "boom")
      show (NodeError "node-1" ex) `shouldBe` "Node node-1 raised: " ++ displayException ex
  describe "isBubbleUp" $ do
    it "is true for an interrupt, raised as is or wrapped, and a parent command" $ do
      isBubbleUp (toException (GraphInterrupt [])) `shouldBe` True
      isBubbleUp (toException (GraphError (GraphInterrupt []))) `shouldBe` True
      isBubbleUp (toException (ParentCommand (Command Nothing Nothing Nothing (GotoNodes [])))) `shouldBe` True
    it "is false for an ordinary failure" $ do
      isBubbleUp (toException (InvalidUpdateError "boom")) `shouldBe` False
      isBubbleUp (toException (GraphError (InvalidUpdateError "boom"))) `shouldBe` False
      isBubbleUp (toException (userError "boom")) `shouldBe` False
