module LangGraph.Interrupt.InterruptSpec (spec) where

import Control.Concurrent.STM (newTVarIO)
import Control.Exception (SomeException, fromException, try)
import Data.Aeson ((.=), object)
import Data.Aeson qualified as Aeson
import Data.Char (isHexDigit)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map (Map, empty, fromList)
import Data.Text (Text)
import qualified Data.Text as Text
import LangGraph.Interrupt (interrupt, InterruptContext (..))
import qualified LangGraph.Interrupt as InterruptId
import LangGraph.Types (GraphError (..), Interrupt (..), Value)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

-- | The tests of the identifier of an interrupt.
spec :: Spec
spec = describe "LangGraph.Interrupt" $ do
  it "is 32 hex characters" $ do
    let identifier = InterruptId.interruptId "namespace" 1
    Text.length identifier `shouldBe` 32
    identifier `shouldSatisfy` Text.all isHexDigit

  it "gives the same identifier for the same namespace and slot and a different one for a different slot" $ do
    let same = InterruptId.interruptId "namespace" 1
        other = InterruptId.interruptId "namespace" 2
    InterruptId.interruptId "namespace" 1 `shouldBe` same
    (same == other) `shouldBe` False

  it "surfaces an interrupt with its value and a non-empty identifier" $ do
    let surfaced =
          Interrupt
            { interruptValue = object ["value" .= (1 :: Int)]
            , interruptId = Just (InterruptId.interruptId "namespace" 0)
            , interruptResponseSchema = Nothing
            }
    interruptValue surfaced `shouldBe` object ["value" .= (1 :: Int)]
    interruptId surfaced `shouldSatisfy` nonEmpty

  describe "interrupt" $ do
    it "resumes two interrupts in call order, keeping the state empty after each interruption" $ do
      let namespace = "namespace"
          firstPrompt = string "First interrupt"
          secondPrompt = string "Second interrupt"
      state <- newIORef ([] :: [Value])
      let node :: InterruptContext -> IO [Value]
          node ctx = do
            first <- interrupt ctx firstPrompt
            second <- interrupt ctx secondPrompt
            writeIORef state [first, second]
            pure [first, second]
      -- The first run has no recorded answer, so the first interrupt is thrown
      -- and the state stays empty.
      (context1, recorded1) <- newContext namespace [] empty
      expectInterrupt (node context1) firstPrompt (InterruptId.interruptId namespace 0)
      readIORef state `shouldReturn` []
      readIORef recorded1 `shouldReturn` []
      -- The second run resumes the first interrupt and throws the second one,
      -- recording the first answer, and the state stays empty.
      (context2, recorded2) <- newContext namespace [string "step1"] empty
      expectInterrupt (node context2) secondPrompt (InterruptId.interruptId namespace 1)
      readIORef state `shouldReturn` []
      readIORef recorded2 `shouldReturn` [[string "step1"]]
      -- The third run resumes both interrupts in call order and completes,
      -- recording each answer in slot order: the first call records one
      -- answer, the second call records both, never reversed.
      (context3, recorded3) <- newContext namespace [string "step1", string "step2"] empty
      result <- node context3
      result `shouldBe` [string "step1", string "step2"]
      readIORef state `shouldReturn` [string "step1", string "step2"]
      readIORef recorded3 `shouldReturn` [[string "step1"], [string "step1", string "step2"]]

    it "returns the resume value supplied through a command to the interrupted call" $ do
      let namespace = "namespace"
          prompt = string "What is your age?"
      state <- newIORef ([] :: [Value])
      let node :: InterruptContext -> IO [Value]
          node ctx = do
            answer <- interrupt ctx prompt
            writeIORef state [answer]
            pure [answer]
      (context1, _) <- newContext namespace [] empty
      expectInterrupt (node context1) prompt (InterruptId.interruptId namespace 0)
      readIORef state `shouldReturn` []
      -- The resume value supplied through the command is returned to the
      -- interrupted call.
      (context2, _) <- newContext namespace [string "some input from a human!!!"] empty
      result <- node context2
      result `shouldBe` [string "some input from a human!!!"]
      readIORef state `shouldReturn` [string "some input from a human!!!"]

    it "resumes the second interrupt of a two-interrupt task first and gives each call its own value" $ do
      let namespace = "namespace"
          firstPrompt = string "First interrupt"
          secondPrompt = string "Second interrupt"
          id1 = InterruptId.interruptId namespace 1
      state <- newIORef ([] :: [Value])
      let node :: InterruptContext -> IO [Value]
          node ctx = do
            first <- interrupt ctx firstPrompt
            second <- interrupt ctx secondPrompt
            writeIORef state [first, second]
            pure [first, second]
      -- The second interrupt is answered by its identifier, which is matched
      -- before the answer slot order (where its slot holds a different value),
      -- so each call receives its own value.
      (context, _) <- newContext namespace [string "step1", string "slot2"]
        (fromList [(id1, string "step2")])
      result <- node context
      result `shouldBe` [string "step1", string "step2"]
      readIORef state `shouldReturn` [string "step1", string "step2"]

-- | Run an action and check that it throws a 'GraphInterrupt' carrying exactly
-- one interrupt with the given value and identifier.
expectInterrupt :: IO [Value] -> Value -> Text -> IO ()
expectInterrupt action prompt identifier = do
  outcome <- try action :: IO (Either SomeException [Value])
  case outcome of
    Left exc ->
      fromException exc `shouldBe`
        Just
          (GraphInterrupt
            [ Interrupt
                { interruptValue = prompt
                , interruptId = Just identifier
                , interruptResponseSchema = Nothing
                }
            ])
    Right _ -> fail "an interrupt must be thrown"

-- | Build an interrupt context with the given recorded answers and resume-by-
--   identifier answers.
--
-- The second component is a reference that logs each prefix written to the
-- resume channel by the context, in the order in which it is written.
newContext :: Text -> [Value] -> Map Text Value -> IO (InterruptContext, IORef [[Value]])
newContext namespace answers resumeById = do
  tAnswers <- newTVarIO answers
  tSlot <- newTVarIO 0
  recorded <- newIORef ([] :: [[Value]])
  pure
    ( InterruptContext
        { interruptNamespace = namespace
        , interruptAnswers = tAnswers
        , interruptResumeById = resumeById
        , interruptAnswerSlot = tSlot
        , interruptRecordAnswer = \prefix -> modifyIORef' recorded (\xs -> xs ++ [prefix])
        }
      , recorded
      )

-- | A text value.
string :: Text -> Value
string = Aeson.String

-- | Whether a maybe of text holds a non-empty text.
nonEmpty :: Maybe Text -> Bool
nonEmpty (Just text) = Text.length text > 0
nonEmpty Nothing = False
