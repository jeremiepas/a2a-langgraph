module LangChain.Core.Callbacks.BaseSpec (spec) where

import Control.Exception (SomeException, displayException, toException)
import Data.Aeson (Value (Null, String), object, (.=))
import qualified Data.Map.Strict as Map
import LangChain.Core.Callbacks.Base
  ( CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , EventMeta (..)
  , HandlerIgnore (..)
  , LlmResponse (..)
  , RetryState (..)
  , RunId (..)
  , defaultHandlerIgnore
  , noopHandler
  )
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , MessageChunk (..)
  , aiMessageChunk
  , humanMessage
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldNotBe
  , shouldReturn
  , shouldSatisfy
  , shouldThrow
  )

-- | The tests of the callback vocabulary: the run identifier, the ignore flags,
-- the retry state and the event constructors.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.Base" $ do
  describe "RunId" $ do
    it "compares two identifiers of equal text as equal" $ do
      RunId "00000000-0000-0000-0000-000000000007"
        `shouldBe` RunId "00000000-0000-0000-0000-000000000007"

    it "compares two identifiers of different text as different" $ do
      RunId "00000000-0000-0000-0000-000000000007"
        `shouldNotBe` RunId "00000000-0000-0000-0000-000000000008"

  describe "HandlerIgnore" $ do
    it "ignores nothing by default" $ do
      defaultHandlerIgnore `shouldSatisfy` ignoresNothing

  describe "RetryState" $ do
    it "carries its attempt number, last failure and delay" $ do
      let failure = toException (userError "boom") :: SomeException
          state =
            RetryState
              { retryAttempt = 2
              , retryLastFailure = Just failure
              , retryDelaySeconds = 1.5
              }
      retryAttempt state `shouldBe` 2
      maybe False (const True) (retryLastFailure state) `shouldBe` True
      retryDelaySeconds state `shouldBe` 1.5

  describe "LlmResponse" $ do
    it "keeps the message of its one generation with its provider output and raw JSON" $ do
      let message = Human (humanMessage (TextContent "hello"))
          response =
            LlmResponse
              { llmResponseGenerations = [[message]]
              , llmResponseLlmOutput = Just (object ["token" .= ("hello" :: String)])
              , llmResponseRaw = object ["generations" .= ([] :: [Int])]
              }
      llmResponseGenerations response `shouldBe` [[message]]
      llmResponseLlmOutput response
        `shouldBe` Just (object ["token" .= ("hello" :: String)])
      llmResponseRaw response `shouldBe` object ["generations" .= ([] :: [Int])]

  describe "CallbackHandler" $ do
    it "keeps the name, the ignore record and the raise flag of a noop handler" $ do
      let handler = noopHandler "noop"
      handlerName handler `shouldBe` "noop"
      handlerIgnore handler `shouldBe` defaultHandlerIgnore
      handlerRaiseError handler `shouldBe` False

    it "receives a chain start without failing" $ do
      let handler = noopHandler "noop"
          event =
            EvChainStart
              sampleMeta
              (object ["id" .= (["chain"] :: [String])])
              Null
      handlerOn handler event `shouldReturn` ()

    it "raises EventNotImplemented on a chat model start" $ do
      let handler = noopHandler "noop"
          event =
            EvChatModelStart
              sampleMeta
              (object ["id" .= (["chat_model"] :: [String])])
              [[Human (humanMessage (TextContent "hello"))]]
              [["Human: hello"]]
              mempty
              mempty
              1
      handlerOn handler event
        `shouldThrow` (== EventNotImplemented "noop")

  describe "CallbackError" $ do
    it "shows a non-empty message for FileNotOpen" $ do
      displayException FileNotOpen `shouldSatisfy` (not . null)

  describe "CallbackEvent" $ do
    it "builds one event of every constructor and keeps the run and parent identifiers" $ do
      length sampleEvents `shouldBe` 19
      mapM_ keepsIdentifiers sampleEvents

    it "carries the batch, run identifier, tags and metadata of a chat model start" $ do
      let meta =
            EventMeta
              { eventRunId = sampleRunId
              , eventParentRunId = Nothing
              , eventTags = ["alpha"]
              , eventMetadata = Map.fromList [("user_id", String "U1")]
              }
          event =
            EvChatModelStart
              meta
              (object ["id" .= (["chat_model"] :: [String])])
              [[Human (humanMessage (TextContent "hello"))]]
              [["Human: hello"]]
              mempty
              mempty
              1
      case event of
        EvChatModelStart meta' _ batches _ _ _ _ -> do
          eventRunId meta' `shouldBe` sampleRunId
          eventParentRunId meta' `shouldBe` Nothing
          eventTags meta' `shouldBe` ["alpha"]
          Map.lookup "user_id" (eventMetadata meta') `shouldBe` Just (String "U1")
          batches `shouldBe` [[Human (humanMessage (TextContent "hello"))]]
        _ -> expectationFailure "expected a chat model start"

    it "carries the tool output and the run identifier without a start-only field" $ do
      let event = EvToolEnd sampleMeta (object ["result" .= (2 :: Int)])
      case event of
        EvToolEnd meta output -> do
          eventRunId meta `shouldBe` sampleRunId
          output `shouldBe` object ["result" .= (2 :: Int)]
        _ -> expectationFailure "expected a tool end"

-- | The identifier every sample event names.
sampleRunId :: RunId
sampleRunId = RunId "00000000-0000-0000-0000-000000000007"

-- | The parent identifier every sample event names.
sampleParentRunId :: RunId
sampleParentRunId = RunId "00000000-0000-0000-0000-000000000001"

-- | The metadata every sample event carries.
sampleMeta :: EventMeta
sampleMeta =
  EventMeta
    { eventRunId = sampleRunId
    , eventParentRunId = Just sampleParentRunId
    , eventTags = ["alpha"]
    , eventMetadata = Map.fromList [("user_id", String "U1")]
    }

-- | The failure every sample error event carries.
sampleFailure :: SomeException
sampleFailure = toException (userError "boom")

-- | One sample event of every constructor, with a name for the test report.
sampleEvents :: [(String, CallbackEvent)]
sampleEvents =
  [ ("EvLlmStart", EvLlmStart sampleMeta (object ["id" .= (["model"] :: [String])]) ["prompt"])
  , ( "EvChatModelStart"
    , EvChatModelStart
        sampleMeta
        (object ["id" .= (["chat_model"] :: [String])])
        [[Human (humanMessage (TextContent "hello"))]]
        [["Human: hello"]]
        mempty
        mempty
        1
    )
  , ( "EvLlmNewToken"
    , EvLlmNewToken sampleMeta "tok" (Just (AIChunk (aiMessageChunk (TextContent "tok"))))
    )
  , ("EvLlmEnd", EvLlmEnd sampleMeta (LlmResponse [] Nothing Null))
  , ("EvLlmError", EvLlmError sampleMeta sampleFailure Nothing)
  , ("EvChainStart", EvChainStart sampleMeta (object ["id" .= (["chain"] :: [String])]) Null)
  , ("EvChainEnd", EvChainEnd sampleMeta (object ["result" .= (1 :: Int)]))
  , ("EvChainError", EvChainError sampleMeta sampleFailure)
  , ("EvToolStart", EvToolStart sampleMeta (object ["id" .= (["tool"] :: [String])]) "input" Nothing)
  , ("EvToolEnd", EvToolEnd sampleMeta (object ["result" .= (2 :: Int)]))
  , ("EvToolError", EvToolError sampleMeta sampleFailure)
  , ( "EvRetrieverStart"
    , EvRetrieverStart sampleMeta (object ["id" .= (["retriever"] :: [String])]) "query"
    )
  , ("EvRetrieverEnd", EvRetrieverEnd sampleMeta [])
  , ("EvRetrieverError", EvRetrieverError sampleMeta sampleFailure)
  , ( "EvRetry"
    , EvRetry
        sampleMeta
        RetryState
          { retryAttempt = 2
          , retryLastFailure = Just sampleFailure
          , retryDelaySeconds = 1.5
          }
    )
  , ("EvText", EvText sampleMeta "text")
  , ("EvAgentAction", EvAgentAction sampleMeta (object ["tool" .= ("search" :: String)]))
  , ("EvAgentFinish", EvAgentFinish sampleMeta (object ["output" .= ("done" :: String)]))
  , ("EvCustom", EvCustom sampleMeta "event1" (object ["x" .= (1 :: Int)]))
  ]

-- | The event metadata of every callback event.
eventMetaOf :: CallbackEvent -> EventMeta
eventMetaOf = \case
  EvLlmStart meta _ _ -> meta
  EvChatModelStart meta _ _ _ _ _ _ -> meta
  EvLlmNewToken meta _ _ -> meta
  EvLlmEnd meta _ -> meta
  EvLlmError meta _ _ -> meta
  EvChainStart meta _ _ -> meta
  EvChainEnd meta _ -> meta
  EvChainError meta _ -> meta
  EvToolStart meta _ _ _ -> meta
  EvToolEnd meta _ -> meta
  EvToolError meta _ -> meta
  EvRetrieverStart meta _ _ -> meta
  EvRetrieverEnd meta _ -> meta
  EvRetrieverError meta _ -> meta
  EvRetry meta _ -> meta
  EvText meta _ -> meta
  EvAgentAction meta _ -> meta
  EvAgentFinish meta _ -> meta
  EvCustom meta _ _ -> meta

-- | Whether a sample event keeps the run and parent identifiers of its metadata.
keepsIdentifiers :: (String, CallbackEvent) -> IO ()
keepsIdentifiers (_, event) = do
  let meta = eventMetaOf event
  eventRunId meta `shouldBe` sampleRunId
  eventParentRunId meta `shouldBe` Just sampleParentRunId

-- | Whether a default ignore record opts out of no event category.
ignoresNothing :: HandlerIgnore -> Bool
ignoresNothing ignore =
  not (ignoreLlm ignore)
    && not (ignoreChatModel ignore)
    && not (ignoreChain ignore)
    && not (ignoreAgent ignore)
    && not (ignoreRetriever ignore)
    && not (ignoreRetry ignore)
    && not (ignoreCustomEvent ignore)
