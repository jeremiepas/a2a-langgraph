module LangChain.Core.Callbacks.BaseSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A chat model start carries its batches and run
-- * A tool end carries the output
-- * Merging keeps the two handler lists apart
-- * Removing a handler that is only in one list
-- * A repeated tag moves to the end

import Control.Exception (SomeException, displayException, toException)
import Data.Aeson (Value (Null, String), object, (.=))
import qualified Data.Map.Strict as Map
import LangChain.Core.Callbacks.Base
  ( CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , EventMeta (..)
  , HandlerIgnore (..)
  , LlmResponse (..)
  , RetryState (..)
  , RunId (..)
  , addHandler
  , addMetadata
  , addTags
  , copyManager
  , defaultHandlerIgnore
  , emptyManager
  , mergeManagers
  , noopHandler
  , removeHandler
  , removeMetadata
  , removeTags
  , setHandlers
  )
import LangChain.Core.Callbacks.TestSupport
  ( sampleEventMeta
  , scenarioParentRunId
  , scenarioRunId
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
      let message = MessageHuman (humanMessage (TextContent "hello"))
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
              sampleEventMeta
              (object ["id" .= (["chain"] :: [String])])
              Null
      handlerOn handler event `shouldReturn` ()

    it "raises EventNotImplemented on a chat model start" $ do
      let handler = noopHandler "noop"
          event =
            EvChatModelStart
              sampleEventMeta
              (object ["id" .= (["chat_model"] :: [String])])
              [[MessageHuman (humanMessage (TextContent "hello"))]]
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
              { eventRunId = scenarioRunId
              , eventParentRunId = Nothing
              , eventTags = ["alpha"]
              , eventMetadata = Map.fromList [("user_id", String "U1")]
              , eventName = Nothing
              , eventRunType = Nothing
              , eventToolCallId = Nothing
              }
          event =
            EvChatModelStart
              meta
              (object ["id" .= (["chat_model"] :: [String])])
              [[MessageHuman (humanMessage (TextContent "hello"))]]
              [["Human: hello"]]
              mempty
              mempty
              1
      case event of
        EvChatModelStart meta' _ batches _ _ _ _ -> do
          eventRunId meta' `shouldBe` scenarioRunId
          eventParentRunId meta' `shouldBe` Nothing
          eventTags meta' `shouldBe` ["alpha"]
          Map.lookup "user_id" (eventMetadata meta') `shouldBe` Just (String "U1")
          batches `shouldBe` [[MessageHuman (humanMessage (TextContent "hello"))]]
        _ -> expectationFailure "expected a chat model start"

    it "carries the tool output and the run identifier without a start-only field" $ do
      let event = EvToolEnd sampleEventMeta (object ["result" .= (2 :: Int)])
      case event of
        EvToolEnd meta output -> do
          eventRunId meta `shouldBe` scenarioRunId
          output `shouldBe` object ["result" .= (2 :: Int)]
        _ -> expectationFailure "expected a tool end"

  describe "CallbackManager" $ do
    it "removes a handler that appears in only one of the two lists" $ do
      let handler1 = noopHandler "h1"
          handler2 = noopHandler "h2"
          manager =
            emptyManager
              { managerHandlers = [handler1]
              , managerInheritableHandlers = [handler2]
              }
          afterFirst = removeHandler handler1 manager
          afterBoth = removeHandler handler2 afterFirst
      map handlerName (managerHandlers afterFirst) `shouldBe` []
      map handlerName (managerInheritableHandlers afterFirst)
        `shouldBe` ["h2"]
      map handlerName (managerHandlers afterBoth) `shouldBe` []
      map handlerName (managerInheritableHandlers afterBoth) `shouldBe` []

    it "merges h1/ih1 with h2/ih2 into two separate handler lists" $ do
      let handler1 = noopHandler "h1"
          inheritable1 = noopHandler "ih1"
          handler2 = noopHandler "h2"
          inheritable2 = noopHandler "ih2"
          left =
            emptyManager
              { managerHandlers = [handler1]
              , managerInheritableHandlers = [inheritable1]
              }
          right =
            emptyManager
              { managerHandlers = [handler2]
              , managerInheritableHandlers = [inheritable2]
              }
          merged = mergeManagers left right
      map handlerName (managerHandlers merged) `shouldBe` ["h1", "h2"]
      map handlerName (managerInheritableHandlers merged)
        `shouldBe` ["ih1", "ih2"]

    it "adds an inheritable handler to both lists and a local handler to one" $ do
      let manager =
            addHandler
              False
              (noopHandler "local")
              (addHandler True (noopHandler "h") emptyManager)
      map handlerName (managerHandlers manager) `shouldBe` ["h", "local"]
      map handlerName (managerInheritableHandlers manager) `shouldBe` ["h"]

    it "replaces both handler lists when the handlers are set" $ do
      let old =
            emptyManager
              { managerHandlers = [noopHandler "old"]
              , managerInheritableHandlers = [noopHandler "old-inheritable"]
              }
          manager =
            setHandlers
              True
              [noopHandler "a", noopHandler "b"]
              old
      map handlerName (managerHandlers manager) `shouldBe` ["a", "b"]
      map handlerName (managerInheritableHandlers manager)
        `shouldBe` ["a", "b"]
      map handlerName (managerHandlers old) `shouldBe` ["old"]

    it "moves a repeated tag to the end after adding a, b then a, c" $ do
      let manager =
            addTags True ["a", "c"] (addTags True ["a", "b"] emptyManager)
      managerTags manager `shouldBe` ["b", "a", "c"]
      managerInheritableTags manager `shouldBe` ["b", "a", "c"]

    it "removes a tag from both tag lists" $ do
      let manager =
            removeTags ["a"] (addTags True ["a", "b"] emptyManager)
      managerTags manager `shouldBe` ["b"]
      managerInheritableTags manager `shouldBe` ["b"]

    it "merges metadata per key and the nested lc_versions one level deeper" $ do
      let base =
            Map.fromList
              [ ("user_id", String "U1")
              , ("lc_versions", object ["core" .= ("1" :: String)])
              ]
          incoming =
            Map.fromList
              [ ("correlation_id", String "C1")
              , ("lc_versions", object ["openai" .= ("2" :: String)])
              ]
          manager =
            addMetadata
              True
              incoming
              emptyManager
                { managerMetadata = base
                , managerInheritableMetadata = base
                }
      Map.lookup "user_id" (managerMetadata manager)
        `shouldBe` Just (String "U1")
      Map.lookup "correlation_id" (managerMetadata manager)
        `shouldBe` Just (String "C1")
      Map.lookup "lc_versions" (managerMetadata manager)
        `shouldBe` Just
          ( object
              [ "core" .= ("1" :: String)
              , "openai" .= ("2" :: String)
              ]
          )

    it "lets the new lc_versions value win for a package present in both maps" $ do
      let base =
            Map.fromList
              [("lc_versions", object ["core" .= ("1" :: String)])]
          incoming =
            Map.fromList
              [("lc_versions", object ["core" .= ("2" :: String)])]
          manager =
            addMetadata
              False
              incoming
              emptyManager
                { managerMetadata = base
                }
      Map.lookup "lc_versions" (managerMetadata manager)
        `shouldBe` Just (object ["core" .= ("2" :: String)])

    it "removes a metadata key from both metadata maps" $ do
      let base = Map.fromList [("user_id", String "U1")]
          manager =
            removeMetadata
              ["user_id"]
              emptyManager
                { managerMetadata = base
                , managerInheritableMetadata = base
                }
      Map.lookup "user_id" (managerMetadata manager) `shouldBe` Nothing
      Map.lookup "user_id" (managerInheritableMetadata manager)
        `shouldBe` Nothing

    it "copies a manager so a change to the copy leaves the source unchanged" $ do
      let original = addHandler True (noopHandler "h1") emptyManager
          copied =
            addHandler True (noopHandler "h2") (copyManager original)
      map handlerName (managerHandlers original) `shouldBe` ["h1"]
      map handlerName (managerHandlers copied) `shouldBe` ["h1", "h2"]

-- | The failure every sample error event carries.
sampleFailure :: SomeException
sampleFailure = toException (userError "boom")

-- | One sample event of every constructor, with a name for the test report.
sampleEvents :: [(String, CallbackEvent)]
sampleEvents =
  [ ("EvLlmStart", EvLlmStart sampleEventMeta (object ["id" .= (["model"] :: [String])]) ["prompt"])
  , ( "EvChatModelStart"
    , EvChatModelStart
        sampleEventMeta
        (object ["id" .= (["chat_model"] :: [String])])
        [[MessageHuman (humanMessage (TextContent "hello"))]]
        [["Human: hello"]]
        mempty
        mempty
        1
    )
  , ( "EvLlmNewToken"
    , EvLlmNewToken sampleEventMeta "tok" (Just (AIChunk (aiMessageChunk (TextContent "tok"))))
    )
  , ("EvLlmEnd", EvLlmEnd sampleEventMeta (LlmResponse [] Nothing Null))
  , ("EvLlmError", EvLlmError sampleEventMeta sampleFailure Nothing)
  , ("EvChainStart", EvChainStart sampleEventMeta (object ["id" .= (["chain"] :: [String])]) Null)
  , ("EvChainEnd", EvChainEnd sampleEventMeta (object ["result" .= (1 :: Int)]))
  , ("EvChainError", EvChainError sampleEventMeta sampleFailure)
  , ("EvToolStart", EvToolStart sampleEventMeta (object ["id" .= (["tool"] :: [String])]) "input" Nothing)
  , ("EvToolEnd", EvToolEnd sampleEventMeta (object ["result" .= (2 :: Int)]))
  , ("EvToolError", EvToolError sampleEventMeta sampleFailure)
  , ( "EvRetrieverStart"
    , EvRetrieverStart sampleEventMeta (object ["id" .= (["retriever"] :: [String])]) "query"
    )
  , ("EvRetrieverEnd", EvRetrieverEnd sampleEventMeta [])
  , ("EvRetrieverError", EvRetrieverError sampleEventMeta sampleFailure)
  , ( "EvRetry"
    , EvRetry
        sampleEventMeta
        RetryState
          { retryAttempt = 2
          , retryLastFailure = Just sampleFailure
          , retryDelaySeconds = 1.5
          }
    )
  , ("EvText", EvText sampleEventMeta "text")
  , ("EvAgentAction", EvAgentAction sampleEventMeta (object ["tool" .= ("search" :: String)]))
  , ("EvAgentFinish", EvAgentFinish sampleEventMeta (object ["output" .= ("done" :: String)]))
  , ("EvCustom", EvCustom sampleEventMeta "event1" (object ["x" .= (1 :: Int)]))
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
  eventRunId meta `shouldBe` scenarioRunId
  eventParentRunId meta `shouldBe` Just scenarioParentRunId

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
