module LangChain.Core.Messages.UtilsSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A bare text becomes a human message
-- * A role and a content become a message
-- * The developer role marks the system message
-- * An OpenAI tool call is parsed
-- * A message survives the dictionary round trip
-- * Two messages render with their prefixes
-- * The XML form escapes the content
-- * An include name selects one message
-- * Excluding one tool call keeps the other
-- * Three human messages become one
-- * The separator is configurable
-- * Tool messages are never merged
-- * The first strategy keeps the first messages
-- * The last strategy keeps the system message
-- * A partial message is split at the budget
-- * A bare text becomes a user object
-- * Text blocks join under the string format
-- * An AI tool call becomes an OpenAI function
-- * An empty conversation is free
-- * A message with empty content costs its role and extras
-- * Names are counted unless turned off
-- * Three short messages


import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified LangChain.Core.Messages.AI as AI
import qualified LangChain.Core.Messages.Base as Base
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , NonStandardContentBlock (..)
  , TextContentBlock (..)
  )
import qualified LangChain.Core.Messages.Human as Human
import qualified LangChain.Core.Messages.System as System
import LangChain.Core.Messages.Tool
  ( MessageStatus (..)
  , ToolCall (..)
  , ToolMessage (..)
  , toolCall
  , toolCallTypeName
  )
import LangChain.Core.Messages.Types
  ( Message (..)
  , messageAdditionalKwargs
  , messageContent
  , messageId
  , messageName
  , messageToolCalls
  , messageType
  )
import LangChain.Core.Messages.Utils
  ( BufferFormat (..)
  , BufferOptions (..)
  , FilterOptions (..)
  , MessageLike (..)
  , MessageRunnable (..)
  , MessageType (..)
  , MessageView (..)
  , OpenAIOptions (..)
  , TextFormat (..)
  , TokenCountOptions (..)
  , TokenCounter (..)
  , ToolCallFilter (..)
  , TrimOptions (..)
  , TrimStrategy (..)
  , bufferFormatFromText
  , contentBlocks
  , convertToOpenAIMessages
  , convertToOpenAIMessagesList
  , countTokensApproximately
  , defaultBufferOptions
  , defaultFilterOptions
  , defaultOpenAIOptions
  , defaultTextSplitter
  , defaultTokenCountOptions
  , filterMessages
  , filterMessagesRunnable
  , getBufferString
  , mergeMessageRuns
  , mergeMessageRunsRunnable
  , messageWithContentBlocks
  , messagesFromJson
  , normalizeMessages
  , textFormatFromText
  , toMessageView
  , toMessages
  , tokenCounterFromText
  , trimMessages
  , trimMessagesRunnable
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
  )

spec :: Spec
spec = describe "LangChain.Core.Messages.Utils" $ do
  describe "toMessages" $ do
    it "turns the text 14.1 into a human message" $ do
      let result = toMessages [LikeText "14.1"]
      fmap (map messageType) result `shouldBe` Right ["human"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "14.1"]

    it "turns (system, 11.1) into a system message" $ do
      let result =
            toMessages [LikePair "system" (Base.TextContent "11.1")]
      fmap (map messageType) result `shouldBe` Right ["system"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "11.1"]

    it "marks a developer system message with __openai_role__ set to developer" $ do
      let input =
            object
              [ "role" .= ("developer" :: Text)
              , "content" .= ("6.1" :: Text)
              ]
          result = toMessages [LikeObject input]
      fmap (map messageType) result `shouldBe` Right ["system"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "6.1"]
      fmap (map messageAdditionalKwargs) result
        `shouldBe` Right
          [Map.fromList [("__openai_role__", String "developer")]]

    it "parses the 8.5 function call into name 8.4 and arguments {8.2:8.3}" $ do
      let input =
            object
              [ "role" .= ("assistant" :: Text)
              , "content"
                  .= [ object
                        [ "type" .= ("text" :: Text)
                        , "text" .= ("8.1" :: Text)
                        ]
                     ]
              , "tool_calls"
                  .= [ object
                        [ "type" .= ("function" :: Text)
                        , "id" .= ("8.5" :: Text)
                        , "function"
                            .= object
                              [ "name" .= ("8.4" :: Text)
                              , "arguments" .= ("{\"8.2\": \"8.3\"}" :: Text)
                              ]
                        ]
                     ]
              , "name" .= ("8.6" :: Text)
              ]
          result = toMessages [LikeObject input]
          expectedCall =
            ToolCall
              { toolCallId = Just "8.5"
              , toolCallName = "8.4"
              , toolCallArgs = object ["8.2" .= ("8.3" :: Text)]
              , toolCallType = Just toolCallTypeName
              }
      fmap (map messageType) result `shouldBe` Right ["ai"]
      fmap (map messageToolCalls) result `shouldBe` Right [[expectedCall]]
      fmap (map messageName) result `shouldBe` Right [Just "8.6"]
      fmap (map (Base.messageText . messageContent)) result
        `shouldBe` Right ["8.1"]

    it "refuses an unknown role with an error naming the accepted roles" $ do
      let input =
            object
              [ "role" .= ("wizard" :: Text)
              , "content" .= ("" :: Text)
              ]
      case toMessages [LikeObject input] of
        Left err -> do
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "Unexpected message type"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "human"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "developer"
        Right messages ->
          expectationFailure
            ("expected the unknown role to fail, got " <> show (map messageType messages))

    it "reads a constructor envelope through the class-name allowlist" $ do
      let envelope =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= ( ["langchain_core", "messages", "human", "HumanMessage"]
                         :: [Text]
                     )
              , "kwargs"
                  .= object
                    [ "content" .= ("envelope" :: Text)
                    , "id" .= ("e1" :: Text)
                    ]
              ]
          result = toMessages [LikeEnvelope envelope]
      fmap (map messageType) result `shouldBe` Right ["human"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "envelope"]
      fmap (map messageId) result `shouldBe` Right [Just "e1"]

    it "reads a chunk constructor envelope and converts it to its parent message" $ do
      let envelope =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= ( ["langchain_core", "messages", "ai", "AIMessageChunk"]
                         :: [Text]
                     )
              , "kwargs"
                  .= object
                    [ "type" .= ("AIMessageChunk" :: Text)
                    , "content" .= ("chunk" :: Text)
                    , "id" .= ("c1" :: Text)
                    , "tool_call_chunks" .= ([] :: [Value])
                    ]
              ]
          result = toMessages [LikeEnvelope envelope]
      fmap (map messageType) result `shouldBe` Right ["ai"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "chunk"]
      fmap (map messageId) result `shouldBe` Right [Just "c1"]

    it "reads a chat constructor envelope" $ do
      let envelope =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= ( ["langchain_core", "messages", "chat", "ChatMessage"]
                         :: [Text]
                     )
              , "kwargs"
                  .= object
                    [ "type" .= ("chat" :: Text)
                    , "role" .= ("custom" :: Text)
                    , "content" .= ("hello" :: Text)
                    , "id" .= ("chat1" :: Text)
                    ]
              ]
          result = toMessages [LikeEnvelope envelope]
      fmap (map messageType) result `shouldBe` Right ["chat"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "hello"]
      fmap (map messageId) result `shouldBe` Right [Just "chat1"]

  describe "messagesFromJson" $ do
    it "round-trips Hi with identifier 1 through messageToObject and messagesFromJson" $ do
      let base =
            Base.BaseMessage
              { Base.messageContent = Base.TextContent "Hi"
              , Base.messageAdditionalKwargs = Map.empty
              , Base.messageResponseMetadata = Map.empty
              , Base.messageName = Nothing
              , Base.messageId = Just "1"
              }
          message = MessageHuman (Human.HumanMessage base)
          dataObject = Base.messageToObject base "human"
          envelope = Base.messageToJson base "human"
      messagesFromJson [envelope] `shouldBe` Right [message]
      messagesFromJson [dataObject] `shouldBe` Right [message]

    it "refuses an unexpected type with an error naming it" $ do
      let value =
            object
              [ "type" .= ("wizard" :: Text)
              , "data" .= object []
              ]
      case messagesFromJson [value] of
        Left err -> do
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "wizard"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "unexpected message type"
        Right messages ->
          expectationFailure
            ("expected the unknown type to fail, got " <> show (map messageType messages))

  describe "toMessageView" $ do
    it "renders the content, tool calls and metadata of an AI message" $ do
      let call = toolCall (Just "1") "foo" (object ["a" .= (1 :: Int)])
          message =
            MessageAI
              ( AI.newAIMessage
                  ( (baseMessage (Base.TextContent "hi"))
                      { Base.messageAdditionalKwargs =
                          Map.fromList [("reasoning_content", String "thinking")]
                      , Base.messageResponseMetadata =
                          Map.fromList [("model_provider", String "openai")]
                      }
                  )
                  [call]
                  []
                  Nothing
              )
          view = toMessageView message
          expectedCall =
            object
              [ "name" .= ("foo" :: Text)
              , "args" .= object ["a" .= (1 :: Int)]
              , "id" .= ("1" :: Text)
              , "type" .= ("tool_call" :: Text)
              ]
      viewContent view `shouldBe` String "hi"
      viewToolCalls view `shouldBe` [expectedCall]
      viewToolCallChunks view `shouldBe` []
      viewInvalidToolCalls view `shouldBe` []
      viewAdditionalKwargs view
        `shouldBe` Map.fromList [("reasoning_content", String "thinking")]
      viewResponseMetadata view
        `shouldBe` Map.fromList [("model_provider", String "openai")]
      viewChunkPosition view `shouldBe` Nothing
      viewIsChunk view `shouldBe` False

  describe "contentBlocks" $ do
    it "turns a non-empty text into one text block" $ do
      contentBlocks (humanMessageWith (Base.TextContent "hello"))
        `shouldBe` [plainTextBlock "hello"]

    it "drops an empty text" $ do
      contentBlocks (humanMessageWith (Base.TextContent "")) `shouldBe` []

    it "keeps an existing block list" $ do
      let blocks = [plainTextBlock "a", plainTextBlock "b"]
      contentBlocks (humanMessageWithBlocks blocks) `shouldBe` blocks

  describe "normalizeMessages" $ do
    it "leaves the messages unchanged" $ do
      let message = Human.HumanMessage (baseMessage (Base.TextContent "x"))
      normalizeMessages [message] `shouldBe` [message]

  describe "messageWithContentBlocks" $ do
    it "replaces the content, records the output version and keeps the metadata" $ do
      let blocks = [plainTextBlock "block"]
          message =
            Human.HumanMessage
              ( (baseMessage (Base.TextContent "x"))
                  { Base.messageResponseMetadata =
                      Map.fromList [("keep", String "y")]
                  }
              )
          expected =
            Human.HumanMessage
              ( (baseMessage (Base.BlockContent blocks))
                  { Base.messageResponseMetadata =
                      Map.fromList
                        [ ("output_version", String "v1")
                        , ("keep", String "y")
                        ]
                  }
              )
      messageWithContentBlocks "v1" blocks message `shouldBe` expected

  describe "getBufferString" $ do
    it "renders Human: Hi, how are you? then AI: Good, how are you?" $ do
      getBufferString
        defaultBufferOptions
        [ humanMessageWith (Base.TextContent "Hi, how are you?")
        , aiMessageWith (Base.TextContent "Good, how are you?") []
        ]
        `shouldBe` Right "Human: Hi, how are you?\nAI: Good, how are you?"

    it "renders Is 5 &lt; 10 &amp; 10 &gt; 5? in the message element" $ do
      getBufferString
        (defaultBufferOptions {bufferFormat = XmlFormat})
        [humanMessageWith (Base.TextContent "Is 5 < 10 & 10 > 5?")]
        `shouldBe` Right
          "<message type=\"human\">Is 5 &lt; 10 &amp; 10 &gt; 5?</message>"

    it "abbreviates a 65-character call identifier in XML only" $ do
      let longId = "call_" <> Text.replicate 60 "x"
          expectedAbbreviation = Text.take 64 longId <> "..."
          messages =
            [ aiMessageWith
                (Base.TextContent "calling")
                [ toolCall
                    (Just longId)
                    "search"
                    (object ["query" .= ("weather" :: Text)])
                ]
            ]
          xmlResult =
            getBufferString
              (defaultBufferOptions {bufferFormat = XmlFormat})
              messages
          prefixResult = getBufferString defaultBufferOptions messages
      fmap (Text.isInfixOf expectedAbbreviation) xmlResult
        `shouldBe` Right True
      fmap (Text.isInfixOf longId) xmlResult `shouldBe` Right False
      fmap (Text.isInfixOf longId) prefixResult `shouldBe` Right True

    it "renders an AI tool call as a nested content and tool_call" $ do
      let messages =
            [ aiMessageWith
                (Base.TextContent "Let me check that")
                [ toolCall
                    (Just "call_1")
                    "get_weather"
                    (object ["city" .= ("NYC" :: Text)])
                ]
            ]
      getBufferString
        (defaultBufferOptions {bufferFormat = XmlFormat})
        messages
        `shouldBe` Right
          ( "<message type=\"ai\">\n"
              <> "  <content>Let me check that</content>\n"
              <> "  <tool_call id=\"call_1\" name=\"get_weather\">{\"city\": \"NYC\"}</tool_call>\n"
              <> "</message>"
          )

    it "truncates a plain-text document block to 500 characters" $ do
      let longText = Text.replicate 510 "a"
          block =
            NonStandardBlock
              NonStandardContentBlock
                { nonStandardBlockTyped = False
                , nonStandardBlockValue =
                    object
                      [ "type" .= ("text-plain" :: Text)
                      , "text" .= longText
                      ]
                , nonStandardBlockId = Nothing
                , nonStandardBlockIndex = Nothing
                }
          expected =
            "<message type=\"human\">"
              <> Text.replicate 500 "a"
              <> "...</message>"
      getBufferString
        (defaultBufferOptions {bufferFormat = XmlFormat})
        [humanMessageWithBlocks [block]]
        `shouldBe` Right expected

    it "refuses an unrecognised format naming prefix and xml" $ do
      case bufferFormatFromText "xm" of
        Left err -> do
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "Unrecognized format"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "prefix"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "xml"
        Right _ ->
          expectationFailure "expected the unrecognised format to fail"

  describe "filterMessages" $ do
    it "keeps only the human blur" $ do
      let system =
            systemMessageNamed
              (Base.TextContent "foo")
              (Just "blah")
              (Just "1")
          human =
            humanMessageNamed
              (Base.TextContent "bar")
              (Just "blur")
              (Just "2")
          options = defaultFilterOptions {filterIncludeNames = ["blur"]}
      filterMessages options [system, human] `shouldBe` [human]

    it "keeps call 1 and removes call 2 with its tool answer" $ do
      let call1 = toolCall (Just "1") "first" (object [])
          call2 = toolCall (Just "2") "second" (object [])
          ai = aiMessageWith (Base.TextContent "") [call1, call2]
          answer1 = toolAnswerWith (Base.TextContent "one") "1"
          answer2 = toolAnswerWith (Base.TextContent "two") "2"
          options = defaultFilterOptions {filterToolCalls = DropToolCalls ["2"]}
      filterMessages options [ai, answer1, answer2]
        `shouldBe` [aiMessageWith (Base.TextContent "") [call1], answer1]

    it "removes the matching tool_use block from the AI content" $ do
      let call1 = toolCall (Just "1") "first" (object [])
          call2 = toolCall (Just "2") "second" (object [])
          firstBlock = toolUseBlock "1"
          secondBlock = toolUseBlock "2"
          ai =
            aiMessageWith
              (Base.BlockContent [firstBlock, secondBlock])
              [call1, call2]
          expected =
            aiMessageWith (Base.BlockContent [firstBlock]) [call1]
          options = defaultFilterOptions {filterToolCalls = DropToolCalls ["2"]}
      filterMessages options [ai] `shouldBe` [expected]

    it "drops every AI message with tool calls and every tool message for all" $ do
      let aiWithCalls =
            aiMessageWith
              (Base.TextContent "")
              [toolCall (Just "1") "search" (object [])]
          aiWithoutCalls = aiMessageWith (Base.TextContent "plain") []
          answer = toolAnswerWith (Base.TextContent "one") "1"
          human = humanMessageWith (Base.TextContent "hi")
          options = defaultFilterOptions {filterToolCalls = DropAllToolCalls}
      filterMessages options [aiWithCalls, aiWithoutCalls, answer, human]
        `shouldBe` [aiWithoutCalls, human]

    it "includes and excludes by type name, concrete type and identifier" $ do
      let human =
            humanMessageNamed
              (Base.TextContent "hi")
              Nothing
              (Just "h1")
          system = systemMessageNamed (Base.TextContent "sys") Nothing Nothing
          ai = aiMessageWith (Base.TextContent "ai") []
      filterMessages
        (defaultFilterOptions {filterIncludeTypes = [NamedMessageType "human"]})
        [human, ai]
        `shouldBe` [human]
      filterMessages
        (defaultFilterOptions {filterIncludeTypes = [AIMessageType]})
        [human, ai]
        `shouldBe` [ai]
      filterMessages
        (defaultFilterOptions {filterExcludeTypes = [SystemMessageType]})
        [human, system]
        `shouldBe` [human]
      filterMessages
        (defaultFilterOptions {filterExcludeIds = ["h1"]})
        [human, system]
        `shouldBe` [system]

    it "does not change the input messages" $ do
      let call1 = toolCall (Just "1") "first" (object [])
          ai = aiMessageWith (Base.TextContent "") [call1]
          answer = toolAnswerWith (Base.TextContent "one") "1"
          original = [ai, answer]
          snapshot = original
          options = defaultFilterOptions {filterToolCalls = DropAllToolCalls}
      filterMessages defaultFilterOptions original `shouldBe` original
      filterMessages options original `shouldBe` []
      original `shouldBe` snapshot

  describe "mergeMessageRuns" $ do
    it "merges foo, bar and baz into foo\nbar\nbaz" $ do
      let messages =
            [ humanMessageWith (Base.TextContent "foo")
            , humanMessageWith (Base.TextContent "bar")
            , humanMessageWith (Base.TextContent "baz")
            ]
      mergeMessageRuns "\n" messages
        `shouldBe` Right
          [humanMessageWith (Base.TextContent "foo\nbar\nbaz")]

    it "merges the same three with <sep>" $ do
      let messages =
            [ humanMessageWith (Base.TextContent "foo")
            , humanMessageWith (Base.TextContent "bar")
            , humanMessageWith (Base.TextContent "baz")
            ]
      mergeMessageRuns "<sep>" messages
        `shouldBe` Right
          [humanMessageWith (Base.TextContent "foo<sep>bar<sep>baz")]

    it "produces a list when one side is a list" $ do
      let messages =
            [ humanMessageWith (Base.TextContent "foo")
            , humanMessageWith (Base.BlockContent [plainTextBlock "bar"])
            ]
      mergeMessageRuns "\n" messages
        `shouldBe` Right
          [ humanMessageWith
              ( Base.BlockContent
                  [plainTextBlock "foo", plainTextBlock "bar"]
              )
          ]

    it "keeps two tool messages apart" $ do
      let first = toolAnswerWith (Base.TextContent "one") "call_1"
          second = toolAnswerWith (Base.TextContent "two") "call_2"
      mergeMessageRuns "\n" [first, second]
        `shouldBe` Right [first, second]

    it "keeps the first response metadata and does not change the input" $ do
      let first =
            humanMessageWithMetadata
              (Base.TextContent "foo")
              (Map.fromList [("source", String "first")])
          second =
            humanMessageWithMetadata
              (Base.TextContent "bar")
              (Map.fromList [("source", String "second")])
          original = [first, second]
          snapshot = original
      mergeMessageRuns "\n" original
        `shouldBe` Right
          [ humanMessageWithMetadata
              (Base.TextContent "foo\nbar")
              (Map.fromList [("source", String "first")])
          ]
      original `shouldBe` snapshot

  describe "trimMessages" $ do
    it "keeps the system and the first human at 30 with strategy first" $ do
      trimMessages
        (trimOptions TrimFirst 30 dummyTrimCounter)
        trimConversation
        `shouldBe` Right [trimSystem, trimHuman "first"]

    it "keeps the system, the second human and the second AI at 30 with include system" $ do
      trimMessages
        ( (trimOptions TrimLast 30 dummyTrimCounter)
            { trimIncludeSystem = True
            }
        )
        trimConversation
        `shouldBe` Right [trimSystem, trimHuman "third", trimAiText "fourth"]

    it "keeps the system, the AI second text block, the second human and the second AI at 40" $ do
      trimMessages
        ( (trimOptions TrimLast 40 dummyTrimCounter)
            { trimIncludeSystem = True
            , trimAllowPartial = True
            }
        )
        trimConversation
        `shouldBe` Right
          [ trimSystem
          , trimAiBlocks
              "second"
              [plainTextBlock "This is the SECOND 4 token block."]
          , trimHuman "third"
          , trimAiText "fourth"
          ]

    it "splits a partial text with the configured splitter" $ do
      let messages =
            [humanMessageNamed (Base.TextContent "This is a long message") Nothing Nothing]
          options =
            (trimOptions TrimFirst 10 countCharacters)
              { trimAllowPartial = True
              , trimTextSplitter = Text.chunksOf 1
              }
      trimMessages options messages
        `shouldBe` Right
          [humanMessageNamed (Base.TextContent "This is a ") Nothing Nothing]

    it "splits the default text on newlines and keeps them" $ do
      defaultTextSplitter "one\ntwo\nthree"
        `shouldBe` ["one\n", "two\n", "three"]

    it "reads the approximate shortcut and refuses an unknown one" $ do
      case tokenCounterFromText "approximate" of
        Right CounterApproximate -> pure ()
        _ -> expectationFailure "expected the approximate shortcut"
      case tokenCounterFromText "invalid" of
        Left err ->
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "Invalid token_counter shortcut"
        Right _ ->
          expectationFailure "expected the unknown shortcut to fail"

    it "refuses start_on with first" $ do
      let result =
            trimMessages
              ( (trimOptions TrimFirst 30 dummyTrimCounter)
                  { trimStartOn = [NamedMessageType "human"]
                  }
              )
              trimConversation
      case result of
        Left err ->
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "start_on"
        Right _ ->
          expectationFailure "expected start_on with first to fail"

    it "refuses include_system with first" $ do
      let result =
            trimMessages
              ( (trimOptions TrimFirst 30 dummyTrimCounter)
                  { trimIncludeSystem = True
                  }
              )
              trimConversation
      case result of
        Left err ->
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "include_system"
        Right _ ->
          expectationFailure "expected include_system with first to fail"

  describe "runnable wrappers" $ do
    it "invokes filterMessagesRunnable on the same input as filterMessages" $ do
      let system =
            systemMessageNamed (Base.TextContent "foo") (Just "blah") (Just "1")
          human =
            humanMessageNamed (Base.TextContent "bar") (Just "blur") (Just "2")
          messages = [system, human]
          options = defaultFilterOptions {filterIncludeNames = ["blur"]}
      invokeMessageRunnable (filterMessagesRunnable options) messages
        `shouldBe` Right (filterMessages options messages)

    it "invokes mergeMessageRunsRunnable on the same input as mergeMessageRuns" $ do
      let messages =
            [ humanMessageWith (Base.TextContent "foo")
            , humanMessageWith (Base.TextContent "bar")
            , humanMessageWith (Base.TextContent "baz")
            ]
      invokeMessageRunnable (mergeMessageRunsRunnable "<sep>") messages
        `shouldBe` mergeMessageRuns "<sep>" messages

    it "invokes trimMessagesRunnable on the same input as trimMessages" $ do
      let options =
            (trimOptions TrimLast 30 dummyTrimCounter)
              { trimIncludeSystem = True
              }
      invokeMessageRunnable (trimMessagesRunnable options) trimConversation
        `shouldBe` trimMessages options trimConversation

  describe "convertToOpenAIMessages" $ do
    it "converts Hello to role user content Hello" $ do
      convertToOpenAIMessages defaultOpenAIOptions (LikeText "Hello")
        `shouldBe` Right
          ( object
              [ "role" .= ("user" :: Text)
              , "content" .= ("Hello" :: Text)
              ]
          )

    it "joins two text blocks with a newline under string" $ do
      let message =
            humanMessageWith
              ( Base.BlockContent
                  [ plainTextBlock "Hello"
                  , plainTextBlock "World"
                  ]
              )
      convertToOpenAIMessagesList defaultOpenAIOptions [LikeMessage message]
        `shouldBe` Right
          [ object
              [ "role" .= ("user" :: Text)
              , "content" .= ("Hello\nWorld" :: Text)
              ]
          ]

    it "writes the analyze call as a function with arguments text {baz:buz}" $ do
      let call =
            toolCall
              (Just "1")
              "analyze"
              (object ["baz" .= ("buz" :: Text)])
          message =
            MessageAI
              ( AI.newAIMessage
                  ( (baseMessage (Base.TextContent ""))
                      { Base.messageName = Just "helper"
                      }
                  )
                  [call]
                  []
                  Nothing
              )
      convertToOpenAIMessages defaultOpenAIOptions (LikeMessage message)
        `shouldBe` Right
          ( object
              [ "role" .= ("assistant" :: Text)
              , "name" .= ("helper" :: Text)
              , "content" .= ("" :: Text)
              , "tool_calls"
                  .= [ object
                        [ "type" .= ("function" :: Text)
                        , "id" .= ("1" :: Text)
                        , "function"
                            .= object
                              [ "name" .= ("analyze" :: Text)
                              , "arguments" .= ("{\"baz\": \"buz\"}" :: Text)
                              ]
                        ]
                     ]
              ]
          )

    it "wraps a text in one text block under block and keeps an empty content empty" $ do
      let options = defaultOpenAIOptions {openAITextFormat = TextFormatBlock}
          wrapped =
            convertToOpenAIMessages
              options
              (LikeMessage (humanMessageWith (Base.TextContent "Hello")))
          empty =
            convertToOpenAIMessages
              options
              (LikeMessage (humanMessageWith (Base.TextContent "")))
      wrapped
        `shouldBe` Right
          ( object
              [ "role" .= ("user" :: Text)
              , "content"
                  .= [ object
                        [ "type" .= ("text" :: Text)
                        , "text" .= ("Hello" :: Text)
                        ]
                     ]
              ]
          )
      empty
        `shouldBe` Right
          ( object
              [ "role" .= ("user" :: Text)
              , "content" .= ([] :: [Value])
              ]
          )

    it "copies the identifier only under include_id and copies a refusal" $ do
      let base =
            (baseMessage (Base.TextContent "done"))
              { Base.messageId = Just "m1"
              , Base.messageAdditionalKwargs =
                  Map.fromList [("refusal", String "I cannot help")]
              }
          message = MessageHuman (Human.HumanMessage base)
          plain =
            convertToOpenAIMessages defaultOpenAIOptions (LikeMessage message)
          withId =
            convertToOpenAIMessages
              (defaultOpenAIOptions {openAIIncludeId = True})
              (LikeMessage message)
      plain
        `shouldBe` Right
          ( object
              [ "role" .= ("user" :: Text)
              , "content" .= ("done" :: Text)
              , "refusal" .= ("I cannot help" :: Text)
              ]
          )
      withId
        `shouldBe` Right
          ( object
              [ "role" .= ("user" :: Text)
              , "content" .= ("done" :: Text)
              , "refusal" .= ("I cannot help" :: Text)
              , "id" .= ("m1" :: Text)
              ]
          )

    it "copies the call identifier of a tool message" $ do
      convertToOpenAIMessages
        defaultOpenAIOptions
        (LikeMessage (toolAnswerWith (Base.TextContent "one") "call_1"))
        `shouldBe` Right
          ( object
              [ "role" .= ("tool" :: Text)
              , "content" .= ("one" :: Text)
              , "tool_call_id" .= ("call_1" :: Text)
              ]
          )

    it "refuses an unknown text format naming string and block" $ do
      case textFormatFromText "xml" of
        Left err -> do
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "Unrecognized text_format"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "string"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "block"
        Right _ ->
          expectationFailure "expected the unknown text format to fail"

  describe "countTokensApproximately" $ do
    it "counts 0 for an empty list" $ do
      countTokensApproximately defaultTokenCountOptions []
        `shouldBe` 0

    it "counts 4 for one empty human" $ do
      countTokensApproximately
        defaultTokenCountOptions
        [LikeMessage (humanMessageWith (Base.TextContent ""))]
        `shouldBe` 4

    it "counts 21 for Hello, Hi there and How are you?" $ do
      let messages =
            [ LikeMessage (humanMessageWith (Base.TextContent "Hello"))
            , LikeMessage (aiMessageWith (Base.TextContent "Hi there") [])
            , LikeMessage
                (humanMessageWith (Base.TextContent "How are you?"))
            ]
      countTokensApproximately defaultTokenCountOptions messages
        `shouldBe` 21

    it "counts 17 with names and 14 without" $ do
      let messages =
            [ LikeMessage
                (humanMessageNamed
                  (Base.TextContent "Hello")
                  (Just "user")
                  Nothing)
            , LikeMessage
                (aiMessageNamed
                  (Base.TextContent "Hi there")
                  (Just "assistant"))
            ]
      countTokensApproximately defaultTokenCountOptions messages
        `shouldBe` 17
      countTokensApproximately
        (defaultTokenCountOptions {tokenCountName = False})
        messages
        `shouldBe` 14

    it "counts the tool calls of an AI message with a text content" $ do
      let call =
            toolCall
              (Just "1")
              "test_tool"
              (object ["foo" .= ("bar" :: Text)])
          messages =
            [ LikeMessage (aiMessageWith (Base.TextContent "") [call])
            , LikeMessage
                (humanMessageWith (Base.TextContent "Regular message"))
            ]
      countTokensApproximately defaultTokenCountOptions messages
        `shouldBe` 33

    it "counts one image block as 85 and not by its characters" $ do
      let hugeUrl = "data:image/png;base64," <> Text.replicate 10000 "a"
          image =
            NonStandardBlock
              NonStandardContentBlock
                { nonStandardBlockTyped = False
                , nonStandardBlockValue =
                    object
                      [ "type" .= ("image" :: Text)
                      , "url" .= hugeUrl
                      ]
                , nonStandardBlockId = Nothing
                , nonStandardBlockIndex = Nothing
                }
      countTokensApproximately
        defaultTokenCountOptions
        [LikeMessage (humanMessageWithBlocks [image])]
        `shouldBe` 89

    it "scales by total_tokens over the approximate count and clamps to [1.0, 1.25]" $ do
      let messages =
            [ LikeMessage (humanMessageWith (Base.TextContent "text"))
            , LikeMessage
                (aiMessageWithUsage
                  (Base.TextContent "text")
                  "openai"
                  100)
            , LikeMessage (humanMessageWith (Base.TextContent "text"))
            , LikeMessage
                (aiMessageWithUsage
                  (Base.TextContent "text")
                  "openai"
                  200)
            ]
          unscaled =
            countTokensApproximately defaultTokenCountOptions messages
          scaled =
            countTokensApproximately
              (defaultTokenCountOptions {tokenUseUsageScaling = True})
              messages
      unscaled `shouldBe` 24
      scaled `shouldBe` 30

    it "scales only the prefix up to the usage-bearing AI message" $ do
      let messages =
            [ LikeMessage (humanMessageWith (Base.TextContent "text"))
            , LikeMessage
                (aiMessageWithUsage
                  (Base.TextContent "text")
                  "openai"
                  100)
            , LikeMessage (humanMessageWith (Base.TextContent "text"))
            ]
          scaled =
            countTokensApproximately
              (defaultTokenCountOptions {tokenUseUsageScaling = True})
              messages
      scaled `shouldBe` 20

    it "does not scale a single message" $ do
      let messages =
            [ LikeMessage
                (aiMessageWithUsage (Base.TextContent "text") "openai" 100)
            ]
          unscaled =
            countTokensApproximately defaultTokenCountOptions messages
          scaled =
            countTokensApproximately
              (defaultTokenCountOptions {tokenUseUsageScaling = True})
              messages
      scaled `shouldBe` unscaled

-- | Build a human message with the given content.
humanMessageWith :: Base.Content -> Message
humanMessageWith content =
  MessageHuman (Human.HumanMessage (baseMessage content))

-- | Build a plain text content block.
plainTextBlock :: Text -> ContentBlock
plainTextBlock text =
  TextBlock
    TextContentBlock
      { textBlockText = text
      , textBlockAnnotations = []
      , textBlockId = Nothing
      , textBlockIndex = Nothing
      , textBlockExtras = Map.empty
      }

-- | Build a human message with the given name and identifier.
humanMessageNamed :: Base.Content -> Maybe Text -> Maybe Text -> Message
humanMessageNamed content name identifier =
  MessageHuman
    ( Human.HumanMessage
        ( (baseMessage content)
            { Base.messageName = name
            , Base.messageId = identifier
            }
        )
    )

-- | Build a system message with the given name and identifier.
systemMessageNamed :: Base.Content -> Maybe Text -> Maybe Text -> Message
systemMessageNamed content name identifier =
  MessageSystem
    ( System.SystemMessage
        ( (baseMessage content)
            { Base.messageName = name
            , Base.messageId = identifier
            }
        )
    )

-- | Build a tool message that answers the given call identifier.
toolAnswerWith :: Base.Content -> Text -> Message
toolAnswerWith content callId =
  MessageTool
    ToolMessage
      { toolMessageBase = baseMessage content
      , toolMessageCallId = callId
      , toolMessageArtifact = Nothing
      , toolMessageStatus = MessageSuccess
      }

-- | Build a provider @tool_use@ content block for the given call identifier.
toolUseBlock :: Text -> ContentBlock
toolUseBlock callId =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockTyped = False
      , nonStandardBlockValue =
          object
            [ "type" .= ("tool_use" :: Text)
            , "id" .= callId
            ]
      , nonStandardBlockId = Just callId
      , nonStandardBlockIndex = Nothing
      }

-- | Build a human message with the given content blocks.
humanMessageWithBlocks :: [ContentBlock] -> Message
humanMessageWithBlocks = humanMessageWith . Base.BlockContent

-- | Build an AI message with the given content and tool calls.
aiMessageWith :: Base.Content -> [ToolCall] -> Message
aiMessageWith content calls =
  MessageAI (AI.newAIMessage (baseMessage content) calls [] Nothing)

-- | Build an AI message with the given name.
aiMessageNamed :: Base.Content -> Maybe Text -> Message
aiMessageNamed content name =
  MessageAI
    ( AI.newAIMessage
        ((baseMessage content) {Base.messageName = name})
        []
        []
        Nothing
    )

-- | Build an AI message with a provider and a total token usage.
aiMessageWithUsage :: Base.Content -> Text -> Int -> Message
aiMessageWithUsage content provider total =
  MessageAI
    ( AI.newAIMessage
        ( (baseMessage content)
            { Base.messageResponseMetadata =
                Map.fromList [("model_provider", String provider)]
            }
        )
        []
        []
        ( Just
            AI.UsageMetadata
              { AI.usageInputTokens = 0
              , AI.usageOutputTokens = 0
              , AI.usageTotalTokens = total
              , AI.usageInputTokenDetails = Map.empty
              , AI.usageOutputTokenDetails = Map.empty
              , AI.usageTotalCost = Nothing
              }
        )
    )

-- | The five messages the trimming tests share.
--
-- The system message, both humans and the two AI messages cost ten tokens each
-- with 'dummyTrimCounter'; the first AI message has two text blocks and costs
-- fourteen.
trimConversation :: [Message]
trimConversation =
  [ trimSystem
  , trimHuman "first"
  , trimAiBlocks
      "second"
      [ plainTextBlock "This is the FIRST 4 token block."
      , plainTextBlock "This is the SECOND 4 token block."
      ]
  , trimHuman "third"
  , trimAiText "fourth"
  ]

-- | The system message of the trimming tests.
trimSystem :: Message
trimSystem =
  systemMessageNamed (Base.TextContent "This is a 4 token text.") Nothing Nothing

-- | A human message of the trimming tests with the given identifier.
trimHuman :: Text -> Message
trimHuman identifier =
  humanMessageNamed
    (Base.TextContent "This is a 4 token text.")
    Nothing
    (Just identifier)

-- | A text AI message of the trimming tests with the given identifier.
trimAiText :: Text -> Message
trimAiText identifier =
  aiMessageWithId (Base.TextContent "This is a 4 token text.") (Just identifier)

-- | A block AI message of the trimming tests with the given identifier.
trimAiBlocks :: Text -> [ContentBlock] -> Message
trimAiBlocks identifier blocks =
  aiMessageWithId (Base.BlockContent blocks) (Just identifier)

-- | Build an AI message with the given content and identifier.
aiMessageWithId :: Base.Content -> Maybe Text -> Message
aiMessageWithId content identifier =
  MessageAI
    ( AI.newAIMessage
        ((baseMessage content) {Base.messageId = identifier})
        []
        []
        Nothing
    )

-- | Count ten tokens for a text message and four tokens per block plus six for
-- a block message, following the Python @dummy_token_counter@.
dummyTrimCounter :: [Message] -> Int
dummyTrimCounter = sum . map messageCost
  where
    messageCost message =
      case messageContent message of
        Base.TextContent _ -> 10
        Base.BlockContent blocks -> 3 + 4 * length blocks + 3

-- | Count the characters of every message content.
countCharacters :: [Message] -> Int
countCharacters =
  sum . map (Text.length . Base.messageText . messageContent)

-- | Build trimming options with the given strategy, budget and list counter.
trimOptions :: TrimStrategy -> Int -> ([Message] -> Int) -> TrimOptions
trimOptions strategy maxTokens counter =
  TrimOptions
    { trimMaxTokens = maxTokens
    , trimCounter = CounterList counter
    , trimStrategy = strategy
    , trimAllowPartial = False
    , trimStartOn = []
    , trimEndOn = []
    , trimIncludeSystem = False
    , trimTextSplitter = defaultTextSplitter
    }

-- | Build a human message with the given response metadata.
humanMessageWithMetadata :: Base.Content -> Map.Map Text Value -> Message
humanMessageWithMetadata content metadata =
  MessageHuman
    ( Human.HumanMessage
        ( (baseMessage content)
            { Base.messageResponseMetadata = metadata
            }
        )
    )

-- | Build a message's common fields with no additional data.
baseMessage :: Base.Content -> Base.BaseMessage
baseMessage content =
  Base.BaseMessage
    { Base.messageContent = content
    , Base.messageAdditionalKwargs = Map.empty
    , Base.messageResponseMetadata = Map.empty
    , Base.messageName = Nothing
    , Base.messageId = Nothing
    }
