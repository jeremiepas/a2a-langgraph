module LangChain.Core.Messages.UtilsSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified LangChain.Core.Messages.AI as AI
import qualified LangChain.Core.Messages.Base as Base
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , NonStandardContentBlock (..)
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
  , MessageType (..)
  , ToolCallFilter (..)
  , bufferFormatFromText
  , defaultBufferOptions
  , defaultFilterOptions
  , filterMessages
  , getBufferString
  , messagesFromJson
  , toMessages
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
                { nonStandardBlockValue =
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

-- | Build a human message with the given content.
humanMessageWith :: Base.Content -> Message
humanMessageWith content =
  MessageHuman (Human.HumanMessage (baseMessage content))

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
      { nonStandardBlockValue =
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
