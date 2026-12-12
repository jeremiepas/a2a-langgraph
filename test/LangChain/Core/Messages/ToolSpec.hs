module LangChain.Core.Messages.ToolSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A plain tool call gains its type marker
-- * A tool message keeps its answer
-- * A list element that is not text or an object becomes text
-- * A tool error wins the merge


import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import LangChain.Core.Load (corePolicy, dumpd, loadAs)
import LangChain.Core.Messages.Base
  ( BaseMessage (..)
  , Content (..)
  , messageText
  )
import qualified LangChain.Core.Messages.Base as Base
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , TextContentBlock (..)
  )
import LangChain.Core.Messages.Tool
  ( MessageStatus (..)
  , ToolCall (..)
  , ToolMessage (..)
  , ToolMessageChunk (..)
  , coerceToolMessageCallId
  , coerceToolMessageContent
  , defaultToolChunkParser
  , defaultToolParser
  , invalidToolCall
  , invalidToolCallFromJson
  , invalidToolCallToJson
  , invalidToolCallTypeName
  , toolCall
  , toolCallChunk
  , toolCallChunkFromJson
  , toolCallChunkToJson
  , toolCallChunkTypeName
  , toolCallFromJson
  , toolCallToJson
  , toolCallTypeName
  , toolMessageChunkFromJson
  , toolMessageChunkToJson
  , toolMessageChunkType
  , toolMessageFromJson
  , toolMessageToJson
  , toolMessageType
  )
import LangChain.Core.Messages.Types (MessageChunk (..), addMessageChunk)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangChain.Core.Messages.Tool" $ do
  describe "type markers" $ do
    it "sets type tool_call on the factory" $ do
      toolCallType (toolCall (Just "abc") "foo" (object ["a" .= ("b" :: Text)]))
        `shouldBe` Just toolCallTypeName
      toolCallTypeName `shouldBe` "tool_call"

    it "writes the tool_call_chunk marker on the factory" $ do
      let chunk = toolCallChunk (Just "1") (Just "foo") (Just "{\"a\":1}") (Just 0)
      marker (toolCallChunkToJson chunk) `shouldBe` Just toolCallChunkTypeName
      toolCallChunkTypeName `shouldBe` "tool_call_chunk"

    it "writes the invalid_tool_call marker on the factory" $ do
      let call = invalidToolCall (Just "1") (Just "foo") (Just "{") Nothing
      marker (invalidToolCallToJson call)
        `shouldBe` Just invalidToolCallTypeName
      invalidToolCallTypeName `shouldBe` "invalid_tool_call"

  describe "defaultToolParser" $ do
    it "parses a valid call from valid arguments" $ do
      let rawCalls =
            [ object
                [ "id" .= ("call_1" :: Text)
                , "function"
                    .= object
                      [ "name" .= ("foo" :: Text)
                      , "arguments" .= ("{\"a\": 1}" :: Text)
                      ]
                ]
            ]
      defaultToolParser rawCalls
        `shouldBe` ( [toolCall (Just "call_1") "foo" (object ["a" .= (1 :: Int)])]
                   , []
                   )

    it "keeps the raw text of a broken call with no error" $ do
      let rawCalls =
            [ object
                [ "id" .= ("call_2" :: Text)
                , "function"
                    .= object
                      [ "name" .= ("bar" :: Text)
                      , "arguments" .= ("{" :: Text)
                      ]
                ]
            ]
      defaultToolParser rawCalls
        `shouldBe` ( []
                   , [invalidToolCall (Just "call_2") (Just "bar") (Just "{") Nothing]
                   )

    it "turns a raw call without arguments into an invalid call" $ do
      let rawCalls =
            [ object
                [ "id" .= ("call_3" :: Text)
                , "function" .= object ["name" .= ("baz" :: Text)]
                ]
            ]
      defaultToolParser rawCalls
        `shouldBe` ( []
                   , [invalidToolCall (Just "call_3") (Just "baz") Nothing Nothing]
                   )

  describe "defaultToolChunkParser" $ do
    it "reads the function shape into one chunk" $ do
      let rawCalls =
            [ object
                [ "id" .= ("1" :: Text)
                , "index" .= (0 :: Int)
                , "function"
                    .= object
                      [ "name" .= ("foo" :: Text)
                      , "arguments" .= ("{\"a\":" :: Text)
                      ]
                ]
            ]
      defaultToolChunkParser rawCalls
        `shouldBe` [toolCallChunk (Just "1") (Just "foo") (Just "{\"a\":") (Just 0)]

    it "leaves the name and arguments absent without a function object" $ do
      let rawCalls = [object ["id" .= ("1" :: Text), "index" .= (0 :: Int)]]
      defaultToolChunkParser rawCalls
        `shouldBe` [toolCallChunk (Just "1") Nothing Nothing (Just 0)]

  describe "ToolCall JSON" $ do
    it "round-trips a call with an identifier" $ do
      let call =
            toolCall
              (Just "abc")
              "foo"
              (object ["a" .= ("b" :: Text)])
          expected =
            object
              [ "name" .= ("foo" :: Text)
              , "args" .= object ["a" .= ("b" :: Text)]
              , "id" .= ("abc" :: Text)
              , "type" .= ("tool_call" :: Text)
              ]
      toolCallToJson call `shouldBe` expected
      toolCallFromJson expected `shouldBe` Right call

    it "round-trips a call without an identifier" $ do
      let call =
            toolCall
              Nothing
              "foo"
              (object ["a" .= ("b" :: Text)])
          expected =
            object
              [ "name" .= ("foo" :: Text)
              , "args" .= object ["a" .= ("b" :: Text)]
              , "id" .= (Nothing :: Maybe Text)
              , "type" .= ("tool_call" :: Text)
              ]
      toolCallToJson call `shouldBe` expected
      toolCallFromJson expected `shouldBe` Right call

  describe "ToolCallChunk JSON" $ do
    it "round-trips a chunk with an identifier" $ do
      let chunk = toolCallChunk (Just "1") (Just "foo") (Just "{\"a\":1}") (Just 0)
          expected =
            object
              [ "name" .= (Just "foo" :: Maybe Text)
              , "args" .= (Just "{\"a\":1}" :: Maybe Text)
              , "id" .= (Just "1" :: Maybe Text)
              , "index" .= (Just 0 :: Maybe Int)
              , "type" .= ("tool_call_chunk" :: Text)
              ]
      toolCallChunkToJson chunk `shouldBe` expected
      toolCallChunkFromJson expected `shouldBe` Right chunk

    it "round-trips a chunk without an identifier" $ do
      let chunk = toolCallChunk Nothing Nothing (Just "1}") (Just 0)
          expected =
            object
              [ "name" .= (Nothing :: Maybe Text)
              , "args" .= (Just "1}" :: Maybe Text)
              , "id" .= (Nothing :: Maybe Text)
              , "index" .= (Just 0 :: Maybe Int)
              , "type" .= ("tool_call_chunk" :: Text)
              ]
      toolCallChunkToJson chunk `shouldBe` expected
      toolCallChunkFromJson expected `shouldBe` Right chunk

  describe "InvalidToolCall JSON" $ do
    it "round-trips a call with an identifier and no error" $ do
      let call = invalidToolCall (Just "1") (Just "bar") (Just "{") Nothing
          expected =
            object
              [ "name" .= (Just "bar" :: Maybe Text)
              , "args" .= (Just "{" :: Maybe Text)
              , "id" .= (Just "1" :: Maybe Text)
              , "error" .= (Nothing :: Maybe Text)
              , "type" .= ("invalid_tool_call" :: Text)
              ]
      invalidToolCallToJson call `shouldBe` expected
      invalidToolCallFromJson expected `shouldBe` Right call

    it "round-trips a call without an identifier" $ do
      let call = invalidToolCall Nothing (Just "bar") (Just "{") (Just "boom")
          expected =
            object
              [ "name" .= (Just "bar" :: Maybe Text)
              , "args" .= (Just "{" :: Maybe Text)
              , "id" .= (Nothing :: Maybe Text)
              , "error" .= (Just "boom" :: Maybe Text)
              , "type" .= ("invalid_tool_call" :: Text)
              ]
      invalidToolCallToJson call `shouldBe` expected
      invalidToolCallFromJson expected `shouldBe` Right call

  describe "ToolMessage" $ do
    it "reports tool and ToolMessageChunk" $ do
      toolMessageType `shouldBe` "tool"
      toolMessageChunkType `shouldBe` "ToolMessageChunk"

    it "turns the element 7 into the text 7" $ do
      let content =
            coerceToolMessageContent
              (toJSON ([String "ok", toJSON (7 :: Int)] :: [Value]))
          message =
            ToolMessage
              { toolMessageBase = baseMessage content Nothing Nothing
              , toolMessageCallId = "call_1"
              , toolMessageArtifact = Nothing
              , toolMessageStatus = MessageSuccess
              }
      blockTexts (messageContent (toolMessageBase message))
        `shouldBe` ["ok", "7"]

    it "converts a non-text non-list content to text" $ do
      coerceToolMessageContent (toJSON (42 :: Int))
        `shouldBe` TextContent "42"
      coerceToolMessageContent (object ["foo" .= ("bar" :: Text)])
        `shouldBe` TextContent "{'foo': 'bar'}"

    it "keeps content 42, call_1, status error and the stdout artifact" $ do
      let artifact = object ["stdout" .= ("ok" :: Text)]
          message =
            ToolMessage
              { toolMessageBase =
                  baseMessage
                    (coerceToolMessageContent (toJSON (42 :: Int)))
                    Nothing
                    Nothing
              , toolMessageCallId = "call_1"
              , toolMessageArtifact = Just artifact
              , toolMessageStatus = MessageStatusError
              }
      messageText (messageContent (toolMessageBase message))
        `shouldBe` "42"
      toolMessageCallId message `shouldBe` "call_1"
      toolMessageStatus message `shouldBe` MessageStatusError
      toolMessageArtifact message `shouldBe` Just artifact

    it "defaults the status to success" $ do
      let value =
            object
              [ "type" .= ("tool" :: Text)
              , "data"
                  .= object
                    [ "content" .= ("foo" :: Text)
                    , "additional_kwargs" .= object []
                    , "response_metadata" .= object []
                    , "type" .= ("tool" :: Text)
                    , "name" .= (Nothing :: Maybe Text)
                    , "id" .= (Nothing :: Maybe Text)
                    , "tool_call_id" .= ("call_1" :: Text)
                    , "artifact" .= (Nothing :: Maybe Value)
                    ]
              ]
      toolMessageStatus <$> toolMessageFromJson value
        `shouldBe` Right MessageSuccess

    it "stores a numeric or UUID call identifier as text" $ do
      coerceToolMessageCallId (toJSON (7 :: Int)) `shouldBe` "7"
      coerceToolMessageCallId
        (String "123e4567-e89b-12d3-a456-426614174000")
        `shouldBe` "123e4567-e89b-12d3-a456-426614174000"

    it "writes and reads back a tool message" $ do
      let artifact = object ["stdout" .= ("ok" :: Text)]
          message =
            ToolMessage
              { toolMessageBase = baseMessage (TextContent "foo") Nothing (Just "1")
              , toolMessageCallId = "call_1"
              , toolMessageArtifact = Just artifact
              , toolMessageStatus = MessageStatusError
              }
          dataObject =
            object
              [ "content" .= ("foo" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("tool" :: Text)
              , "name" .= (Nothing :: Maybe Text)
              , "id" .= ("1" :: Text)
              , "tool_call_id" .= ("call_1" :: Text)
              , "artifact" .= artifact
              , "status" .= ("error" :: Text)
              ]
          expected =
            object
              [ "type" .= ("tool" :: Text)
              , "data" .= dataObject
              ]
      toolMessageToJson message `shouldBe` expected
      toolMessageFromJson expected `shouldBe` Right message

    it "writes and reads back a tool message chunk" $ do
      let message =
            ToolMessageChunk
              ( ToolMessage
                  { toolMessageBase = baseMessage (TextContent "foo") Nothing Nothing
                  , toolMessageCallId = "call_1"
                  , toolMessageArtifact = Nothing
                  , toolMessageStatus = MessageSuccess
                  }
              )
          dataObject =
            object
              [ "content" .= ("foo" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("ToolMessageChunk" :: Text)
              , "name" .= (Nothing :: Maybe Text)
              , "id" .= (Nothing :: Maybe Text)
              , "tool_call_id" .= ("call_1" :: Text)
              , "artifact" .= (Nothing :: Maybe Value)
              , "status" .= ("success" :: Text)
              ]
          expected =
            object
              [ "type" .= ("ToolMessageChunk" :: Text)
              , "data" .= dataObject
              ]
      toolMessageChunkToJson message `shouldBe` expected
      toolMessageChunkFromJson expected `shouldBe` Right message

  describe "serialization" $ do
    it "writes and reads back a tool message and chunk with dumpd and load" $ do
      let artifact = object ["stdout" .= ("ok" :: Text)]
          message =
            ToolMessage
              { toolMessageBase = baseMessage (TextContent "foo") Nothing (Just "1")
              , toolMessageCallId = "call_1"
              , toolMessageArtifact = Just artifact
              , toolMessageStatus = MessageStatusError
              }
          chunk = ToolMessageChunk message
      loadAs corePolicy (dumpd message) `shouldBe` Right message
      loadAs corePolicy (dumpd chunk) `shouldBe` Right chunk

  describe "chunk addition" $ do
    it "wins error over success on the same call identifier" $ do
      let first =
            toolChunkFor (TextContent "ok") "call_1" Nothing MessageSuccess
          other =
            toolChunkFor (TextContent "") "call_1" Nothing MessageStatusError
          expected =
            toolChunkFor (TextContent "ok") "call_1" Nothing MessageStatusError
      addMessageChunk first [other] `shouldBe` Right expected

    it "merges the artifact and refuses two different call identifiers" $ do
      let first =
            toolChunkFor
              (TextContent "")
              "call_1"
              (Just (object ["a" .= (1 :: Int)]))
              MessageSuccess
          other =
            toolChunkFor
              (TextContent "")
              "call_1"
              (Just (object ["b" .= (2 :: Int)]))
              MessageSuccess
          expected =
            toolChunkFor
              (TextContent "")
              "call_1"
              (Just (object ["a" .= (1 :: Int), "b" .= (2 :: Int)]))
              MessageSuccess
          different =
            toolChunkFor (TextContent "") "call_2" Nothing MessageSuccess
      addMessageChunk first [other] `shouldBe` Right expected
      addMessageChunk first [different]
        `shouldBe` Left
          ( Base.MessageError
              "Cannot concatenate ToolMessageChunks with different tool call identifiers."
          )

    it "merges a list of tool chunks into one" $ do
      let first = toolChunkFor (TextContent "a") "call_1" Nothing MessageSuccess
          others =
            [ toolChunkFor (TextContent "b") "call_1" Nothing MessageSuccess
            , toolChunkFor (TextContent "c") "call_1" Nothing MessageSuccess
            ]
          expected =
            toolChunkFor (TextContent "abc") "call_1" Nothing MessageSuccess
      addMessageChunk first others `shouldBe` Right expected

    it "merges two equal scalar artifacts" $ do
      let first =
            toolChunkFor (TextContent "") "call_1" (Just (Number 42)) MessageSuccess
          other =
            toolChunkFor (TextContent "") "call_1" (Just (Number 42)) MessageSuccess
          expected =
            toolChunkFor (TextContent "") "call_1" (Just (Number 42)) MessageSuccess
      addMessageChunk first [other] `shouldBe` Right expected

-- | Build a tool message chunk with the common fields the tests use.
toolChunkFor :: Content -> Text -> Maybe Value -> MessageStatus -> MessageChunk
toolChunkFor content callId artifact status =
  ToolChunk
    ( ToolMessageChunk
        ToolMessage
          { toolMessageBase = baseMessage content Nothing Nothing
          , toolMessageCallId = callId
          , toolMessageArtifact = artifact
          , toolMessageStatus = status
          }
    )

-- | Build a tool message with the common fields the tests use.
baseMessage :: Content -> Maybe Text -> Maybe Text -> BaseMessage
baseMessage content name identifier =
  BaseMessage
    { messageContent = content
    , messageAdditionalKwargs = mempty
    , messageResponseMetadata = mempty
    , messageName = name
    , messageId = identifier
    }

-- | Read the text of every block of a content.
blockTexts :: Content -> [Text]
blockTexts (TextContent text) = [text]
blockTexts (BlockContent blocks) = map blockText blocks

-- | Read the text of one content block.
blockText :: ContentBlock -> Text
blockText (TextBlock block) = textBlockText block
blockText (NonStandardBlock _) = "<non-standard>"
blockText _ = ""

-- | Read the type marker of a JSON object.
marker :: Value -> Maybe Text
marker (Object objectValue) =
  case KeyMap.lookup "type" objectValue of
    Just (String text) -> Just text
    _ -> Nothing
marker _ = Nothing
