module LangChain.Core.Messages.ToolSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import LangChain.Core.Messages.Tool
  ( ToolCall (..)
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
  )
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

-- | Read the type marker of a JSON object.
marker :: Value -> Maybe Text
marker (Object objectValue) =
  case KeyMap.lookup "type" objectValue of
    Just (String text) -> Just text
    _ -> Nothing
marker _ = Nothing
