module LangChain.Core.Messages.ToolSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import LangChain.Core.Messages.Tool
  ( ToolCall (..)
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
