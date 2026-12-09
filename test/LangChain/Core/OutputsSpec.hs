module LangChain.Core.OutputsSpec (spec) where

import Data.Aeson (Value, object, toJSON, (.=))
import Data.Aeson.Key (fromText)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangChain.Core.Outputs
  ( Content (..)
  , LCSerializable (..)
  , Message (..)
  , MessageChunk (..)
  , aiMessage
  , humanMessageChunk
  , lcNamespace
  )
import LangChain.Core.Outputs qualified as Outputs
import LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration (..)
  , ChatGenerationChunk (..)
  , addChatGenerationChunk
  , chatGeneration
  , mergeChatGenerationChunks
  )
import LangChain.Core.Outputs.ChatResult
  ( ChatResult (..)
  , GenerationValue (..)
  )
import LangChain.Core.Outputs.Generation
  ( Generation (..)
  , GenerationChunk (..)
  , mergeGenerationInfo
  )
import LangChain.Core.Outputs.LLMResult
  ( LLMResult (..)
  , flattenLLMResult
  )
import LangChain.Core.Outputs.RunInfo (RunId (..), RunInfo (..))
import LangChain.Core.Messages.Content (contentBlockFromValue)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the result types and their concatenation.
spec :: Spec
spec = do
  describe "LangChain.Core.Outputs.Generation" $ do
    it "Two text chunks concatenate their text and their info: concatenates Hel and lo to Hello and merges the info a and b" $ do
      let left =
            GenerationChunk
              { generationChunkText = "Hel"
              , generationChunkInfo = Just (info [("a", toJSON (1 :: Int))])
              }
          right =
            GenerationChunk
              { generationChunkText = "lo"
              , generationChunkInfo = Just (info [("b", toJSON (2 :: Int))])
              }
          expected =
            GenerationChunk
              { generationChunkText = "Hello"
              , generationChunkInfo =
                  Just (info [("a", toJSON (1 :: Int)), ("b", toJSON (2 :: Int))])
              }
      left <> right `shouldBe` expected

    it "concatenates two texts for the same key" $ do
      let merged =
            mergeGenerationInfo
              (Just (info [("k", toJSON ("a" :: Text))]))
              (Just (info [("k", toJSON ("b" :: Text))]))
      merged `shouldBe` Just (info [("k", toJSON ("ab" :: Text))])

    it "adds two integers for the same key" $ do
      let merged =
            mergeGenerationInfo
              (Just (info [("n", toJSON (1 :: Int))]))
              (Just (info [("n", toJSON (2 :: Int))]))
      merged `shouldBe` Just (info [("n", toJSON (3 :: Int))])

    it "takes the right value for a key outside the special cases" $ do
      let merged =
            mergeGenerationInfo
              (Just (info [("k", toJSON ("a" :: Text))]))
              (Just (info [("k", toJSON True)]))
      merged `shouldBe` Just (info [("k", toJSON True)])

    it "gives Nothing when both information maps are absent" $ do
      mergeGenerationInfo Nothing Nothing `shouldBe` Nothing

  describe "LangChain.Core.Outputs.ChatGeneration" $ do
    it "gives foo for a text content" $ do
      textOf (TextContent "foo") `shouldBe` "foo"

    it "gives foo for a list holding one string" $ do
      textOf (blocks ["foo"]) `shouldBe` "foo"

    it "gives foobar for two string elements" $ do
      textOf (blocks ["foo", "bar"]) `shouldBe` "foobar"

    it "gives foo for a typed text block" $ do
      textOf (blocks [block [("text", "foo"), ("type", "text")]])
        `shouldBe` "foo"

    it "The text of a chat generation follows the message content: gives foobar for a text, reasoning and text content" $ do
      let content =
            blocks
              [ block [("type", "text"), ("text", "foo")]
              , block [("type", "reasoning"), ("reasoning", "...")]
              , block [("type", "text"), ("text", "bar")]
              ]
      textOf content `shouldBe` "foobar"

    it "gives foo for a legacy text block without a type" $ do
      textOf (blocks [block [("text", "foo")]]) `shouldBe` "foo"

    it "gives foobar for a legacy text block and a string" $ do
      textOf (blocks [block [("text", "foo")], "bar"]) `shouldBe` "foobar"

    it "gives the empty string for an empty content list" $ do
      textOf (blocks []) `shouldBe` ""

    it "A message with no text gives an empty text: gives the empty string for a tool_use block" $ do
      let content =
            blocks
              [object [("type" .= ("tool_use" :: Text)), ("tool_use" .= object [])]]
      textOf content `shouldBe` ""

    it "keeps the generation info" $ do
      let generationInfo = info [("finish_reason", toJSON ("stop" :: Text))]
          generation = chatGeneration (assistant (TextContent "foo")) (Just generationInfo)
      chatGenerationInfo generation `shouldBe` Just generationInfo

  describe "LangChain.Core.Outputs.ChatGenerationChunk" $ do
    it "concatenates the messages and the generation info of two chat chunks" $ do
      let left = chunk "Hel" [("a", toJSON (1 :: Int))]
          right = chunk "lo" [("b", toJSON (2 :: Int))]
          expected =
            chunk
              "Hello"
              [("a", toJSON (1 :: Int)), ("b", toJSON (2 :: Int))]
      addChatGenerationChunk left right `shouldBe` Right expected

    it "Merging an empty chunk list gives nothing: returns Nothing for an empty chat chunk list" $ do
      mergeChatGenerationChunks [] `shouldBe` Right Nothing

    it "returns the single chunk for a one-element list and folds three chunks left to right" $ do
      let first = chunk "a" [("k", toJSON ("a" :: Text))]
          second = chunk "b" [("k", toJSON ("b" :: Text))]
          third = chunk "c" [("k", toJSON ("c" :: Text))]
          expected = chunk "abc" [("k", toJSON ("abc" :: Text))]
      mergeChatGenerationChunks [first] `shouldBe` Right (Just first)
      mergeChatGenerationChunks [first, second, third]
        `shouldBe` Right (Just expected)

  describe "LangChain.Core.Outputs.ChatResult" $ do
    it "holds the candidate generations and the provider output" $ do
      let generation = chatGeneration (assistant (TextContent "hello")) Nothing
          result = ChatResult [generation] (Just (object []))
      chatResultGenerations result `shouldBe` [generation]
      chatResultOutput result `shouldBe` Just (object [])

  describe "LangChain.Core.Outputs.LLMResult" $ do
    it "Flattening keeps token usage on the first prompt only: keeps token usage on the first prompt and gives the second an empty token usage" $ do
      let firstGeneration = plain "first"
          secondGeneration = plain "second"
          output =
            object
              ["token_usage" .= object ["total_tokens" .= (10 :: Int)]]
          result =
            LLMResult
              { llmResultGenerations = [[firstGeneration], [secondGeneration]]
              , llmResultOutput = Just output
              , llmResultRun = Nothing
              }
          expected =
            [ LLMResult
                { llmResultGenerations = [[firstGeneration]]
                , llmResultOutput = Just output
                , llmResultRun = Nothing
                }
            , LLMResult
                { llmResultGenerations = [[secondGeneration]]
                , llmResultOutput = Just (object ["token_usage" .= object []])
                , llmResultRun = Nothing
                }
            ]
      flattenLLMResult result `shouldBe` expected

    it "leaves the provider output absent when it is absent" $ do
      let result =
            LLMResult
              { llmResultGenerations = [[plain "first"], [plain "second"]]
              , llmResultOutput = Nothing
              , llmResultRun = Nothing
              }
      map llmResultOutput (flattenLLMResult result) `shouldBe` [Nothing, Nothing]

    it "compares two LLMResults equal when they differ only by run info" $ do
      let generation = plain "hello"
          result run =
            LLMResult
              { llmResultGenerations = [[generation]]
              , llmResultOutput = Just (object [])
              , llmResultRun = run
              }
      result (Just [RunInfo (RunId "run-1")])
        `shouldBe` result (Just [RunInfo (RunId "run-2")])

  describe "LangChain.Core.Outputs" $ do
    it "re-exports the result types and registers the current serialization namespaces" $ do
      let generationNamespace = ["langchain_core", "outputs", "generation"] :: [Text]
          chatGenerationNamespace =
            ["langchain_core", "outputs", "chat_generation"] :: [Text]
          outputNamespace = ["langchain", "schema", "output"] :: [Text]
          generation = Outputs.Generation "hello" Nothing
          generationChunk = Outputs.GenerationChunk "hello" Nothing
          assistantMessage = assistant (TextContent "hello")
          chat = Outputs.chatGeneration assistantMessage Nothing
          chatChunk = chunk "hello" []
          chatResult = Outputs.ChatResult [chat] Nothing
          runInfo = Outputs.RunInfo (RunId "run-1")
          llmResult =
            Outputs.LLMResult
              [[Outputs.ChatGenerationValue chat]]
              Nothing
              (Just [runInfo])
          typedValues =
            ( generation :: Outputs.Generation
            , generationChunk :: Outputs.GenerationChunk
            , chat :: Outputs.ChatGeneration
            , chatChunk :: Outputs.ChatGenerationChunk
            , chatResult :: Outputs.ChatResult
            , llmResult :: Outputs.LLMResult
            , runInfo :: Outputs.RunInfo
            )
      Outputs.generationText generation `shouldBe` "hello"
      Outputs.generationChunkText generationChunk `shouldBe` "hello"
      Outputs.chatGenerationText chat `shouldBe` "hello"
      Outputs.chatGenerationChunkMessage chatChunk
        `shouldBe` HumanChunk (humanMessageChunk (TextContent "hello"))
      Outputs.mergeGenerationInfo Nothing Nothing `shouldBe` Nothing
      Outputs.flattenLLMResult llmResult `shouldBe` [llmResult]
      Outputs.runInfoRunId runInfo `shouldBe` RunId "run-1"
      seq typedValues (pure ())
      lcNamespace (Proxy :: Proxy Outputs.Generation)
        `shouldBe` generationNamespace
      lcNamespace (Proxy :: Proxy Outputs.ChatGeneration)
        `shouldBe` chatGenerationNamespace
      lcNamespace (Proxy :: Proxy Outputs.ChatGenerationChunk)
        `shouldBe` chatGenerationNamespace
      lcNamespace (Proxy :: Proxy Outputs.LLMResult)
        `shouldBe` outputNamespace
      lcId (Proxy :: Proxy Outputs.Generation)
        `shouldBe` generationNamespace <> ["Generation"]
      lcId (Proxy :: Proxy Outputs.ChatGeneration)
        `shouldBe` chatGenerationNamespace <> ["ChatGeneration"]
      lcId (Proxy :: Proxy Outputs.ChatGenerationChunk)
        `shouldBe` chatGenerationNamespace <> ["ChatGenerationChunk"]
      lcId (Proxy :: Proxy Outputs.LLMResult)
        `shouldBe` outputNamespace <> ["LLMResult"]
      lcIsSerializable (Proxy :: Proxy Outputs.Generation) `shouldBe` True
      lcIsSerializable (Proxy :: Proxy Outputs.ChatGeneration) `shouldBe` True
      lcIsSerializable (Proxy :: Proxy Outputs.ChatGenerationChunk) `shouldBe` True
      lcIsSerializable (Proxy :: Proxy Outputs.LLMResult) `shouldBe` True

-- | Build a plain generation value from its text.
plain :: Text -> GenerationValue
plain text = PlainGeneration (Generation text Nothing)

-- | Build a generation information map from key and value pairs.
info :: [(Text, Value)] -> Map Text Value
info = Map.fromList

-- | Build an assistant message with the given content.
assistant :: Content -> Message
assistant = MessageAI . aiMessage

-- | The text a chat generation derives from the given content.
textOf :: Content -> Text
textOf content = chatGenerationText (chatGeneration (assistant content) Nothing)

-- | Build a human chat generation chunk with the given text and info.
chunk :: Text -> [(Text, Value)] -> ChatGenerationChunk
chunk text pairs =
  ChatGenerationChunk
    { chatGenerationChunkMessage =
        HumanChunk (humanMessageChunk (TextContent text))
    , chatGenerationChunkInfo = Just (info pairs)
    }

-- | Build one JSON block from key and value pairs.
-- | Build a block content from raw JSON blocks.
blocks :: [Value] -> Content
blocks = BlockContent . map contentBlockFromValue

block :: [(Text, Text)] -> Value
block = object . map (\(key, value) -> fromText key .= value)
