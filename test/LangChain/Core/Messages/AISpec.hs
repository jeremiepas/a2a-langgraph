module LangChain.Core.Messages.AISpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * Raw provider calls split into valid and invalid calls
-- * Usage with details
-- * Usage without details
-- * Two usages add
-- * Details add key by key
-- * Subtraction floors at zero
-- * Two argument fragments join at the same index
-- * A complete chunk becomes a tool call
-- * Usage adds across AI chunks
-- * A provider identifier wins
-- * An AI chunk becomes an AI message


import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangChain.Core.Load (corePolicy, dumpd, lcId, loadAs)
import LangChain.Core.Messages.AI
  ( AIMessage (..)
  , AIMessageChunk (..)
  , ChunkPosition (..)
  , UsageMetadata (..)
  , addUsage
  , subtractUsage
  , aiMessageChunkFromJson
  , aiMessageChunkToJson
  , aiMessageChunkType
  , aiMessageFromJson
  , aiMessageToJson
  , aiMessageType
  , addAIMessageChunks
  , newAIMessage
  , newAIMessageChunk
  , usageMetadataFromJson
  , usageMetadataToJson
  )
import LangChain.Core.Messages.Base
  ( BaseMessage (..)
  , Content (..)
  )
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , NonStandardContentBlock (..)
  , TextContentBlock (..)
  )
import LangChain.Core.Messages.Tool
  ( ToolCall (..)
  , ToolCallChunk
  , invalidToolCall
  , toolCall
  , toolCallChunk
  , toolCallTypeName
  )
import LangChain.Core.Messages.Types
  ( Message (..)
  , MessageChunk (..)
  , addMessageChunk
  , messageChunkToMessage
  , messageText
  , messageToChunk
  )
import LangChain.Core.Messages.Utils
  ( contentBlocks
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangChain.Core.Messages.AI" $ do
  describe "type names" $ do
    it "reports ai and AIMessageChunk" $ do
      aiMessageType `shouldBe` "ai"
      aiMessageChunkType `shouldBe` "AIMessageChunk"

  describe "AIMessage tool calls" $ do
    it "completes a plain tool call with the tool_call marker" $ do
      let plain =
            ToolCall
              { toolCallId = Just "abc"
              , toolCallName = "foo"
              , toolCallArgs = object ["a" .= ("b" :: String)]
              , toolCallType = Nothing
              }
          message =
            newAIMessage
              (baseMessage (TextContent ""))
              [plain]
              []
              Nothing
      aiToolCalls message
        `shouldBe` [ toolCall
                       (Just "abc")
                       "foo"
                       (object ["a" .= ("b" :: String)])
                   ]
      map toolCallType (aiToolCalls message) `shouldBe` [Just toolCallTypeName]

    it "splits two raw provider calls into one valid foo call and one invalid bar call" $ do
      let rawCalls =
            toJSON
              ( [ object
                    [ "function"
                        .= object
                          [ "name" .= ("foo" :: String)
                          , "arguments" .= ("{\"a\": 1}" :: String)
                          ]
                    ]
                , object
                    [ "function"
                        .= object
                          [ "name" .= ("bar" :: String)
                          , "arguments" .= ("{" :: String)
                          ]
                    ]
                ]
                  :: [Value]
              )
          base =
            (baseMessage (TextContent ""))
              { messageAdditionalKwargs =
                  Map.fromList [("tool_calls", rawCalls)]
              }
          message = newAIMessage base [] [] Nothing
      aiToolCalls message
        `shouldBe` [toolCall Nothing "foo" (object ["a" .= (1 :: Int)])]
      aiInvalidToolCalls message
        `shouldBe` [invalidToolCall Nothing (Just "bar") (Just "{") Nothing]

    it "adds a tool call from a content block" $ do
      let block =
            NonStandardBlock
              NonStandardContentBlock
                { nonStandardBlockTyped = False
                , nonStandardBlockValue =
                    object
                      [ "type" .= ("tool_call" :: String)
                      , "name" .= ("foo" :: String)
                      , "args" .= object ["a" .= (1 :: Int)]
                      , "id" .= ("1" :: String)
                      ]
                , nonStandardBlockId = Just "1"
                , nonStandardBlockIndex = Nothing
                }
          message =
            newAIMessage
              (baseMessage (BlockContent [block]))
              []
              []
              Nothing
      aiToolCalls message
        `shouldBe` [ toolCall
                       (Just "1")
                       "foo"
                       (object ["a" .= (1 :: Int)])
                   ]

  describe "AIMessageChunk tool calls" $ do
    it "parses one complete tool call chunk into a foo call with identifier 1" $ do
      let chunk = toolCallChunk (Just "1") (Just "foo") (Just "{\"a\": 1}") (Just 0)
          message =
            newAIMessageChunk
              (newAIMessage (baseMessage (TextContent "")) [] [] Nothing)
              [chunk]
              Nothing
      aiToolCalls (aiChunkMessage message)
        `shouldBe` [ toolCall
                       (Just "1")
                       "foo"
                       (object ["a" .= (1 :: Int)])
                   ]
      aiInvalidToolCalls (aiChunkMessage message) `shouldBe` []
      aiChunkToolCallChunks message `shouldBe` [chunk]

    it "turns a missing argument text into an empty object" $ do
      let chunk = toolCallChunk Nothing (Just "foo") Nothing (Just 0)
          message =
            newAIMessageChunk
              (newAIMessage (baseMessage (TextContent "")) [] [] Nothing)
              [chunk]
              Nothing
      aiToolCalls (aiChunkMessage message)
        `shouldBe` [toolCall Nothing "foo" (object [])]

    it "turns a non-object argument into an invalid call" $ do
      let chunk = toolCallChunk Nothing (Just "foo") (Just "[1]") (Just 0)
          message =
            newAIMessageChunk
              (newAIMessage (baseMessage (TextContent "")) [] [] Nothing)
              [chunk]
              Nothing
      aiInvalidToolCalls (aiChunkMessage message)
        `shouldBe` [invalidToolCall Nothing (Just "foo") (Just "[1]") Nothing]

    it "completes an incomplete object" $ do
      let chunk = toolCallChunk Nothing (Just "foo") (Just "{\"a\": 1") (Just 0)
          message =
            newAIMessageChunk
              (newAIMessage (baseMessage (TextContent "")) [] [] Nothing)
              [chunk]
              Nothing
      aiToolCalls (aiChunkMessage message)
        `shouldBe` [toolCall Nothing "foo" (object ["a" .= (1 :: Int)])]
      aiInvalidToolCalls (aiChunkMessage message) `shouldBe` []

    it "completes an incomplete nested object and array" $ do
      let chunk =
            toolCallChunk
              (Just "1")
              (Just "foo")
              (Just "{\"a\": {\"b\": [1, 2")
              (Just 0)
          message =
            newAIMessageChunk
              (newAIMessage (baseMessage (TextContent "")) [] [] Nothing)
              [chunk]
              Nothing
      aiToolCalls (aiChunkMessage message)
        `shouldBe`
          [ toolCall
              (Just "1")
              "foo"
              (object ["a" .= object ["b" .= [1 :: Int, 2]]])
          ]

    it "closes an unfinished string" $ do
      let chunk = toolCallChunk Nothing (Just "foo") (Just "{\"a\": \"b") (Just 0)
          message =
            newAIMessageChunk
              (newAIMessage (baseMessage (TextContent "")) [] [] Nothing)
              [chunk]
              Nothing
      aiToolCalls (aiChunkMessage message)
        `shouldBe` [toolCall Nothing "foo" (object ["a" .= ("b" :: Text)])]

    it "drops a trailing comma" $ do
      let chunk = toolCallChunk Nothing (Just "foo") (Just "{\"a\": 1,") (Just 0)
          message =
            newAIMessageChunk
              (newAIMessage (baseMessage (TextContent "")) [] [] Nothing)
              [chunk]
              Nothing
      aiToolCalls (aiChunkMessage message)
        `shouldBe` [toolCall Nothing "foo" (object ["a" .= (1 :: Int)])]

    it "converts an AI chunk x with identifier 1 to an AI message without chunks" $ do
      let chunk =
            newAIMessageChunk
              ( newAIMessage
                  ((baseMessage (TextContent "x")) {messageId = Just "1"})
                  []
                  []
                  Nothing
              )
              [ toolCallChunk
                  (Just "1")
                  (Just "foo")
                  (Just "{\"a\": 1}")
                  (Just 0)
              ]
              (Just ChunkLast)
          expected =
            newAIMessage
              ((baseMessage (TextContent "x")) {messageId = Just "1"})
              [toolCall (Just "1") "foo" (object ["a" .= (1 :: Int)])]
              []
              Nothing
      messageChunkToMessage (AIChunk chunk) `shouldBe` MessageAI expected

    it "converts an AI chunk to an AI message and back with the content kept" $ do
      let chunk =
            newAIMessageChunk
              ( newAIMessage
                  ((baseMessage (TextContent "x")) {messageId = Just "1"})
                  []
                  []
                  Nothing
              )
              [ toolCallChunk
                  (Just "1")
                  (Just "foo")
                  (Just "{\"a\": 1}")
                  (Just 0)
              ]
              (Just ChunkLast)
          message = messageChunkToMessage (AIChunk chunk)
      messageText message `shouldBe` "x"
      fmap (messageText . messageChunkToMessage) (messageToChunk message)
        `shouldBe` Just "x"

  describe "AI chunk addition" $ do
    it "sums 4/6/10 with input audio 1, cache read 1, output audio 1 and reasoning 2" $ do
      let first = aiChunkFor Nothing (TextContent "") Nothing Nothing
          second =
            aiChunkFor
              Nothing
              (TextContent "")
              (Just (usageMetadata 2 3 5 Map.empty Map.empty))
              Nothing
          third =
            aiChunkFor
              Nothing
              (TextContent "")
              ( Just
                  ( usageMetadata
                      2
                      3
                      5
                      (Map.fromList [("audio" :: Text, 1), ("cache_read", 1)])
                      (Map.fromList [("audio" :: Text, 1), ("reasoning", 2)])
                  )
              )
              Nothing
          expected =
            usageMetadata
              4
              6
              10
              (Map.fromList [("audio" :: Text, 1), ("cache_read", 1)])
              (Map.fromList [("audio" :: Text, 1), ("reasoning", 2)])
      fmap (aiUsageMetadata . aiChunkMessage) (addAIMessageChunks first [second, third])
        `shouldBe` Right (Just expected)

    it "lets msg_1 beat lc_abc" $ do
      let first = aiChunkFor (Just "lc_abc") (TextContent "") Nothing Nothing
          other = aiChunkFor (Just "msg_1") (TextContent "") Nothing Nothing
      fmap
        (messageId . aiMessageBase . aiChunkMessage)
        (addAIMessageChunks first [other])
        `shouldBe` Right (Just "msg_1")

    it "joins the two argument fragments at index 0 into {a:1}" $ do
      let first =
            aiChunkWithChunks
              [ toolCallChunk
                  Nothing
                  (Just "foo")
                  (Just "{\"a\":")
                  (Just 0)
              ]
          other =
            aiChunkWithChunks
              [toolCallChunk Nothing Nothing (Just "1}") (Just 0)]
          expected =
            [ toolCallChunk
                Nothing
                (Just "foo")
                (Just "{\"a\":1}")
                (Just 0)
            ]
      fmap aiChunkToolCallChunks (addAIMessageChunks first [other])
        `shouldBe` Right expected

    it "keeps a chunk without a matching index separate" $ do
      let first =
            aiChunkWithChunks
              [toolCallChunk Nothing (Just "tool1") (Just "{}") Nothing]
          other =
            aiChunkWithChunks
              [toolCallChunk Nothing (Just "tool2") (Just "{}") Nothing]
          expected =
            [ toolCallChunk Nothing (Just "tool1") (Just "{}") Nothing
            , toolCallChunk Nothing (Just "tool2") (Just "{}") Nothing
            ]
      fmap aiChunkToolCallChunks (addAIMessageChunks first [other])
        `shouldBe` Right expected

    it "keeps chunk_position last when any input has it" $ do
      let first = aiChunkFor Nothing (TextContent "") Nothing Nothing
          lastChunk = aiChunkFor Nothing (TextContent "") Nothing (Just ChunkLast)
      fmap aiChunkPosition (addAIMessageChunks first [lastChunk])
        `shouldBe` Right (Just ChunkLast)
      fmap aiChunkPosition (addAIMessageChunks first [first])
        `shouldBe` Right Nothing

    it "merges the content of the first chunk with the others, not with itself" $ do
      let first = aiChunkFor Nothing (TextContent "x") Nothing Nothing
          other = aiChunkFor Nothing (TextContent "y") Nothing Nothing
      fmap
        (messageContent . aiMessageBase . aiChunkMessage)
        (addAIMessageChunks first [other])
        `shouldBe` Right (TextContent "xy")

    it "keeps the first chunk when there are no others" $ do
      let first = aiChunkFor Nothing (TextContent "x") Nothing Nothing
      fmap
        (messageContent . aiMessageBase . aiChunkMessage)
        (addAIMessageChunks first [])
        `shouldBe` Right (TextContent "x")

    it "merges non-empty additional data and response metadata without duplicating the first chunk" $ do
      let first =
            aiChunkWithMeta
              (TextContent "x")
              (Map.fromList [("k", String "a"), ("list", toJSON [1 :: Int])])
              (Map.fromList [("m", String "a")])
          other =
            aiChunkWithMeta
              (TextContent "y")
              (Map.fromList [("k", String "b"), ("list", toJSON [2 :: Int])])
              (Map.fromList [("m", String "b")])
          merged = addAIMessageChunks first [other]
      fmap
        ( \chunk ->
            ( messageAdditionalKwargs (aiMessageBase (aiChunkMessage chunk))
            , messageResponseMetadata (aiMessageBase (aiChunkMessage chunk))
            )
        )
        merged
        `shouldBe` Right
          ( Map.fromList
              [ ("k", String "ab")
              , ("list", toJSON [1 :: Int, 2 :: Int])
              ]
          , Map.fromList [("m", String "ab")]
          )

    it "adds two AI chunks through the generic chunk addition" $ do
      let first = aiChunkFor Nothing (TextContent "x") Nothing Nothing
          other = aiChunkFor Nothing (TextContent "y") Nothing Nothing
      fmap
        (messageText . messageChunkToMessage)
        (addMessageChunk (AIChunk first) [AIChunk other])
        `shouldBe` Right "xy"

    it "completes a partial tool-call fragment when the chunks are added" $ do
      let first =
            aiChunkWithChunks
              [toolCallChunk (Just "1") (Just "foo") (Just "{\"a\": 1") (Just 0)]
          other =
            aiChunkWithChunks
              [toolCallChunk Nothing Nothing (Just "}") (Just 0)]
      fmap
        (aiToolCalls . aiChunkMessage)
        (addAIMessageChunks first [other])
        `shouldBe` Right [toolCall (Just "1") "foo" (object ["a" .= (1 :: Int)])]

  describe "content-block view" $ do
    it "short-circuits a v1 block content" $ do
      let block = plainTextBlock "pre"
          message =
            newAIMessage
              ( (baseMessage (BlockContent [block]))
                  { messageResponseMetadata =
                      Map.fromList [("output_version", String "v1")]
                  }
              )
              []
              []
              Nothing
      contentBlocks (MessageAI message) `shouldBe` [block]

    it "adds a tool call from tool_calls to the content" $ do
      let call = toolCall (Just "1") "foo" (object ["a" .= (1 :: Int)])
          message =
            newAIMessage
              (baseMessage (TextContent "calling"))
              [call]
              []
              Nothing
          expectedCallBlock =
            NonStandardBlock
              NonStandardContentBlock
                { nonStandardBlockTyped = False
                , nonStandardBlockValue =
                    object
                      [ "name" .= ("foo" :: Text)
                      , "args" .= object ["a" .= (1 :: Int)]
                      , "id" .= ("1" :: Text)
                      , "type" .= ("tool_call" :: Text)
                      ]
                , nonStandardBlockId = Just "1"
                , nonStandardBlockIndex = Nothing
                }
      contentBlocks (MessageAI message)
        `shouldBe` [plainTextBlock "calling", expectedCallBlock]

    it "inserts the reasoning text at the front" $ do
      let message =
            newAIMessage
              ( (baseMessage (TextContent "answer"))
                  { messageAdditionalKwargs =
                      Map.fromList [("reasoning_content", String "thinking")]
                  }
              )
              []
              []
              Nothing
          expectedReasoning =
            NonStandardBlock
              NonStandardContentBlock
                { nonStandardBlockTyped = False
                , nonStandardBlockValue =
                    object
                      [ "type" .= ("reasoning" :: Text)
                      , "reasoning" .= ("thinking" :: Text)
                      ]
                , nonStandardBlockId = Nothing
                , nonStandardBlockIndex = Nothing
                }
      contentBlocks (MessageAI message)
        `shouldBe` [expectedReasoning, plainTextBlock "answer"]

  describe "JSON" $ do
    it "writes and reads back an AI message with a tool call and usage" $ do
      let usage =
            UsageMetadata
              { usageInputTokens = 1
              , usageOutputTokens = 2
              , usageTotalTokens = 3
              , usageInputTokenDetails = Map.empty
              , usageOutputTokenDetails = Map.empty
              , usageTotalCost = Nothing
              }
          message =
            newAIMessage
              ((baseMessage (TextContent "x")) {messageId = Just "1"})
              [toolCall (Just "abc") "foo" (object ["a" .= ("b" :: String)])]
              []
              (Just usage)
      aiMessageFromJson (aiMessageToJson message) `shouldBe` Right message

    it "writes and reads back an AI message chunk" $ do
      let chunkMessage =
            newAIMessageChunk
              (newAIMessage (baseMessage (TextContent "x")) [] [] Nothing)
              [ toolCallChunk
                  (Just "1")
                  (Just "foo")
                  (Just "{\"a\":1}")
                  (Just 0)
              ]
              (Just ChunkLast)
      aiMessageChunkFromJson (aiMessageChunkToJson chunkMessage)
        `shouldBe` Right chunkMessage

  describe "serialization" $ do
    it "writes and reads back an AI message and chunk with dumpd and load" $ do
      let usage = usageMetadata 1 2 3 Map.empty Map.empty
          message =
            newAIMessage
              ((baseMessage (TextContent "x")) {messageId = Just "1"})
              [toolCall (Just "abc") "foo" (object ["a" .= ("b" :: String)])]
              []
              (Just usage)
          chunk =
            newAIMessageChunk
              (newAIMessage (baseMessage (TextContent "x")) [] [] Nothing)
              [ toolCallChunk
                  (Just "1")
                  (Just "foo")
                  (Just "{\"a\":1}")
                  (Just 0)
              ]
              (Just ChunkLast)
      loadAs corePolicy (dumpd message) `shouldBe` Right message
      loadAs corePolicy (dumpd chunk) `shouldBe` Right chunk

    it "identifies the AI message as langchain_core/messages/ai/AIMessage" $ do
      lcId (Proxy @AIMessage)
        `shouldBe` ["langchain_core", "messages", "ai", "AIMessage"]

  describe "UsageMetadata JSON" $ do
    it "reads 350/240/590 with cache read 100 and reasoning 200" $ do
      let input = usageWithDetails
          expected =
            UsageMetadata
              { usageInputTokens = 350
              , usageOutputTokens = 240
              , usageTotalTokens = 590
              , usageInputTokenDetails =
                  Map.fromList
                    [ ("audio", 10)
                    , ("cache_creation", 200)
                    , ("cache_read", 100)
                    ]
              , usageOutputTokenDetails =
                  Map.fromList
                    [ ("audio", 10)
                    , ("reasoning", 200)
                    ]
              , usageTotalCost = Nothing
              }
      usageMetadataFromJson input `shouldBe` Right expected
      usageMetadataToJson expected `shouldBe` input

    it "reads 1/2/3 with absent input and output details" $ do
      let input =
            object
              [ "input_tokens" .= (1 :: Int)
              , "output_tokens" .= (2 :: Int)
              , "total_tokens" .= (3 :: Int)
              ]
          expected =
            UsageMetadata
              { usageInputTokens = 1
              , usageOutputTokens = 2
              , usageTotalTokens = 3
              , usageInputTokenDetails = Map.empty
              , usageOutputTokenDetails = Map.empty
              , usageTotalCost = Nothing
              }
      usageMetadataFromJson input `shouldBe` Right expected
      usageMetadataToJson expected `shouldBe` input

  describe "usage arithmetic" $ do
    it "adds two absent usages to zero" $ do
      addUsage Nothing Nothing `shouldBe` zeroUsage

    it "returns the present usage when one side is absent" $ do
      let usage = usageMetadata 10 20 30 Map.empty Map.empty
      addUsage (Just usage) Nothing `shouldBe` usage
      addUsage Nothing (Just usage) `shouldBe` usage
      subtractUsage (Just usage) Nothing `shouldBe` usage
      subtractUsage Nothing (Just usage) `shouldBe` usage

    it "adds 10/20/30 and 5/10/15 to 15/30/45" $ do
      addUsage
        (Just (usageMetadata 10 20 30 Map.empty Map.empty))
        (Just (usageMetadata 5 10 15 Map.empty Map.empty))
        `shouldBe` usageMetadata 15 30 45 Map.empty Map.empty

    it "adds input audio 5 and 3 to 8 and output reasoning 10 and 5 to 15" $ do
      let left =
            usageMetadata
              10
              20
              30
              (Map.fromList [("audio" :: Text, 5)])
              (Map.fromList [("reasoning" :: Text, 10)])
          right =
            usageMetadata
              5
              10
              15
              (Map.fromList [("audio" :: Text, 3)])
              (Map.fromList [("reasoning" :: Text, 5)])
          result = addUsage (Just left) (Just right)
      usageInputTokenDetails result `shouldBe` Map.fromList [("audio" :: Text, 8)]
      usageOutputTokenDetails result `shouldBe` Map.fromList [("reasoning" :: Text, 15)]

    it "subtracts 5/10/15 from 10/20/30 to 5/10/15" $ do
      subtractUsage
        (Just (usageMetadata 10 20 30 Map.empty Map.empty))
        (Just (usageMetadata 5 10 15 Map.empty Map.empty))
        `shouldBe` usageMetadata 5 10 15 Map.empty Map.empty

    it "floors a negative subtraction at zero" $ do
      subtractUsage
        (Just (usageMetadata 5 10 15 Map.empty Map.empty))
        (Just (usageMetadata 10 20 30 Map.empty Map.empty))
        `shouldBe` usageMetadata 0 0 0 Map.empty Map.empty

    it "subtracts two absent usages to zero" $ do
      subtractUsage Nothing Nothing `shouldBe` zeroUsage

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

-- | Build an AI message's common fields with no additional data.
baseMessage :: Content -> BaseMessage
baseMessage content =
  BaseMessage
    { messageContent = content
    , messageAdditionalKwargs = Map.empty
    , messageResponseMetadata = Map.empty
    , messageName = Nothing
    , messageId = Nothing
    }

-- | Build an AI chunk from its identifier, content, usage and position.
aiChunkFor ::
  Maybe Text ->
  Content ->
  Maybe UsageMetadata ->
  Maybe ChunkPosition ->
  AIMessageChunk
aiChunkFor identifier content usage position =
  newAIMessageChunk
    ( newAIMessage
        ((baseMessage content) {messageId = identifier})
        []
        []
        usage
    )
    []
    position

-- | Build an AI chunk with non-empty additional data and response metadata.
aiChunkWithMeta ::
  Content ->
  Map.Map Text Value ->
  Map.Map Text Value ->
  AIMessageChunk
aiChunkWithMeta content additionalKwargs responseMetadata =
  newAIMessageChunk
    ( newAIMessage
        ( BaseMessage
            { messageContent = content
            , messageAdditionalKwargs = additionalKwargs
            , messageResponseMetadata = responseMetadata
            , messageName = Nothing
            , messageId = Nothing
            }
        )
        []
        []
        Nothing
    )
    []
    Nothing

-- | Build an AI chunk that carries the given tool-call fragments.
aiChunkWithChunks :: [ToolCallChunk] -> AIMessageChunk
aiChunkWithChunks chunks =
  newAIMessageChunk
    (newAIMessage (baseMessage (TextContent "")) [] [] Nothing)
    chunks
    Nothing

-- | Build usage metadata from the three counts and the two detail maps.
usageMetadata ::
  Int ->
  Int ->
  Int ->
  Map.Map Text Int ->
  Map.Map Text Int ->
  UsageMetadata
usageMetadata inputTokens outputTokens totalTokens inputDetails outputDetails =
  UsageMetadata
    { usageInputTokens = inputTokens
    , usageOutputTokens = outputTokens
    , usageTotalTokens = totalTokens
    , usageInputTokenDetails = inputDetails
    , usageOutputTokenDetails = outputDetails
    , usageTotalCost = Nothing
    }

-- | The zero usage metadata.
zeroUsage :: UsageMetadata
zeroUsage = usageMetadata 0 0 0 Map.empty Map.empty

-- | The usage example of the spec, with both detail objects.
usageWithDetails :: Value
usageWithDetails =
  object
    [ "input_tokens" .= (350 :: Int)
    , "output_tokens" .= (240 :: Int)
    , "total_tokens" .= (590 :: Int)
    , "input_token_details"
        .= object
          [ "audio" .= (10 :: Int)
          , "cache_creation" .= (200 :: Int)
          , "cache_read" .= (100 :: Int)
          ]
    , "output_token_details"
        .= object
          [ "audio" .= (10 :: Int)
          , "reasoning" .= (200 :: Int)
          ]
    ]
