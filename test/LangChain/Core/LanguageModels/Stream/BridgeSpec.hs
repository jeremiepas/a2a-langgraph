module LangChain.Core.LanguageModels.Stream.BridgeSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Control.Exception (try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangChain.Core.Outputs.ChatGeneration (ChatGenerationChunk (..))
import LangChain.Core.Outputs.ChatResult (ChatResult (..))
import System.IO.Unsafe (unsafeInterleaveIO)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Callbacks.Manager (RunManager)
import LangChain.Core.Callbacks.TestSupport (runManagerWithHandlers)
import LangChain.Core.LanguageModels.ChatModels
  ( ChatModel (..)
  , ChatModelStreamError (..)
  , Content (..)
  , GenerateRequest
  , ModelInput (..)
  , aiMessageChunk
  , defaultCallOptions
  , defaultChatModel
  , streamChatModelWithManager
  )
import qualified LangChain.Core.LanguageModels.ChatModels as Chat
import LangChain.Core.LanguageModels.Stream.Bridge
  ( BridgedEvents (..)
  , MessageChunk (..)
  , bridgeChunk
  , chunksToEventList
  , chunksToEvents
  , chunksToMessage
  , finalizeBlock
  , messageToEvents
  , startSkeleton
  , streamChatModelEvents
  )
import LangChain.Core.LanguageModels.Stream.Finish (FinishFields (..))
import LangChain.Core.LanguageModels.Stream.Model
  ( ChatModelStream (..)
  , InvalidToolCall (..)
  , Message (..)
  , MessageContent (..)
  , ModelStreamError (..)
  , Stream (..)
  , TextProjection (..)
  , ToolCall (..)
  , closeModelStream
  )
import LangChain.Core.LanguageModels.Stream.Types
  ( BlockIndex (..)
  , ContentBlock (..)
  , Delta (..)
  , NonStandardContentBlock (..)
  , StreamEvent (..)
  , TextContentBlock (..)
  , UsageMetadata (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

-- | The tests of the compatibility bridge from chunks to events.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Stream.Bridge" $ do
  it "drops data from the image and audio starts, drops the transcript, gives the non-standard start value {} and keeps the full payloads on the finishes" $ do
    let imageValue =
          object
            [ "type" .= ("image" :: Text)
            , "id" .= ("img-1" :: Text)
            , "mime_type" .= ("image/png" :: Text)
            , "data" .= (replicate 1024 'A' :: String)
            ]
        audioValue =
          object
            [ "type" .= ("audio" :: Text)
            , "id" .= ("aud-1" :: Text)
            , "mime_type" .= ("audio/mp3" :: Text)
            , "data" .= (replicate 1024 'B' :: String)
            , "transcript" .= ("hello" :: Text)
            ]
        nonStandardValue =
          object
            [ "type" .= ("non_standard" :: Text)
            , "id" .= ("ns-1" :: Text)
            , "value" .= object ["big" .= (replicate 1024 'C' :: String)]
            ]
    startedValue (startSkeleton (nonStandardBlock imageValue (Just "img-1")))
      `shouldBe` object
        [ "type" .= ("image" :: Text)
        , "id" .= ("img-1" :: Text)
        , "mime_type" .= ("image/png" :: Text)
        ]
    startedValue (startSkeleton (nonStandardBlock audioValue (Just "aud-1")))
      `shouldBe` object
        [ "type" .= ("audio" :: Text)
        , "id" .= ("aud-1" :: Text)
        , "mime_type" .= ("audio/mp3" :: Text)
        ]
    startedValue (startSkeleton (nonStandardBlock nonStandardValue (Just "ns-1")))
      `shouldBe` object
        [ "type" .= ("non_standard" :: Text)
        , "id" .= ("ns-1" :: Text)
        , "value" .= object []
        ]

  it "keeps id and name with empty args on a finalized tool call start" $ do
    let toolCallValue =
          object
            [ "type" .= ("tool_call" :: Text)
            , "id" .= ("tc1" :: Text)
            , "name" .= ("search" :: Text)
            , "args" .= object ["q" .= Text.replicate 100 "big payload "]
            ]
    startedValue (startSkeleton (nonStandardBlock toolCallValue (Just "tc1")))
      `shouldBe` object
        [ "type" .= ("tool_call" :: Text)
        , "id" .= ("tc1" :: Text)
        , "name" .= ("search" :: Text)
        , "args" .= object []
        ]

  it "starts the text block with text empty and phase commentary and finishes it with phase commentary and text Hi" $ do
    let textValue =
          object
            [ "type" .= ("text" :: Text)
            , "text" .= ("Hi" :: Text)
            , "phase" .= ("commentary" :: Text)
            , "index" .= (1 :: Int)
            , "annotations"
                .= [ object
                       [ "type" .= ("citation" :: Text)
                       , "url" .= ("https://example.com" :: Text)
                       ]
                   ]
            ]
    startedValue (startSkeleton (nonStandardBlock textValue Nothing))
      `shouldBe` object
        [ "type" .= ("text" :: Text)
        , "text" .= ("" :: Text)
        , "phase" .= ("commentary" :: Text)
        ]
    let textBlockRecord =
          TextContentBlock
            { textBlockText = "Hi"
            , textBlockAnnotations = []
            , textBlockId = Just "msg_1"
            , textBlockIndex = Just (BlockIndexInt 1)
            , textBlockExtras = Map.singleton "phase" (String "commentary")
            }
    case startSkeleton (TextBlock textBlockRecord) of
      TextBlock started -> do
        textBlockText started `shouldBe` ""
        textBlockAnnotations started `shouldBe` []
        textBlockIndex started `shouldBe` Nothing
        textBlockId started `shouldBe` Just "msg_1"
        textBlockExtras started
          `shouldBe` Map.singleton "phase" (String "commentary")
      other -> fail ("unexpected text start: " <> show other)

  it "starts a reasoning block with empty reasoning and no index" $ do
    let reasoningValue =
          object
            [ "type" .= ("reasoning" :: Text)
            , "reasoning" .= ("hmm" :: Text)
            , "id" .= ("rs_1" :: Text)
            , "index" .= (0 :: Int)
            ]
    startedValue (startSkeleton (nonStandardBlock reasoningValue Nothing))
      `shouldBe` object
        [ "type" .= ("reasoning" :: Text)
        , "reasoning" .= ("" :: Text)
        , "id" .= ("rs_1" :: Text)
        ]

  it "emits one tool_call finish with args {query: test} and no index for a client call" $ do
    let block =
          object
            [ "type" .= ("tool_call_chunk" :: Text)
            , "id" .= ("tc1" :: Text)
            , "name" .= ("search" :: Text)
            , "index" .= (0 :: Int)
            , "args" .= ("{\"query\": \"test\"}" :: Text)
            ]
    finalizedValue (finalizeBlock (nonStandardBlock block (Just "tc1")))
      `shouldBe` object
        [ "type" .= ("tool_call" :: Text)
        , "id" .= ("tc1" :: Text)
        , "name" .= ("search" :: Text)
        , "args" .= object ["query" .= ("test" :: Text)]
        ]

  it "emits an invalid_tool_call with error Failed to parse tool call arguments as JSON and the raw arguments not json" $ do
    let block =
          object
            [ "type" .= ("tool_call_chunk" :: Text)
            , "id" .= ("tc1" :: Text)
            , "name" .= ("search" :: Text)
            , "args" .= ("not json" :: Text)
            ]
    finalizedValue (finalizeBlock (nonStandardBlock block (Just "tc1")))
      `shouldBe` object
        [ "type" .= ("invalid_tool_call" :: Text)
        , "id" .= ("tc1" :: Text)
        , "name" .= ("search" :: Text)
        , "args" .= ("not json" :: Text)
        , "error" .= ("Failed to parse tool call arguments as JSON" :: Text)
        ]

  it "emits a server_tool_call with id srv_1, name web_search, args {query: weather}, index 0 and its extras" $ do
    let block =
          object
            [ "type" .= ("server_tool_call_chunk" :: Text)
            , "id" .= ("srv_1" :: Text)
            , "name" .= ("web_search" :: Text)
            , "index" .= (0 :: Int)
            , "args" .= ("{\"query\": \"weather\"}" :: Text)
            , "provider" .= ("anthropic" :: Text)
            ]
    finalizedValue (finalizeBlock (nonStandardBlock block (Just "srv_1")))
      `shouldBe` object
        [ "type" .= ("server_tool_call" :: Text)
        , "id" .= ("srv_1" :: Text)
        , "name" .= ("web_search" :: Text)
        , "args" .= object ["query" .= ("weather" :: Text)]
        , "index" .= (0 :: Int)
        , "provider" .= ("anthropic" :: Text)
        ]

  it "keeps the server index for the q weather arguments" $ do
    let block =
          object
            [ "type" .= ("server_tool_call_chunk" :: Text)
            , "id" .= ("srv_1" :: Text)
            , "name" .= ("web_search" :: Text)
            , "index" .= (0 :: Int)
            , "args" .= ("{\"q\": \"weather\"}" :: Text)
            ]
    finalizedValue (finalizeBlock (nonStandardBlock block (Just "srv_1")))
      `shouldBe` object
        [ "type" .= ("server_tool_call" :: Text)
        , "id" .= ("srv_1" :: Text)
        , "name" .= ("web_search" :: Text)
        , "args" .= object ["q" .= ("weather" :: Text)]
        , "index" .= (0 :: Int)
        ]

  it "streams {\"path\": , \"a.py\", } as two argument deltas and finalizes one tool call with args {path: a.py}" $ do
    let chunks =
          [ chunkOf [toolCallChunkAt (Just 0) (Just "call_1") (Just "write_file") ""]
          , chunkOf [toolCallChunkAt (Just 0) Nothing Nothing "{\"path\": "]
          , chunkOf [toolCallChunkAt (Just 0) Nothing Nothing "\"a.py\"}"]
          ]
    (events, _) <- chunksToEventList (Just "msg-1") chunks
    let deltas =
          [ arguments
          | ContentBlockDelta _ (ToolCallArgsDelta arguments) <- events
          ]
        finishes =
          [ (index, block)
          | ContentBlockFinish index block <- events
          ]
    map eventName events
      `shouldBe` [ "message-start"
                 , "content-block-start"
                 , "content-block-delta"
                 , "content-block-delta"
                 , "content-block-finish"
                 , "message-finish"
                 ]
    deltas `shouldBe` ["{\"path\": ", "\"a.py\"}"]
    case finishes of
      [(BlockIndexInt 0, block)] -> do
        blockTypeName block `shouldBe` "tool_call"
        blockJsonText "id" block `shouldBe` Just "call_1"
        blockJsonText "name" block `shouldBe` Just "write_file"
        blockJsonField "args" block
          `shouldBe` Just (object ["path" .= ("a.py" :: Text)])
        blockJsonField "index" block `shouldBe` Nothing
      other -> fail ("unexpected tool call finishes: " <> show other)

  it "carries a late c1/search from the second chunk onto the finish" $ do
    let chunks =
          [ chunkOf [toolCallChunkAt (Just 0) Nothing Nothing "{\"q\": "]
          , chunkOf [toolCallChunkAt (Just 0) (Just "c1") (Just "search") "\"x\"}"]
          ]
    (events, _) <- chunksToEventList (Just "msg-1") chunks
    let starts = [block | ContentBlockStart _ block <- events]
        finishes = [block | ContentBlockFinish _ block <- events]
        deltas =
          [ arguments
          | ContentBlockDelta _ (ToolCallArgsDelta arguments) <- events
          ]
    case starts of
      [block] -> do
        blockJsonText "id" block `shouldBe` Nothing
        blockJsonText "name" block `shouldBe` Nothing
        blockJsonText "args" block `shouldBe` Just ""
      other -> fail ("unexpected tool call starts: " <> show other)
    deltas `shouldBe` ["{\"q\": ", "\"x\"}"]
    case finishes of
      [block] -> do
        blockTypeName block `shouldBe` "tool_call"
        blockJsonText "id" block `shouldBe` Just "c1"
        blockJsonText "name" block `shouldBe` Just "search"
        blockJsonField "args" block
          `shouldBe` Just (object ["q" .= ("x" :: Text)])
      other -> fail ("unexpected late tool call finishes: " <> show other)

  it "keeps the id and name when a later chunk sends them as null" $ do
    let first = toolCallChunkAt (Just 0) (Just "c1") (Just "search") "{\"q\": "
        later =
          NonStandardBlock
            NonStandardContentBlock
              { nonStandardBlockValue =
                  object
                    [ "type" .= ("tool_call_chunk" :: Text)
                    , "id" .= Null
                    , "name" .= Null
                    , "index" .= (0 :: Int)
                    , "args" .= ("\"x\"}" :: Text)
                    ]
              , nonStandardBlockId = Nothing
              , nonStandardBlockIndex = Just (BlockIndexInt 0)
              }
    (events, _) <-
      chunksToEventList
        (Just "msg-1")
        [chunkOf [first], chunkOf [later]]
    let finishes = [block | ContentBlockFinish _ block <- events]
    case finishes of
      [block] -> do
        blockJsonText "id" block `shouldBe` Just "c1"
        blockJsonText "name" block `shouldBe` Just "search"
        blockJsonField "args" block
          `shouldBe` Just (object ["q" .= ("x" :: Text)])
      other -> fail ("unexpected null-identity finishes: " <> show other)

  it "keeps tool call extras only on the finish and not on the start or the deltas" $ do
    let value =
          object
            [ "type" .= ("tool_call_chunk" :: Text)
            , "id" .= ("c1" :: Text)
            , "name" .= ("search" :: Text)
            , "index" .= (0 :: Int)
            , "args" .= ("{\"q\": \"x\"}" :: Text)
            , "extras" .= object ["item_id" .= ("fc_1" :: Text)]
            ]
        block =
          NonStandardBlock
            NonStandardContentBlock
              { nonStandardBlockValue = value
              , nonStandardBlockId = Just "c1"
              , nonStandardBlockIndex = Just (BlockIndexInt 0)
              }
    (events, _) <- chunksToEventList (Just "msg-1") [chunkOf [block]]
    let starts = [started | ContentBlockStart _ started <- events]
        finishes = [finished | ContentBlockFinish _ finished <- events]
        deltas =
          [ arguments
          | ContentBlockDelta _ (ToolCallArgsDelta arguments) <- events
          ]
    case starts of
      [started] -> do
        blockJsonField "extras" started `shouldBe` Nothing
        blockJsonText "args" started `shouldBe` Just ""
      other -> fail ("unexpected extras start: " <> show other)
    deltas `shouldBe` ["{\"q\": \"x\"}"]
    case finishes of
      [finished] -> do
        blockTypeName finished `shouldBe` "tool_call"
        blockJsonField "extras" finished
          `shouldBe` Just (object ["item_id" .= ("fc_1" :: Text)])
        blockJsonField "args" finished
          `shouldBe` Just (object ["q" .= ("x" :: Text)])
      other -> fail ("unexpected extras finish: " <> show other)

  it "does not change the finished call when a yielded delta is rewritten" $ do
    let chunks =
          [ chunkOf [toolCallChunkAt (Just 0) (Just "call_1") (Just "write_file") ""]
          , chunkOf [toolCallChunkAt (Just 0) Nothing Nothing "{\"path\": "]
          , chunkOf [toolCallChunkAt (Just 0) Nothing Nothing "\"a.py\"}"]
          ]
    (events, _) <- chunksToEventList (Just "msg-1") chunks
    let rewritten = map blankToolCallDelta events
        finishes = [block | ContentBlockFinish _ block <- rewritten]
    case finishes of
      [block] ->
        blockJsonField "args" block
          `shouldBe` Just (object ["path" .= ("a.py" :: Text)])
      other -> fail ("unexpected rewritten finishes: " <> show other)

  it "keeps interleaved parallel tool calls on their own wire indices and finishes" $ do
    let chunks =
          [ chunkOf
              [ toolCallChunkAt
                  (Just 0)
                  (Just "tc1")
                  (Just "task")
                  "{\"subagent_type\": \"haiku\""
              ]
          , chunkOf
              [ toolCallChunkAt
                  (Just 1)
                  (Just "tc2")
                  (Just "task")
                  "{\"subagent_type\": \"limerick\""
              ]
          , chunkOf
              [ toolCallChunkAt
                  (Just 0)
                  Nothing
                  Nothing
                  ", \"description\": \"Write a haiku\"}"
              ]
          , chunkOf
              [ toolCallChunkAt
                  (Just 1)
                  Nothing
                  Nothing
                  ", \"description\": \"Write a limerick\"}"
              ]
          ]
    (events, _) <- chunksToEventList (Just "msg-1") chunks
    let starts =
          [ (index, blockJsonText "id" block, blockJsonText "name" block)
          | ContentBlockStart index block <- events
          ]
        finishes =
          [ (index, blockJsonText "id" block, blockJsonField "args" block)
          | ContentBlockFinish index block <- events
          ]
        lifecycle :: [(Text, BlockIndex)]
        lifecycle =
          [ (phase, index)
          | event <- events
          , (phase, index) <- case event of
              ContentBlockStart index _ -> [("start", index)]
              ContentBlockFinish index _ -> [("finish", index)]
              _ -> []
          ]
        deltas =
          [ (index, arguments)
          | ContentBlockDelta index (ToolCallArgsDelta arguments) <- events
          ]
    starts
      `shouldBe` [ (BlockIndexInt 0, Just "tc1", Just "task")
                 , (BlockIndexInt 1, Just "tc2", Just "task")
                 ]
    finishes
      `shouldBe` [ ( BlockIndexInt 0
                   , Just "tc1"
                   , Just
                       ( object
                           [ "subagent_type" .= ("haiku" :: Text)
                           , "description" .= ("Write a haiku" :: Text)
                           ]
                       )
                   )
                 , ( BlockIndexInt 1
                   , Just "tc2"
                   , Just
                       ( object
                           [ "subagent_type" .= ("limerick" :: Text)
                           , "description" .= ("Write a limerick" :: Text)
                           ]
                       )
                   )
                 ]
    lifecycle
      `shouldBe` [ ("start", BlockIndexInt 0)
                 , ("start", BlockIndexInt 1)
                 , ("finish", BlockIndexInt 0)
                 , ("finish", BlockIndexInt 1)
                 ]
    deltas
      `shouldBe` [ (BlockIndexInt 0, "{\"subagent_type\": \"haiku\"")
                 , (BlockIndexInt 1, "{\"subagent_type\": \"limerick\"")
                 , (BlockIndexInt 0, ", \"description\": \"Write a haiku\"}")
                 , (BlockIndexInt 1, ", \"description\": \"Write a limerick\"}")
                 ]

  it "emits message start, block start, two deltas, block finish and message finish with no finish_reason" $ do
    let chunks =
          [ chunkOf [textBlockAt Nothing "Hello"]
          , chunkOf [textBlockAt Nothing " world"]
          ]
    (events, _) <- chunksToEventList (Just "msg-1") chunks
    map eventName events
      `shouldBe` [ "message-start"
                 , "content-block-start"
                 , "content-block-delta"
                 , "content-block-delta"
                 , "content-block-finish"
                 , "message-finish"
                 ]
    case events of
      [ MessageStart identifier _ metadata
        , ContentBlockStart startIndex start
        , ContentBlockDelta firstIndex (TextDelta firstText)
        , ContentBlockDelta secondIndex (TextDelta secondText)
        , ContentBlockFinish finishIndex finished
        , MessageFinish finishMetadata _ finishFieldsValue _
        ] -> do
          identifier `shouldBe` Just "msg-1"
          metadata `shouldBe` Map.empty
          startIndex `shouldBe` BlockIndexInt 0
          blockTextValue start `shouldBe` ""
          firstIndex `shouldBe` BlockIndexInt 0
          firstText `shouldBe` "Hello"
          secondIndex `shouldBe` BlockIndexInt 0
          secondText `shouldBe` " world"
          finishIndex `shouldBe` BlockIndexInt 0
          blockTextValue finished `shouldBe` "Hello world"
          finishMetadata `shouldBe` Map.empty
          finishFieldsValue `shouldBe` FinishFields Nothing Nothing Nothing
      other -> fail ("unexpected text events: " <> show other)

  it "assigns wire indices 0, 1, 2 to rs_a, rs_b and txt_1, emits all starts before all finishes and finishes with reasoning hmm then, reasoning different and text answer: 42" $ do
    let chunks =
          [ chunkOf [reasoningBlock (Just (BlockIndexText "rs_a")) "hmm "]
          , chunkOf [reasoningBlock (Just (BlockIndexText "rs_a")) "then"]
          , chunkOf [reasoningBlock (Just (BlockIndexText "rs_b")) "different"]
          , chunkOf [textBlockAt (Just (BlockIndexText "txt_1")) "answer: "]
          , chunkOf [textBlockAt (Just (BlockIndexText "txt_1")) "42"]
          ]
    (events, _) <- chunksToEventList (Just "msg-1") chunks
    let starts =
          [ (index, blockTypeName block)
          | ContentBlockStart index block <- events
          ]
        finishes =
          [ (index, blockTextValue block)
          | ContentBlockFinish index block <- events
          ]
        startPositions =
          [ position
          | (position, ContentBlockStart _ _) <- zip [0 :: Int ..] events
          ]
        finishPositions =
          [ position
          | (position, ContentBlockFinish _ _) <- zip [0 :: Int ..] events
          ]
    starts
      `shouldBe` [ (BlockIndexInt 0, "reasoning")
                 , (BlockIndexInt 1, "reasoning")
                 , (BlockIndexInt 2, "text")
                 ]
    finishes
      `shouldBe` [ (BlockIndexInt 0, "hmm then")
                 , (BlockIndexInt 1, "different")
                 , (BlockIndexInt 2, "answer: 42")
                 ]
    (maximum startPositions < minimum finishPositions) `shouldBe` True

  it "maps model_name to model on the start and leaves finish_reason and stop_sequence on the message finish" $ do
    let responseMetadata =
          Map.fromList
            [ ("finish_reason", String "length")
            , ("model_name", String "test-model")
            , ("stop_sequence", String "</end>")
            ]
        chunk =
          (chunkOf [textBlockAt Nothing "hi"])
            { messageChunkId = Just "msg-4"
            , messageChunkResponseMetadata = responseMetadata
            }
    (events, _) <- chunksToEventList Nothing [chunk]
    case events of
      (MessageStart identifier _ metadata : _) -> do
        identifier `shouldBe` Just "msg-4"
        metadata `shouldBe` Map.singleton "model" (String "test-model")
      other -> fail ("unexpected start events: " <> show other)
    case reverse events of
      (MessageFinish metadata _ finishFieldsValue _ : _) -> do
        metadata `shouldBe` responseMetadata
        finishFieldsValue `shouldBe` FinishFields (Just "length") Nothing Nothing
      other -> fail ("unexpected finish events: " <> show other)

  it "replaces responses/v1 with v1 in the assembled response metadata and keeps the finish metadata, usage and id" $ do
    let usage =
          UsageMetadata
            { usageInputTokens = 10
            , usageOutputTokens = 5
            , usageTotalTokens = 15
            , usageInputTokenDetails = Map.empty
            , usageOutputTokenDetails = Map.empty
            }
        chunk =
          (chunkOf [textBlockAt Nothing "Hello"])
            { messageChunkId = Just "msg-4"
            , messageChunkResponseMetadata =
                Map.fromList
                  [ ("finish_reason", String "length")
                  , ("model_name", String "test-model")
                  , ("stop_sequence", String "</end>")
                  , ("output_version", String "responses/v1")
                  ]
            , messageChunkUsageMetadata = Just usage
            }
    (message, gateway) <- chunksToMessage Nothing [chunk]
    gateway `shouldBe` Nothing
    messageId message `shouldBe` Just "msg-4"
    messageContent message
      `shouldBe` MessageBlocks [textBlockAt (Just (BlockIndexInt 0)) "Hello"]
    messageUsageMetadata message `shouldBe` Just usage
    messageResponseMetadata message
      `shouldBe` Map.fromList
        [ ("finish_reason", String "length")
        , ("model_name", String "test-model")
        , ("stop_sequence", String "</end>")
        , ("output_version", String "v1")
        ]

  it "keeps the minimal {id, name, args, type} tool call shape on the assembled bridge message" $ do
    let toolCallValue =
          object
            [ "type" .= ("tool_call" :: Text)
            , "id" .= ("tc1" :: Text)
            , "name" .= ("search" :: Text)
            , "args" .= object ["q" .= ("hi" :: Text)]
            ]
        chunk = chunkOf [nonStandardBlock toolCallValue (Just "tc1")]
    (message, _) <- chunksToMessage (Just "msg-1") [chunk]
    messageToolCalls message
      `shouldBe` [ ToolCall
                     { toolCallId = "tc1"
                     , toolCallName = "search"
                     , toolCallArgs = object ["q" .= ("hi" :: Text)]
                     , toolCallType = "tool_call"
                     }
                 ]

  it "strips lc_gateway_metadata from the events and the message and returns it out of band" $ do
    let gatewayValue =
          object
            [ "provider" .= ("openai" :: Text)
            , "model" .= ("resolved" :: Text)
            ]
        chunk =
          (chunkOf [textBlockAt Nothing "OK"])
            { messageChunkResponseMetadata =
                Map.fromList
                  [ ("lc_gateway_metadata", gatewayValue)
                  , ("finish_reason", String "stop")
                  ]
            }
    (events, _) <- chunksToEventList (Just "msg-1") [chunk]
    let eventMetadata =
          [metadata | MessageStart _ _ metadata <- events]
            <> [metadata | MessageFinish metadata _ _ _ <- events]
    any (Map.member "lc_gateway_metadata") eventMetadata `shouldBe` False
    (message, gateway) <- chunksToMessage (Just "msg-1") [chunk]
    gateway `shouldBe` Just gatewayValue
    Map.lookup "lc_gateway_metadata" (messageResponseMetadata message)
      `shouldBe` Nothing
    Map.lookup "finish_reason" (messageResponseMetadata message)
      `shouldBe` Just (String "stop")
    Map.lookup "output_version" (messageResponseMetadata message)
      `shouldBe` Just (String "v1")

  it "gives the list form and the stream form the same events for the same chunks" $ do
    let gatewayValue =
          object
            [ "provider" .= ("openai" :: Text)
            , "model" .= ("resolved" :: Text)
            ]
        chunks =
          [ (chunkOf [textBlockAt Nothing "Hello"])
              { messageChunkId = Just "msg-1"
              , messageChunkResponseMetadata =
                  Map.fromList
                    [ ("model_name", String "test-model")
                    , ("lc_gateway_metadata", gatewayValue)
                    ]
              }
          , chunkOf [reasoningBlock Nothing "hmm"]
          ]
    (listEvents, listGateway) <- chunksToEventList (Just "msg-1") chunks
    chunkSource <- chunkStream chunks
    bridged <- chunksToEvents (Just "msg-1") chunkSource
    streamEvents <- drainEventStream (bridgedStream bridged)
    streamGateway <- bridgedGatewayMetadata bridged
    streamEvents `shouldBe` listEvents
    streamGateway `shouldBe` listGateway
    streamGateway `shouldBe` Just gatewayValue

  it "reads the gateway metadata after a list run" $ do
    let gatewayValue =
          object
            [ "provider" .= ("openai" :: Text)
            , "model" .= ("resolved" :: Text)
            ]
        chunk =
          (chunkOf [textBlockAt Nothing "OK"])
            { messageChunkResponseMetadata =
                Map.fromList
                  [ ("lc_gateway_metadata", gatewayValue)
                  , ("finish_reason", String "stop")
                  ]
            }
    (events, gateway) <- chunksToEventList (Just "msg-1") [chunk]
    map eventName events
      `shouldBe` [ "message-start"
                 , "content-block-start"
                 , "content-block-delta"
                 , "content-block-finish"
                 , "message-finish"
                 ]
    gateway `shouldBe` Just gatewayValue

  it "merges additional keyword arguments across the chunks onto the assembled message" $ do
    let first =
          (chunkOf [textBlockAt Nothing "A"])
            { messageChunkAdditionalKwargs =
                Map.singleton
                  "signature"
                  (object ["tc-1" .= ("sig" :: Text)])
            }
        second =
          (chunkOf [])
            { messageChunkAdditionalKwargs =
                Map.singleton
                  "signature"
                  (object ["tc-2" .= ("sig2" :: Text)])
            }
    (message, _) <- chunksToMessage (Just "msg-1") [first, second]
    messageAdditionalKwargs message
      `shouldBe` Map.singleton
        "signature"
        (object ["tc-1" .= ("sig" :: Text), "tc-2" .= ("sig2" :: Text)])

  it "gives no event and no metadata for an empty list" $ do
    (events, gateway) <- chunksToEventList Nothing []
    events `shouldBe` []
    gateway `shouldBe` Nothing

  it "reuses the wire index of an explicit integer index and assigns fresh indices in first-seen order" $ do
    let chunks =
          [ chunkOf [textBlockAt (Just (BlockIndexInt 5)) "ab"]
          , chunkOf [textBlockAt (Just (BlockIndexInt 5)) "cd"]
          , chunkOf [textBlockAt (Just (BlockIndexInt 7)) "ef"]
          ]
    (events, _) <- chunksToEventList Nothing chunks
    let starts = [index | ContentBlockStart index _ <- events]
        finishes =
          [ (index, blockTextValue block)
          | ContentBlockFinish index block <- events
          ]
    starts `shouldBe` [BlockIndexInt 0, BlockIndexInt 1]
    finishes
      `shouldBe` [ (BlockIndexInt 0, "abcd")
                 , (BlockIndexInt 1, "ef")
                 ]

  it "keys unindexed blocks by type and position so two types stay apart" $ do
    let chunks =
          [ chunkOf [textBlockAt Nothing "a"]
          , chunkOf [reasoningBlock Nothing "b"]
          ]
    (events, _) <- chunksToEventList Nothing chunks
    let starts =
          [ (index, blockTypeName block)
          | ContentBlockStart index block <- events
          ]
    starts
      `shouldBe` [ (BlockIndexInt 0, "text")
                 , (BlockIndexInt 1, "reasoning")
                 ]

  it "replays Hello world as message start, block start, text delta, block finish and message finish with start id msg-1" $ do
    events <-
      messageToEvents
        Nothing
        (messageOf (Just "msg-1") (MessageText "Hello world"))
    map eventName events
      `shouldBe` [ "message-start"
                 , "content-block-start"
                 , "content-block-delta"
                 , "content-block-finish"
                 , "message-finish"
                 ]
    case events of
      [ MessageStart identifier _ _
        , ContentBlockStart startIndex start
        , ContentBlockDelta deltaIndex (TextDelta deltaText)
        , ContentBlockFinish finishIndex finished
        , MessageFinish {}
        ] -> do
          identifier `shouldBe` Just "msg-1"
          startIndex `shouldBe` BlockIndexInt 0
          blockTextValue start `shouldBe` ""
          deltaIndex `shouldBe` BlockIndexInt 0
          deltaText `shouldBe` "Hello world"
          finishIndex `shouldBe` BlockIndexInt 0
          blockTextValue finished `shouldBe` "Hello world"
      other -> fail ("unexpected text replay: " <> show other)

  it "replays empty content as exactly message start and message finish" $ do
    events <-
      messageToEvents
        Nothing
        (messageOf (Just "msg-empty") (MessageText ""))
    map eventName events
      `shouldBe` ["message-start", "message-finish"]

  it "emits no content-block-delta and one tool_call finish with args {q: hi}" $ do
    let toolCallValue =
          object
            [ "type" .= ("tool_call" :: Text)
            , "id" .= ("tc1" :: Text)
            , "name" .= ("search" :: Text)
            , "args" .= object ["q" .= ("hi" :: Text)]
            ]
        message =
          (messageOf (Just "msg-1") (MessageBlocks [nonStandardBlock toolCallValue (Just "tc1")]))
            { messageToolCalls =
                [ ToolCall
                    { toolCallId = "tc1"
                    , toolCallName = "search"
                    , toolCallArgs = object ["q" .= ("hi" :: Text)]
                    , toolCallType = "tool_call"
                    }
                ]
            }
    events <- messageToEvents Nothing message
    [() | ContentBlockDelta _ _ <- events] `shouldBe` []
    case [block | ContentBlockFinish _ block <- events] of
      [block] -> do
        blockTypeName block `shouldBe` "tool_call"
        blockJsonField "args" block
          `shouldBe` Just (object ["q" .= ("hi" :: Text)])
      other -> fail ("unexpected tool call replay finishes: " <> show other)

  it "replays msg-orig with the start id msg-override" $ do
    events <-
      messageToEvents
        (Just "msg-override")
        (messageOf (Just "msg-orig") (MessageText "hi"))
    case events of
      (MessageStart identifier _ _ : _) ->
        identifier `shouldBe` Just "msg-override"
      other -> fail ("unexpected override replay: " <> show other)

  it "sends the arguments of a replayed tool call chunk as one slice" $ do
    let chunkValue =
          object
            [ "type" .= ("tool_call_chunk" :: Text)
            , "id" .= ("tc1" :: Text)
            , "name" .= ("search" :: Text)
            , "args" .= ("{\"q\": \"hi\"}" :: Text)
            ]
        message =
          messageOf
            (Just "msg-1")
            (MessageBlocks [nonStandardBlock chunkValue (Just "tc1")])
    events <- messageToEvents Nothing message
    let deltas =
          [ arguments
          | ContentBlockDelta _ (ToolCallArgsDelta arguments) <- events
          ]
    deltas `shouldBe` ["{\"q\": \"hi\"}"]

  it "surfaces invalid tool calls as finished blocks and lands the usage on the message finish" $ do
    let usage =
          UsageMetadata
            { usageInputTokens = 10
            , usageOutputTokens = 5
            , usageTotalTokens = 15
            , usageInputTokenDetails = Map.empty
            , usageOutputTokenDetails = Map.empty
            }
        invalidCall =
          InvalidToolCall
            { invalidToolCallType = "invalid_tool_call"
            , invalidToolCallId = Just "bad1"
            , invalidToolCallName = Just "search"
            , invalidToolCallArgs = Just "not json"
            , invalidToolCallError =
                Just "Failed to parse tool call arguments as JSON"
            }
        message =
          (messageOf (Just "msg-1") (MessageBlocks []))
            { messageInvalidToolCalls = [invalidCall]
            , messageUsageMetadata = Just usage
            , messageResponseMetadata =
                Map.singleton "finish_reason" (String "stop")
            }
    events <- messageToEvents Nothing message
    map eventName events
      `shouldBe` [ "message-start"
                 , "content-block-start"
                 , "content-block-finish"
                 , "message-finish"
                 ]
    case [block | ContentBlockFinish _ block <- events] of
      [block] -> do
        blockTypeName block `shouldBe` "invalid_tool_call"
        blockJsonText "id" block `shouldBe` Just "bad1"
        blockJsonText "args" block `shouldBe` Just "not json"
      other -> fail ("unexpected invalid replay finishes: " <> show other)
    case reverse events of
      (MessageFinish metadata finishUsage finishFieldsValue _ : _) -> do
        metadata `shouldBe` Map.singleton "finish_reason" (String "stop")
        finishUsage `shouldBe` Just usage
        finishFieldsValue `shouldBe` FinishFields (Just "stop") Nothing Nothing
      other -> fail ("unexpected invalid replay finish: " <> show other)

  it "emits no event and reports one llmError with No generation chunks were returned and no llmEnd for an empty chunk stream" $ do
    ends <- newIORef 0
    errors <- newIORef 0
    let runManager = recordingRunManager ends errors
    model <- chunkModel []
    stream <-
      streamChatModelEvents
        runManager
        model
        (ModelText "test")
        defaultCallOptions
    cursor <- newEventCursor stream
    events <- drainEventStream cursor
    events `shouldBe` []
    outcome <-
      try (modelStreamOutput stream) :: IO (Either ChatModelStreamError Message)
    case outcome of
      Left failure ->
        show failure `shouldBe` "No generation chunks were returned"
      Right message ->
        fail ("unexpected empty-stream message: " <> show message)
    readIORef errors `shouldReturn` 1
    readIORef ends `shouldReturn` 0

  it "reports one llmEnd and no llmError for a text call" $ do
    ends <- newIORef 0
    errors <- newIORef 0
    let runManager = recordingRunManager ends errors
    model <-
      chunkModel ["Hello", " world"]
    stream <-
      streamChatModelEvents
        runManager
        model
        (ModelText "test")
        defaultCallOptions
    message <- modelStreamOutput stream
    messageText message `shouldBe` "Hello world"
    readIORef ends `shouldReturn` 1
    readIORef errors `shouldReturn` 0

  it "reports one llmError and no llmEnd when the stream is closed after the first delta" $ do
    ends <- newIORef 0
    errors <- newIORef 0
    let runManager = recordingRunManager ends errors
    model <-
      chunkModel ["Hi", " there"]
    stream <-
      streamChatModelEvents
        runManager
        model
        (ModelText "test")
        defaultCallOptions
    cursor <- newEventCursor stream
    _ <- streamNext cursor
    _ <- streamNext cursor
    delta <- streamNext cursor
    case delta of
      Just (ContentBlockDelta _ (TextDelta text)) ->
        text `shouldBe` "Hi"
      other -> fail ("unexpected first delta: " <> show other)
    closeModelStream stream
    closeModelStream stream
    textOutcome <-
      try (textProjectionFinal (modelStreamText stream)) ::
        IO (Either ModelStreamError Text)
    textOutcome `shouldBe` Left ModelStreamClosed
    messageOutcome <-
      try (modelStreamOutput stream) ::
        IO (Either ModelStreamError Message)
    messageOutcome `shouldBe` Left ModelStreamClosed
    readIORef errors `shouldReturn` 1
    readIORef ends `shouldReturn` 0

  it "asks the provider for no more chunk after a close" $ do
    ends <- newIORef 0
    errors <- newIORef 0
    pulls <- newIORef (0 :: Int)
    let runManager = recordingRunManager ends errors
        model =
          streamingModel $ \_ ->
            lazyChunks
              pulls
              [ textGenerationChunk "Hi"
              , textGenerationChunk " there"
              ]
    stream <-
      streamChatModelEvents
        runManager
        model
        (ModelText "test")
        defaultCallOptions
    cursor <- newEventCursor stream
    _ <- streamNext cursor
    _ <- streamNext cursor
    _ <- streamNext cursor
    readsBeforeClose <- readIORef pulls
    readsBeforeClose `shouldBe` 1
    closeModelStream stream
    readsAfterClose <- readIORef pulls
    readsAfterClose `shouldBe` readsBeforeClose
    readIORef errors `shouldReturn` 1
    readIORef ends `shouldReturn` 0

  it "streams a model through streamChatModelWithManager without opening a run or reporting a callback" $ do
    events <- newIORef []
    let runManager = eventRunManager events
        model = streamingModel (\_ -> pure [textGenerationChunk "Hello"])
    pull <-
      streamChatModelWithManager
        runManager
        model
        (ModelText "test")
        defaultCallOptions
    chunks <- drainPull pull
    length chunks `shouldBe` 2
    map (Chat.messageId . Chat.messageOfChunk) chunks
      `shouldBe` replicate 2 (Just "lc_run-00000000-0000-0000-0000-000000000007")
    recorded <- readIORef events
    map eventKind recorded `shouldBe` []

  it "reports only the end of the caller's run when a model streams through streamChatModelEvents" $ do
    events <- newIORef []
    let runManager = eventRunManager events
        model = streamingModel (\_ -> pure [textGenerationChunk "Hello"])
    stream <-
      streamChatModelEvents
        runManager
        model
        (ModelText "test")
        defaultCallOptions
    message <- modelStreamOutput stream
    messageText message `shouldBe` "Hello"
    recorded <- readIORef events
    map eventKind recorded `shouldBe` ["end"]

  it "reads the text, the tool call chunks and the usage of a chat model chunk" $ do
    let base = aiMessageChunk (TextContent "Hi")
        withTools =
          base
            { Chat.aiChunkToolCallChunks =
                [ Chat.ToolCallChunk
                    (Just "tc1")
                    (Just "search")
                    (Just "{\"q\"")
                    (Just 0)
                ]
            }
    messageChunkContent (bridgeChunk (Chat.AIChunk base))
      `shouldBe` [textBlockAt Nothing "Hi"]
    messageChunkContent (bridgeChunk (Chat.AIChunk (aiMessageChunk (TextContent ""))))
      `shouldBe` []
    messageChunkContent (bridgeChunk (Chat.AIChunk withTools))
      `shouldBe` [ textBlockAt Nothing "Hi"
                 , toolCallChunkAt (Just 0) (Just "tc1") (Just "search") "{\"q\""
                 ]

-- | Build the non-standard carrier of a provider block object.
nonStandardBlock :: Value -> Maybe Text -> ContentBlock
nonStandardBlock value identifier =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockValue = value
      , nonStandardBlockId = identifier
      , nonStandardBlockIndex = Nothing
      }

-- | A tool call chunk block at a provider index.
--
-- The identifier, the name and the provider index are optional, because a
-- provider can put them on the opener chunk and omit them on the later slices.
toolCallChunkAt :: Maybe Int -> Maybe Text -> Maybe Text -> Text -> ContentBlock
toolCallChunkAt index identifier name arguments =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockValue =
          object $
            [ "type" .= ("tool_call_chunk" :: Text)
            , "args" .= arguments
            ]
              <> optionalPair "id" identifier
              <> optionalPair "name" name
              <> optionalPair "index" index
      , nonStandardBlockId = identifier
      , nonStandardBlockIndex = BlockIndexInt <$> index
      }
  where
    optionalPair key value = maybe [] (\fieldValue -> [key .= fieldValue]) value

-- | Blank the arguments of every tool call argument delta, as a stream
-- transformer that rewrites events in place would.
blankToolCallDelta :: StreamEvent -> StreamEvent
blankToolCallDelta (ContentBlockDelta index (ToolCallArgsDelta _)) =
  ContentBlockDelta index (ToolCallArgsDelta "")
blankToolCallDelta event = event

-- | Read a JSON field of a non-standard block.
blockJsonField :: Text -> ContentBlock -> Maybe Value
blockJsonField key (NonStandardBlock block) =
  case nonStandardBlockValue block of
    Object objectValue -> KeyMap.lookup (Key.fromText key) objectValue
    _ -> Nothing
blockJsonField _ (TextBlock _) = Nothing

-- | Read a text JSON field of a non-standard block.
blockJsonText :: Text -> ContentBlock -> Maybe Text
blockJsonText key block = case blockJsonField key block of
  Just (String value) -> Just value
  _ -> Nothing

-- | The JSON object carried by a started non-standard block.
startedValue :: ContentBlock -> Value
startedValue (NonStandardBlock block) = nonStandardBlockValue block
startedValue other = error ("expected a non-standard start, got " <> show other)

-- | The JSON object carried by a finalized non-standard block.
finalizedValue :: ContentBlock -> Value
finalizedValue (NonStandardBlock block) = nonStandardBlockValue block
finalizedValue other = error ("expected a non-standard block, got " <> show other)

-- | One assembled message with no optional metadata.
messageOf :: Maybe Text -> MessageContent -> Message
messageOf identifier content =
  Message
    { messageId = identifier
    , messageContent = content
    , messageText = ""
    , messageToolCalls = []
    , messageInvalidToolCalls = []
    , messageResponseMetadata = Map.empty
    , messageUsageMetadata = Nothing
    , messageAdditionalKwargs = Map.empty
    }

-- | One chunk of a streamed assistant message with no metadata.
chunkOf :: [ContentBlock] -> MessageChunk
chunkOf content =
  MessageChunk
    { messageChunkContent = content
    , messageChunkId = Nothing
    , messageChunkResponseMetadata = Map.empty
    , messageChunkUsageMetadata = Nothing
    , messageChunkAdditionalKwargs = Map.empty
    }

-- | A pull stream over a fixed list of chunks.
chunkStream :: [MessageChunk] -> IO (Stream MessageChunk)
chunkStream chunks = do
  remaining <- newIORef chunks
  pure
    Stream
      { streamNext = do
          current <- readIORef remaining
          case current of
            [] -> pure Nothing
            (chunk : rest) -> do
              writeIORef remaining rest
              pure (Just chunk)
      }

-- | A run manager whose handler counts the end and error events.
recordingRunManager :: IORef Int -> IORef Int -> RunManager
recordingRunManager ends errors =
  runManagerWithHandlers
    [ countingHandler $ \event -> case event of
        EvLlmEnd {} -> modifyIORef' ends (+ 1)
        EvLlmError {} -> modifyIORef' errors (+ 1)
        _ -> pure ()
    ]

-- | A run manager whose handler records every event it receives.
eventRunManager :: IORef [CallbackEvent] -> RunManager
eventRunManager events =
  runManagerWithHandlers
    [countingHandler (\event -> modifyIORef' events (event :))]

-- | A handler that runs an action on every event.
countingHandler :: (CallbackEvent -> IO ()) -> CallbackHandler
countingHandler action =
  CallbackHandler
    { handlerName = "counter"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = action
    }

-- | The kind of a language-model event, or its constructor name otherwise.
eventKind :: CallbackEvent -> Text
eventKind event = case event of
  EvLlmEnd {} -> "end"
  EvLlmError {} -> "error"
  EvLlmNewToken {} -> "token"
  EvChatModelStart {} -> "start"
  _ -> "other"

-- | A chat model that streams the chunks of an operation and cannot generate.
streamingModel :: (GenerateRequest -> IO [ChatGenerationChunk]) -> ChatModel
streamingModel stream =
  (defaultChatModel "fake" (\_ -> pure (ChatResult [] Nothing)))
    { chatModelStream = Just stream
    }

-- | A provider chunk of one text.
textGenerationChunk :: Text -> ChatGenerationChunk
textGenerationChunk text =
  ChatGenerationChunk (Chat.AIChunk (aiMessageChunk (TextContent text))) Nothing

-- | A chunk list whose cells are produced as they are forced.
--
-- The counter holds the number of cells produced so far.
lazyChunks :: IORef Int -> [ChatGenerationChunk] -> IO [ChatGenerationChunk]
lazyChunks pulls items = case items of
  [] -> pure []
  item : rest -> do
    modifyIORef' pulls (+ 1)
    later <- unsafeInterleaveIO (lazyChunks pulls rest)
    pure (item : later)

-- | A chat model over a fixed list of text chunks.
chunkModel :: [Text] -> IO ChatModel
chunkModel texts =
  pure (streamingModel (\_ -> pure (map textGenerationChunk texts)))

-- | Drain a pull action into its chunks.
drainPull :: IO (Maybe Chat.MessageChunk) -> IO [Chat.MessageChunk]
drainPull pull = go []
  where
    go completed = do
      next <- pull
      case next of
        Nothing -> pure (reverse completed)
        Just chunk -> go (chunk : completed)

-- | Drain a fixed event stream into its list.
drainEventStream :: Stream StreamEvent -> IO [StreamEvent]
drainEventStream stream = go []
  where
    go completed = do
      next <- streamNext stream
      case next of
        Nothing -> pure (reverse completed)
        Just event -> go (event : completed)

-- | A text block at an optional source index.
textBlockAt :: Maybe BlockIndex -> Text -> ContentBlock
textBlockAt index text =
  TextBlock
    TextContentBlock
      { textBlockText = text
      , textBlockAnnotations = []
      , textBlockId = Nothing
      , textBlockIndex = index
      , textBlockExtras = Map.empty
      }

-- | A reasoning block at an optional source index.
reasoningBlock :: Maybe BlockIndex -> Text -> ContentBlock
reasoningBlock index reasoning =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockValue =
          object
            [ "type" .= ("reasoning" :: Text)
            , "reasoning" .= reasoning
            ]
      , nonStandardBlockId = Nothing
      , nonStandardBlockIndex = index
      }

-- | The protocol type name of a content block.
blockTypeName :: ContentBlock -> Text
blockTypeName (TextBlock _) = "text"
blockTypeName (NonStandardBlock block) =
  case nonStandardBlockValue block of
    Object objectValue -> case KeyMap.lookup "type" objectValue of
      Just (String blockType) -> blockType
      _ -> "non_standard"
    _ -> "non_standard"

-- | The text or reasoning value carried by a content block.
blockTextValue :: ContentBlock -> Text
blockTextValue (TextBlock block) = textBlockText block
blockTextValue (NonStandardBlock block) =
  case nonStandardBlockValue block of
    Object objectValue -> case KeyMap.lookup "reasoning" objectValue of
      Just (String reasoning) -> reasoning
      _ -> ""
    _ -> ""

-- | The protocol name of a stream event.
eventName :: StreamEvent -> Text
eventName event = case event of
  MessageStart {} -> "message-start"
  ContentBlockStart {} -> "content-block-start"
  ContentBlockDelta {} -> "content-block-delta"
  ContentBlockFinish {} -> "content-block-finish"
  MessageFinish {} -> "message-finish"
