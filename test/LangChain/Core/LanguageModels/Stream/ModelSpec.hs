module LangChain.Core.LanguageModels.Stream.ModelSpec (spec) where

import Data.Aeson (Value, object, toJSON, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.LanguageModels.Stream.Finish (FinishFields (..))
import LangChain.Core.LanguageModels.Stream.Model
  ( ChatModelStream (..)
  , EventSource (..)
  , InvalidToolCall (..)
  , Message (..)
  , MessageContent (..)
  , ModelStreamError (..)
  , Stream (..)
  , TextProjection (..)
  , ToolCall (..)
  , ToolCallChunk (..)
  , ToolCallProjection (..)
  , closeModelStream
  , newChatModelStream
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
import Test.Hspec (Spec, describe, it, shouldBe, shouldThrow)

-- | The tests of the buffered event stream of a chat model call.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Stream.Model" $ do
  it "lets two raw cursors read the same three events" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls threeEvents
    stream <- newChatModelStream Nothing source
    firstCursor <- newEventCursor stream
    secondCursor <- newEventCursor stream
    first <- drainCursor firstCursor
    second <- drainCursor secondCursor
    first `shouldBe` threeEvents
    second `shouldBe` threeEvents

  it "lets the text cursor and the output see one event stream" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls textEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- textProjectionNext (modelStreamText stream)
    second <- textProjectionNext (modelStreamText stream)
    first `shouldBe` Just "Hello"
    second `shouldBe` Just " world"
    final <- textProjectionFinal (modelStreamText stream)
    final `shouldBe` "Hello world"
    output <- modelStreamOutput stream
    messageId output `shouldBe` Just "msg-1"
    messageText output `shouldBe` "Hello world"
    messageContent output `shouldBe` MessageBlocks [textBlockAt 0 "Hello world"]
    pulled <- readIORef pulls
    pulled `shouldBe` length textEvents

  it "orders a text call and yields nothing after the message finish" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls (textEvents <> [trailingDelta])
    stream <- newChatModelStream (Just "msg-1") source
    cursor <- newEventCursor stream
    events <- drainCursor cursor
    events `shouldBe` textEvents
    pulled <- readIORef pulls
    pulled `shouldBe` length textEvents

  it "keeps the producer id on the start and on the assembled message" $ do
    let start =
          MessageStart
            { messageStartId = Just "msg-producer"
            , messageStartRole = Just "assistant"
            , messageStartMetadata = providerMetadata
            }
        events = [start, ContentBlockFinish (BlockIndexInt 0) (textBlock "Hi"), messageFinish]
    pulls <- newIORef 0
    source <- sourceOf pulls events
    stream <- newChatModelStream (Just "msg-constructor") source
    cursor <- newEventCursor stream
    seen <- drainCursor cursor
    case seen of
      (MessageStart identifier _ metadata : _) -> do
        identifier `shouldBe` Just "msg-producer"
        metadata `shouldBe` providerMetadata
      other -> fail ("unexpected events: " <> show other)
    output <- modelStreamOutput stream
    messageId output `shouldBe` Just "msg-producer"

  it "uses the constructor id when the producer sets none" $ do
    let start =
          MessageStart
            { messageStartId = Nothing
            , messageStartRole = Just "assistant"
            , messageStartMetadata = providerMetadata
            }
        events = [start, ContentBlockFinish (BlockIndexInt 0) (textBlock "Hi"), messageFinish]
    pulls <- newIORef 0
    source <- sourceOf pulls events
    stream <- newChatModelStream (Just "msg-constructor") source
    cursor <- newEventCursor stream
    seen <- drainCursor cursor
    case seen of
      (MessageStart identifier _ metadata : _) -> do
        identifier `shouldBe` Just "msg-constructor"
        metadata `shouldBe` providerMetadata
      other -> fail ("unexpected events: " <> show other)
    output <- modelStreamOutput stream
    messageId output `shouldBe` Just "msg-constructor"

  it "assembles text A at index 0 and text B at index 1 and a text projection of AB" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls twoTextBlockEvents
    stream <- newChatModelStream (Just "msg-1") source
    final <- textProjectionFinal (modelStreamText stream)
    final `shouldBe` "AB"
    output <- modelStreamOutput stream
    messageContent output `shouldBe` MessageBlocks [textBlockAt 0 "A", textBlockAt 1 "B"]
    messageText output `shouldBe` "AB"

  it "yields hel then lo and ends at hello instead of helhello" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls correctedFinishEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- textProjectionNext (modelStreamText stream)
    second <- textProjectionNext (modelStreamText stream)
    third <- textProjectionNext (modelStreamText stream)
    first `shouldBe` Just "hel"
    second `shouldBe` Just "lo"
    third `shouldBe` Nothing
    final <- textProjectionFinal (modelStreamText stream)
    final `shouldBe` "hello"
    output <- modelStreamOutput stream
    messageText output `shouldBe` "hello"
    messageContent output `shouldBe` MessageBlocks [textBlockAt 0 "hello"]

  it "iterates Hi then ' there' and ends at Hi there" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls hiThereEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- textProjectionNext (modelStreamText stream)
    second <- textProjectionNext (modelStreamText stream)
    third <- textProjectionNext (modelStreamText stream)
    first `shouldBe` Just "Hi"
    second `shouldBe` Just " there"
    third `shouldBe` Nothing
    final <- textProjectionFinal (modelStreamText stream)
    final `shouldBe` "Hi there"
    output <- modelStreamOutput stream
    messageText output `shouldBe` "Hi there"
    messageContent output `shouldBe` MessageBlocks [textBlockAt 0 "Hi there"]

  it "yields no text and an empty final text for a data delta at index 1" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls dataOnlyEvents
    stream <- newChatModelStream (Just "msg-1") source
    next <- textProjectionNext (modelStreamText stream)
    next `shouldBe` Nothing
    final <- textProjectionFinal (modelStreamText stream)
    final `shouldBe` ""
    output <- modelStreamOutput stream
    messageText output `shouldBe` ""

  it "yields three tool call chunks for the slices and carries id call_1 and name write_file on every item" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls threeSliceToolCallEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- toolCallProjectionNext (modelStreamToolCalls stream)
    second <- toolCallProjectionNext (modelStreamToolCalls stream)
    third <- toolCallProjectionNext (modelStreamToolCalls stream)
    fourth <- toolCallProjectionNext (modelStreamToolCalls stream)
    first
      `shouldBe` Just
        ToolCallChunk
          { toolCallChunkId = Just "call_1"
          , toolCallChunkName = Just "write_file"
          , toolCallChunkArgs = Just "{\"path\": "
          , toolCallChunkIndex = Nothing
          }
    second
      `shouldBe` Just
        ToolCallChunk
          { toolCallChunkId = Just "call_1"
          , toolCallChunkName = Just "write_file"
          , toolCallChunkArgs = Just "\"a.py\""
          , toolCallChunkIndex = Nothing
          }
    third
      `shouldBe` Just
        ToolCallChunk
          { toolCallChunkId = Just "call_1"
          , toolCallChunkName = Just "write_file"
          , toolCallChunkArgs = Just "}"
          , toolCallChunkIndex = Nothing
          }
    fourth `shouldBe` Nothing
    calls <- toolCallProjectionFinal (modelStreamToolCalls stream)
    calls
      `shouldBe` [ ToolCall
                     { toolCallId = "call_1"
                     , toolCallName = "write_file"
                     , toolCallArgs = object ["path" .= ("a.py" :: Text)]
                     , toolCallType = "tool_call"
                     }
                 ]

  it "yields only the first slice and still assembles args {path: a.py, content: hi} at the finish" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls quietToolCallEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- toolCallProjectionNext (modelStreamToolCalls stream)
    second <- toolCallProjectionNext (modelStreamToolCalls stream)
    first
      `shouldBe` Just
        ToolCallChunk
          { toolCallChunkId = Just "call_1"
          , toolCallChunkName = Just "write_file"
          , toolCallChunkArgs = Just "{\"path\": "
          , toolCallChunkIndex = Nothing
          }
    second `shouldBe` Nothing
    calls <- toolCallProjectionFinal (modelStreamToolCalls stream)
    calls
      `shouldBe` [ ToolCall
                     { toolCallId = "call_1"
                     , toolCallName = "write_file"
                     , toolCallArgs =
                         object
                           [ "path" .= ("a.py" :: Text)
                           , "content" .= ("hi" :: Text)
                           ]
                     , toolCallType = "tool_call"
                     }
                 ]

  it "finishes two reasoning blocks one and two with onetwo" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls twoReasoningBlockEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- textProjectionNext (modelStreamReasoning stream)
    second <- textProjectionNext (modelStreamReasoning stream)
    third <- textProjectionNext (modelStreamReasoning stream)
    first `shouldBe` Just "one"
    second `shouldBe` Just "two"
    third `shouldBe` Nothing
    final <- textProjectionFinal (modelStreamReasoning stream)
    final `shouldBe` "onetwo"

  it "joins reasoning blocks in ascending index order when block 1 streams first" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls reversedReasoningBlockEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- textProjectionNext (modelStreamReasoning stream)
    second <- textProjectionNext (modelStreamReasoning stream)
    third <- textProjectionNext (modelStreamReasoning stream)
    first `shouldBe` Just "two"
    second `shouldBe` Just "one"
    third `shouldBe` Nothing
    final <- textProjectionFinal (modelStreamReasoning stream)
    final `shouldBe` "onetwo"

  it "yields thi then nking and ends at thinking for a corrected reasoning finish" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls correctedReasoningFinishEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- textProjectionNext (modelStreamReasoning stream)
    second <- textProjectionNext (modelStreamReasoning stream)
    third <- textProjectionNext (modelStreamReasoning stream)
    first `shouldBe` Just "thi"
    second `shouldBe` Just "nking"
    third `shouldBe` Nothing
    final <- textProjectionFinal (modelStreamReasoning stream)
    final `shouldBe` "thinking"

  it "ends at XXXbb after block 0 streams aaa, block 1 streams bb, block 0 finishes XXX and block 1 finishes bb" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls outOfOrderFinishEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- textProjectionNext (modelStreamText stream)
    second <- textProjectionNext (modelStreamText stream)
    third <- textProjectionNext (modelStreamText stream)
    first `shouldBe` Just "aaa"
    second `shouldBe` Just "bb"
    third `shouldBe` Nothing
    final <- textProjectionFinal (modelStreamText stream)
    final `shouldBe` "XXXbb"
    output <- modelStreamOutput stream
    messageText output `shouldBe` "XXXbb"
    messageContent output `shouldBe` MessageBlocks [textBlockAt 0 "XXX", textBlockAt 1 "bb"]

  it "assembles a text block, finish_reason stop, model_provider anthropic and usage input 10, output 5, total 15" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls finishedCallEvents
    stream <- newChatModelStream (Just "msg-1") source
    output <- modelStreamOutput stream
    messageId output `shouldBe` Just "msg-1"
    messageContent output `shouldBe` MessageBlocks [textBlockAt 0 "Hello"]
    messageText output `shouldBe` "Hello"
    Map.lookup "finish_reason" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("stop" :: Text))
    Map.lookup "model_provider" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("anthropic" :: Text))
    Map.lookup "model_name" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("claude-4" :: Text))
    Map.lookup "output_version" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("v1" :: Text))
    messageUsageMetadata output `shouldBe` Just reportedUsage

  it "replaces a provider responses/v1 output_version with v1" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls providerVersionEvents
    stream <- newChatModelStream (Just "msg-1") source
    output <- modelStreamOutput stream
    Map.lookup "output_version" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("v1" :: Text))
    Map.lookup "finish_reason" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("length" :: Text))

  it "orders the response metadata as start, finish, finish fields and output version" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls metadataOrderEvents
    stream <- newChatModelStream (Just "msg-1") source
    output <- modelStreamOutput stream
    Map.lookup "model_provider" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("anthropic" :: Text))
    Map.lookup "model_name" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("finish-model" :: Text))
    Map.lookup "finish_reason" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("stop" :: Text))
    Map.lookup "output_version" (messageResponseMetadata output)
      `shouldBe` Just (toJSON ("v1" :: Text))

  it "keeps the minimal {id, name, args, type} tool call shape" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls minimalToolCallEvents
    stream <- newChatModelStream (Just "msg-1") source
    output <- modelStreamOutput stream
    messageToolCalls output
      `shouldBe` [ ToolCall
                     { toolCallId = "tc1"
                     , toolCallName = "search"
                     , toolCallArgs = object ["q" .= ("hi" :: Text)]
                     , toolCallType = "tool_call"
                     }
                 ]

  it "keeps the invalid tool calls and the additional keyword arguments" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls invalidToolCallEvents
    stream <- newChatModelStream (Just "msg-1") source
    output <- modelStreamOutput stream
    messageInvalidToolCalls output
      `shouldBe` [ InvalidToolCall
                     { invalidToolCallType = "invalid_tool_call"
                     , invalidToolCallId = Just "bad_1"
                     , invalidToolCallName = Just "search"
                     , invalidToolCallArgs = Just "not json"
                     , invalidToolCallError =
                         Just "Failed to parse tool call arguments as JSON"
                     }
                 ]
    Map.lookup "signature" (messageAdditionalKwargs output)
      `shouldBe` Just (toJSON ("abc" :: Text))

  it "uses the accumulated text as content when no block finished" $ do
    pulls <- newIORef 0
    source <- sourceOf pulls unfinishedTextEvents
    stream <- newChatModelStream (Just "msg-1") source
    output <- modelStreamOutput stream
    messageContent output `shouldBe` MessageText "partial"
    messageText output `shouldBe` "partial"

  it "asks the source for no more chunk after a close and makes the second close a no-op" $ do
    pulls <- newIORef 0
    closes <- newIORef 0
    source <- sourceOfWithClose pulls closes hiThereEvents
    stream <- newChatModelStream (Just "msg-1") source
    first <- textProjectionNext (modelStreamText stream)
    first `shouldBe` Just "Hi"
    pullsBeforeClose <- readIORef pulls
    closeModelStream stream
    closeModelStream stream
    closeCount <- readIORef closes
    closeCount `shouldBe` 1
    pullsAfterClose <- readIORef pulls
    pullsAfterClose `shouldBe` pullsBeforeClose
    finished <- modelStreamFinished stream
    finished `shouldBe` False
    cursor <- newEventCursor stream
    streamNext cursor `shouldThrow` (== ModelStreamClosed)
    modelStreamOutput stream `shouldThrow` (== ModelStreamClosed)
    textProjectionFinal (modelStreamText stream)
      `shouldThrow` (== ModelStreamClosed)

  it "keeps the assembled message and the end after a close that follows the message finish" $ do
    pulls <- newIORef 0
    closes <- newIORef 0
    source <- sourceOfWithClose pulls closes textEvents
    stream <- newChatModelStream (Just "msg-1") source
    output <- modelStreamOutput stream
    messageText output `shouldBe` "Hello world"
    finishedBeforeClose <- modelStreamFinished stream
    finishedBeforeClose `shouldBe` True
    closeModelStream stream
    closeModelStream stream
    closeCount <- readIORef closes
    closeCount `shouldBe` 1
    finishedAfterClose <- modelStreamFinished stream
    finishedAfterClose `shouldBe` True
    outputAfterClose <- modelStreamOutput stream
    outputAfterClose `shouldBe` output
    finalText <- textProjectionFinal (modelStreamText stream)
    finalText `shouldBe` "Hello world"

-- | The three events read by the two raw cursors.
threeEvents :: [StreamEvent]
threeEvents =
  [ MessageStart
      { messageStartId = Just "msg-1"
      , messageStartRole = Just "assistant"
      , messageStartMetadata = Map.empty
      }
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta "Hi")
  , messageFinish
  ]

-- | The six events of the text call scenario.
textEvents :: [StreamEvent]
textEvents =
  [ MessageStart
      { messageStartId = Just "msg-1"
      , messageStartRole = Just "assistant"
      , messageStartMetadata = Map.empty
      }
  , ContentBlockStart (BlockIndexInt 0) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta "Hello")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta " world")
  , ContentBlockFinish (BlockIndexInt 0) (textBlock "Hello world")
  , messageFinish
  ]

-- | An event that a source keeps after the message finish.
trailingDelta :: StreamEvent
trailingDelta = ContentBlockDelta (BlockIndexInt 0) (TextDelta "tail")

-- | Two text blocks at wire indices 0 and 1.
twoTextBlockEvents :: [StreamEvent]
twoTextBlockEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta "A")
  , ContentBlockFinish (BlockIndexInt 0) (textBlock "A")
  , ContentBlockStart (BlockIndexInt 1) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 1) (TextDelta "B")
  , ContentBlockFinish (BlockIndexInt 1) (textBlock "B")
  , messageFinish
  ]

-- | One text block whose finish corrects the partial text @hel@ to @hello@.
correctedFinishEvents :: [StreamEvent]
correctedFinishEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta "hel")
  , ContentBlockFinish (BlockIndexInt 0) (textBlock "hello")
  , messageFinish
  ]

-- | One text block that streams @Hi@ and @ there@.
hiThereEvents :: [StreamEvent]
hiThereEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta "Hi")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta " there")
  , ContentBlockFinish (BlockIndexInt 0) (textBlock "Hi there")
  , messageFinish
  ]

-- | A data delta at index 1 and no text delta.
dataOnlyEvents :: [StreamEvent]
dataOnlyEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 1) (dataBlock (toJSON ("payload" :: Text)))
  , ContentBlockDelta (BlockIndexInt 1) (DataDelta (toJSON ("payload" :: Text)))
  , ContentBlockFinish (BlockIndexInt 1) (dataBlock (toJSON ("payload" :: Text)))
  , messageFinish
  ]

-- | A client tool call streamed as three argument slices.
threeSliceToolCallEvents :: [StreamEvent]
threeSliceToolCallEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (toolCallChunkBlock "call_1" "write_file" "")
  , ContentBlockDelta (BlockIndexInt 0) (ToolCallArgsDelta "{\"path\": ")
  , ContentBlockDelta (BlockIndexInt 0) (ToolCallArgsDelta "\"a.py\"")
  , ContentBlockDelta (BlockIndexInt 0) (ToolCallArgsDelta "}")
  , ContentBlockFinish
      (BlockIndexInt 0)
      (toolCallBlock "call_1" "write_file" (object ["path" .= ("a.py" :: Text)]))
  , messageFinish
  ]

-- | A client tool call whose snapshots stop extending after the first slice.
quietToolCallEvents :: [StreamEvent]
quietToolCallEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (toolCallChunkBlock "call_1" "write_file" "")
  , ContentBlockDelta (BlockIndexInt 0) (toolCallSnapshot "{\"path\": ")
  , ContentBlockDelta (BlockIndexInt 0) (toolCallSnapshot "{")
  , ContentBlockDelta (BlockIndexInt 0) (toolCallSnapshot "{\"path\": \"a.py\", ")
  , ContentBlockDelta (BlockIndexInt 0) (ToolCallArgsDelta "\"content\": \"hi\"}")
  , ContentBlockFinish
      (BlockIndexInt 0)
      ( toolCallBlock
          "call_1"
          "write_file"
          ( object
              [ "path" .= ("a.py" :: Text)
              , "content" .= ("hi" :: Text)
              ]
          )
      )
  , messageFinish
  ]

-- | Two reasoning blocks at wire indices 0 and 1.
twoReasoningBlockEvents :: [StreamEvent]
twoReasoningBlockEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (reasoningBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (ReasoningDelta "one")
  , ContentBlockFinish (BlockIndexInt 0) (reasoningBlock "one")
  , ContentBlockStart (BlockIndexInt 1) (reasoningBlock "")
  , ContentBlockDelta (BlockIndexInt 1) (ReasoningDelta "two")
  , ContentBlockFinish (BlockIndexInt 1) (reasoningBlock "two")
  , messageFinish
  ]

-- | Two reasoning blocks whose deltas arrive in the opposite order of their
-- wire indices.
reversedReasoningBlockEvents :: [StreamEvent]
reversedReasoningBlockEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 1) (reasoningBlock "")
  , ContentBlockDelta (BlockIndexInt 1) (ReasoningDelta "two")
  , ContentBlockFinish (BlockIndexInt 1) (reasoningBlock "two")
  , ContentBlockStart (BlockIndexInt 0) (reasoningBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (ReasoningDelta "one")
  , ContentBlockFinish (BlockIndexInt 0) (reasoningBlock "one")
  , messageFinish
  ]

-- | One reasoning block whose finish corrects the partial reasoning @thi@ to
-- @thinking@.
correctedReasoningFinishEvents :: [StreamEvent]
correctedReasoningFinishEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (reasoningBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (ReasoningDelta "thi")
  , ContentBlockFinish (BlockIndexInt 0) (reasoningBlock "thinking")
  , messageFinish
  ]

-- | Two text blocks whose finishes arrive out of order.
outOfOrderFinishEvents :: [StreamEvent]
outOfOrderFinishEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta "aaa")
  , ContentBlockStart (BlockIndexInt 1) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 1) (TextDelta "bb")
  , ContentBlockFinish (BlockIndexInt 0) (textBlock "XXX")
  , ContentBlockFinish (BlockIndexInt 1) (textBlock "bb")
  , messageFinish
  ]

-- | The token usage of the finished-call scenario.
reportedUsage :: UsageMetadata
reportedUsage =
  UsageMetadata
    { usageInputTokens = 10
    , usageOutputTokens = 5
    , usageTotalTokens = 15
    , usageInputTokenDetails = Map.empty
    , usageOutputTokenDetails = Map.empty
    }

-- | A finished call with a text block, a stop reason and usage.
finishedCallEvents :: [StreamEvent]
finishedCallEvents =
  [ MessageStart
      { messageStartId = Just "msg-1"
      , messageStartRole = Just "assistant"
      , messageStartMetadata = providerMetadata
      }
  , ContentBlockStart (BlockIndexInt 0) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta "Hello")
  , ContentBlockFinish (BlockIndexInt 0) (textBlock "Hello")
  , MessageFinish
      { messageFinishMetadata =
          Map.fromList [("finish_reason", toJSON ("stop" :: Text))]
      , messageFinishUsage = Just reportedUsage
      , messageFinishFields = FinishFields (Just "stop") Nothing Nothing
      , messageFinishAdditionalKwargs = Map.empty
      }
  ]

-- | A call whose finish advertises the provider output version @responses/v1@.
providerVersionEvents :: [StreamEvent]
providerVersionEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta "hi")
  , ContentBlockFinish (BlockIndexInt 0) (textBlock "hi")
  , MessageFinish
      { messageFinishMetadata =
          Map.fromList
            [ ("finish_reason", toJSON ("length" :: Text))
            , ("output_version", toJSON ("responses/v1" :: Text))
            ]
      , messageFinishUsage = Nothing
      , messageFinishFields = FinishFields (Just "length") Nothing Nothing
      , messageFinishAdditionalKwargs = Map.empty
      }
  ]

-- | A call whose start, finish and finish fields disagree, to prove the merge
-- order of the response metadata.
metadataOrderEvents :: [StreamEvent]
metadataOrderEvents =
  [ MessageStart
      { messageStartId = Just "msg-1"
      , messageStartRole = Just "assistant"
      , messageStartMetadata = providerMetadata
      }
  , ContentBlockFinish (BlockIndexInt 0) (textBlock "Hi")
  , MessageFinish
      { messageFinishMetadata =
          Map.fromList
            [ ("model_name", toJSON ("finish-model" :: Text))
            , ("finish_reason", toJSON ("length" :: Text))
            , ("output_version", toJSON ("responses/v1" :: Text))
            ]
      , messageFinishUsage = Nothing
      , messageFinishFields = FinishFields (Just "stop") Nothing Nothing
      , messageFinishAdditionalKwargs = Map.empty
      }
  ]

-- | A message that finishes one client tool call.
minimalToolCallEvents :: [StreamEvent]
minimalToolCallEvents =
  [ messageStart
  , ContentBlockFinish
      (BlockIndexInt 0)
      (toolCallBlock "tc1" "search" (object ["q" .= ("hi" :: Text)]))
  , messageFinish
  ]

-- | A message that finishes an invalid tool call and carries additional
-- keyword arguments.
invalidToolCallEvents :: [StreamEvent]
invalidToolCallEvents =
  [ messageStart
  , ContentBlockFinish (BlockIndexInt 0) invalidToolCallBlock
  , MessageFinish
      { messageFinishMetadata = Map.empty
      , messageFinishUsage = Nothing
      , messageFinishFields = FinishFields Nothing Nothing Nothing
      , messageFinishAdditionalKwargs =
          Map.fromList [("signature", toJSON ("abc" :: Text))]
      }
  ]

-- | A call that streams text but finishes no block.
unfinishedTextEvents :: [StreamEvent]
unfinishedTextEvents =
  [ messageStart
  , ContentBlockStart (BlockIndexInt 0) (textBlock "")
  , ContentBlockDelta (BlockIndexInt 0) (TextDelta "partial")
  , messageFinish
  ]

-- | An invalid tool call block with its raw arguments and parse failure.
invalidToolCallBlock :: ContentBlock
invalidToolCallBlock =
  nonStandardBlock
    ( object
        [ "type" .= ("invalid_tool_call" :: Text)
        , "id" .= ("bad_1" :: Text)
        , "name" .= ("search" :: Text)
        , "args" .= ("not json" :: Text)
        , "error" .= ("Failed to parse tool call arguments as JSON" :: Text)
        ]
    )

-- | The message start used by the accumulation scenarios.
messageStart :: StreamEvent
messageStart =
  MessageStart
    { messageStartId = Just "msg-1"
    , messageStartRole = Just "assistant"
    , messageStartMetadata = Map.empty
    }

-- | The one message finish used by the scenarios.
messageFinish :: StreamEvent
messageFinish =
  MessageFinish
    { messageFinishMetadata = Map.empty
    , messageFinishUsage = Nothing
    , messageFinishFields = FinishFields Nothing Nothing Nothing
    , messageFinishAdditionalKwargs = Map.empty
    }

-- | The response metadata of the start identity scenarios.
providerMetadata :: Map Text Value
providerMetadata =
  Map.fromList
    [ ("provider", toJSON ("anthropic" :: Text))
    , ("model", toJSON ("claude-4" :: Text))
    ]

-- | A text block with the given text.
textBlock :: Text -> ContentBlock
textBlock text =
  TextBlock
    TextContentBlock
      { textBlockText = text
      , textBlockAnnotations = []
      , textBlockId = Nothing
      , textBlockIndex = Nothing
      , textBlockExtras = Map.empty
      }

-- | A text block that carries the given wire index and text.
textBlockAt :: Int -> Text -> ContentBlock
textBlockAt index text =
  TextBlock
    TextContentBlock
      { textBlockText = text
      , textBlockAnnotations = []
      , textBlockId = Nothing
      , textBlockIndex = Just (BlockIndexInt index)
      , textBlockExtras = Map.empty
      }

-- | A non-standard block that carries the given value.
nonStandardBlock :: Value -> ContentBlock
nonStandardBlock value =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockValue = value
      , nonStandardBlockId = Nothing
      , nonStandardBlockIndex = Nothing
      }

-- | A data block that carries the given value.
dataBlock :: Value -> ContentBlock
dataBlock value =
  nonStandardBlock
    ( object
        [ "type" .= ("data" :: Text)
        , "data" .= value
        ]
    )

-- | A reasoning block that carries the given reasoning.
reasoningBlock :: Text -> ContentBlock
reasoningBlock reasoning =
  nonStandardBlock
    ( object
        [ "type" .= ("reasoning" :: Text)
        , "reasoning" .= reasoning
        ]
    )

-- | A client tool call start block with its identity and initial arguments.
toolCallChunkBlock :: Text -> Text -> Text -> ContentBlock
toolCallChunkBlock identifier name arguments =
  nonStandardBlock
    ( object
        [ "type" .= ("tool_call_chunk" :: Text)
        , "id" .= identifier
        , "name" .= name
        , "args" .= arguments
        ]
    )

-- | A finished client tool call block with its parsed arguments.
toolCallBlock :: Text -> Text -> Value -> ContentBlock
toolCallBlock identifier name arguments =
  nonStandardBlock
    ( object
        [ "type" .= ("tool_call" :: Text)
        , "id" .= identifier
        , "name" .= name
        , "args" .= arguments
        ]
    )

-- | A tool call argument snapshot delta.
toolCallSnapshot :: Text -> Delta
toolCallSnapshot arguments =
  BlockSnapshotDelta
    ( Map.fromList
        [ ("type", toJSON ("tool_call_chunk" :: Text))
        , ("args", toJSON arguments)
        ]
    )

-- | Build a source that yields the events in order and counts its pulls.
sourceOf :: IORef Int -> [StreamEvent] -> IO EventSource
sourceOf pulls events = do
  closes <- newIORef 0
  sourceOfWithClose pulls closes events

-- | Build a source that also counts its close calls.
sourceOfWithClose :: IORef Int -> IORef Int -> [StreamEvent] -> IO EventSource
sourceOfWithClose pulls closes events = do
  remaining <- newIORef events
  pure
    EventSource
      { eventSourceNext = do
          modifyIORef' pulls (+ 1)
          current <- readIORef remaining
          case current of
            [] -> pure Nothing
            (event : rest) -> do
              writeIORef remaining rest
              pure (Just event)
      , eventSourceClose = modifyIORef' closes (+ 1)
      }

-- | Drain a raw cursor to the end of its log.
drainCursor :: Stream StreamEvent -> IO [StreamEvent]
drainCursor cursor = go []
  where
    go completed = do
      next <- streamNext cursor
      case next of
        Nothing -> pure (reverse completed)
        Just event -> go (event : completed)
