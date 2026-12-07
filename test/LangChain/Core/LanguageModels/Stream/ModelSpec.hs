module LangChain.Core.LanguageModels.Stream.ModelSpec (spec) where

import Data.Aeson (Value, toJSON)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.LanguageModels.Stream.Finish (FinishFields (..))
import LangChain.Core.LanguageModels.Stream.Model
  ( ChatModelStream (..)
  , EventSource (..)
  , Message (..)
  , Stream (..)
  , TextProjection (..)
  , newChatModelStream
  )
import LangChain.Core.LanguageModels.Stream.Types
  ( BlockIndex (..)
  , ContentBlock (..)
  , Delta (..)
  , StreamEvent (..)
  , TextContentBlock (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe)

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
    messageContent output `shouldBe` [textBlock "Hello world"]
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

-- | Build a source that yields the events in order and counts its pulls.
sourceOf :: IORef Int -> [StreamEvent] -> IO EventSource
sourceOf pulls events = do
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
      , eventSourceClose = pure ()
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
