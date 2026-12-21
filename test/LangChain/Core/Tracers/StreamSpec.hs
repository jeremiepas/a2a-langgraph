{-# LANGUAGE OverloadedStrings #-}

module LangChain.Core.Tracers.StreamSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (ErrorCall (..), throwIO, try)
import Control.Monad (forM_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Control.Exception (toException)
import Data.Map.Strict (Map)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , LlmResponse (..)
  , RunId (..)
  , emptyManager
  , eventMetaFor
  , noopHandler
  )
import LangChain.Core.Callbacks.Config (RunnableConfig (..), defaultRunnableConfig)
import LangChain.Core.Callbacks.Manager (StartOptions (..), defaultStartOptions, onChainStart)
import LangChain.Core.Messages (Message (..), MessageChunk (..), aiMessage, aiMessageChunk, humanMessage)
import LangChain.Core.Messages.Base (Content (..))
import LangChain.Core.Tracers.Core (messageChunkDump, messageDump)
import LangChain.Core.Tracers.Stream.Event
  ( EventStreamHandler (..)
  , EventStreamOptions (..)
  , EventStreamState (..)
  , addConfigHandler
  , configWithRunId
  , streamEvents
  , InputState (..)
  , RunInfo (..)
  , StreamError (..)
  , emptyEventStreamState
  , handleEvent
  , newEventStreamHandler
  )
import LangChain.Core.Tracers.Stream.Memory
  ( MemoryStream
  , memoryClose
  , memoryDrain
  , memoryReceive
  , memorySend
  , newMemoryStream
  )
import LangChain.Core.Tracers.Stream.Source (Stream (..), streamOfList)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import LangChain.Core.Tracers.Stream.Uuid (Uuid7State (..), uuid7, uuid7FromNanos, uuid7Step, uuid7Text)
import qualified LangChain.Core.Utils.Uuid as UtilsUuid
import LangChain.Core.Tracers.Stream.Filter
  ( EventFilter (..)
  , defaultEventFilter
  , includeEvent
  , includeRun
  )
import LangChain.Core.Tracers.Stream.Patch
  ( LogOperation (..)
  , PatchError (..)
  , PatchOp (..)
  , applyOperation
  , RunLog (..)
  , RunLogPatch (..)
  , addJsonValues
  , applyPatch
  , diffValues
  , combineLog
  , combinePatches
  , logOperationJSON
  , runLogPatchJSON
  )
import LangChain.Core.Tracers.Stream.Schema
import LangChain.Core.Tracers.Stream.Log
  ( LogRun (..)
  , LogStreamHandler (..)
  , defaultLogStreamOptions
  , RunLogOptions (..)
  , defaultRunLogOptions
  , formatLogTime
  , newLogStreamHandler
  , streamRunLog
  , streamRunLogs
  )
import Data.List (isPrefixOf, isSuffixOf)
import Data.Time (UTCTime (..), fromGregorian)
import qualified LangChain.Core.Tracers.Stream as S
import System.Directory (doesDirectoryExist, listDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldReturn)

-- | One group per requirement of the event-stream spec; the examples are added by the later tasks.
spec :: Spec
spec = describe "LangChain.Core.Tracers.Stream" $ do
  describe "a stream is read one item at a time" $ do
    it "returns the end on the first read of an empty stream" $ do
      s <- streamOfList ([] :: [Int])
      streamNext s >>= (`shouldBe` Nothing)
    it "reads a two-item list and then the end three times" $ do
      s <- streamOfList [1, 2 :: Int]
      r <- sequence (replicate 5 (streamNext s))
      r `shouldBe` [Just 1, Just 2, Nothing, Nothing, Nothing]
    let fire cfg ev = forM_ (handlersOf cfg) (\h -> handlerOn h ev)
        metaFor cfg = mkMeta (maybe (RunId "none") id (rcRunId cfg)) Nothing [] Map.empty (Just "reverse")
        -- The lambda reverse: start on the first pull, end on the second.
        reverseCall pulls cfg = do
          pure . Stream $ do
            n <- atomicModifyIORef' pulls (\k -> (k + 1, k))
            case n of
              0 -> do
                fire cfg (evChainStart (metaFor cfg) Nothing Null (String "hello"))
                pure (Just (String "olleh"))
              1 -> do
                fire cfg (EvChainEnd (metaFor cfg) (String "olleh"))
                pure Nothing
              _ -> pure Nothing
        eventsOf pulls = do
          s <- streamEvents (EventStreamOptions defaultEventFilter) (String "hello") (reverseCall pulls) (defaultRunnableConfig)
          pure s
        outcome e = case e of
          StandardEvent {} -> (seEvent e, seName e, edInput (seData e), edOutput (seData e), edChunk (seData e))
          _ -> ("custom", "", Nothing, Nothing, Nothing)
    it "reads reverse as chain start, chain stream, chain end, then the end" $ do
      pulls <- newIORef (0 :: Int)
      s <- eventsOf pulls
      rs <- sequence (replicate 4 (streamNext s))
      map (fmap outcome) rs
        `shouldBe` [ Just ("on_chain_start", "reverse", Just (EventJson (String "hello")), Nothing, Nothing)
                   , Just ("on_chain_stream", "reverse", Nothing, Nothing, Just (EventJson (String "olleh")))
                   , Just ("on_chain_end", "reverse", Nothing, Just (EventJson (String "olleh")), Nothing)
                   , Nothing
                   ]
    it "keeps returning the end after the last event" $ do
      pulls <- newIORef (0 :: Int)
      s <- eventsOf pulls
      rs <- sequence (replicate 6 (streamNext s))
      map (fmap seEvent) rs
        `shouldBe` [Just "on_chain_start", Just "on_chain_stream", Just "on_chain_end", Nothing, Nothing, Nothing]
    it "does not advance the call after two events until the next read" $ do
      pulls <- newIORef (0 :: Int)
      s <- eventsOf pulls
      readIORef pulls >>= (`shouldBe` 0)
      _ <- streamNext s
      _ <- streamNext s
      readIORef pulls >>= (`shouldBe` 1)
      _ <- streamNext s
      readIORef pulls >>= (`shouldBe` 2)
    it "keeps an existing callback handler and appends the event handler" $ do
      let cfg = addConfigHandler (noopHandler "extra") defaultRunnableConfig {rcCallbacks = HandlerList [noopHandler "mine"]}
      map handlerName (handlersOf cfg) `shouldBe` ["mine", "extra"]
    it "adds the event handler to a copy of a callback manager as an inheritable handler" $ do
      let manager = emptyManager {managerHandlers = [noopHandler "mine"]}
          cfg = addConfigHandler (noopHandler "extra") defaultRunnableConfig {rcCallbacks = ManagerCallbacks manager}
      case rcCallbacks cfg of
        ManagerCallbacks m -> do
          map handlerName (managerHandlers m) `shouldBe` ["mine", "extra"]
          map handlerName (managerInheritableHandlers m) `shouldBe` ["extra"]
        _ -> expectationFailure "expected a callback manager"
      map handlerName (managerHandlers manager) `shouldBe` ["mine"]
    it "keeps an explicit rcRunId and fills an absent one with a UUIDv7" $ do
      kept <- configWithRunId defaultRunnableConfig {rcRunId = Just (RunId "fixed")}
      rcRunId kept `shouldBe` Just (RunId "fixed")
      filled <- configWithRunId (defaultRunnableConfig)
      fmap (T.length . unRunId) (rcRunId filled) `shouldBe` Just 36
    it "closes the stream when the call ends" $ do
      s <- streamEvents (EventStreamOptions defaultEventFilter) Null (\_ -> streamOfList []) (defaultRunnableConfig)
      rs <- sequence (replicate 2 (streamNext s))
      map (fmap seEvent) rs `shouldBe` [Nothing, Nothing]
  describe "the streaming handler protocol" $ do
    let r = RunId "r"
        startR h = handlerOn (eventStreamCallbacks h) (evChainStart (mkMeta r Nothing [] Map.empty (Just "c")) Nothing Null Null)
        drainAll s = do
          x <- streamNext s
          case x of
            Nothing -> pure []
            Just c -> (c :) <$> drainAll s
        streamChunks h = [(seEvent e, edChunk (seData e)) | e@StandardEvent {} <- h, seEvent e == "on_chain_stream"]
    it "emits one on_chain_stream event for each chunk of the first tap" $ do
      h <- newEventStreamHandler defaultEventFilter
      startR h
      _ <- eventStreamDrain h
      tapped <- streamOfList [Number 1, Number 2] >>= eventStreamTap h r
      chunks <- drainAll tapped
      chunks `shouldBe` [Number 1, Number 2]
      evs <- eventStreamDrain h
      streamChunks evs
        `shouldBe` [("on_chain_stream", Just (EventJson (Number 1))), ("on_chain_stream", Just (EventJson (Number 2)))]
    it "emits each stream event when its chunk is read, not before" $ do
      h <- newEventStreamHandler defaultEventFilter
      startR h
      _ <- eventStreamDrain h
      tapped <- streamOfList [Number 1, Number 2] >>= eventStreamTap h r
      eventStreamDrain h `shouldReturn` []
      _ <- streamNext tapped
      fmap length (eventStreamDrain h) `shouldReturn` 1
    it "passes a second tap through without an event" $ do
      h <- newEventStreamHandler defaultEventFilter
      startR h
      _ <- eventStreamDrain h
      _ <- streamOfList [Number 1] >>= eventStreamTap h r
      second <- streamOfList [Number 2, Number 3] >>= eventStreamTap h r
      drainAll second `shouldReturn` [Number 2, Number 3]
      eventStreamDrain h `shouldReturn` []
    it "passes an unknown run through without an event" $ do
      h <- newEventStreamHandler defaultEventFilter
      tapped <- streamOfList [Number 1] >>= eventStreamTap h (RunId "nobody")
      drainAll tapped `shouldReturn` [Number 1]
      eventStreamDrain h `shouldReturn` []
    it "passes the chunks of a run that has ended through without an event" $ do
      h <- newEventStreamHandler defaultEventFilter
      startR h
      handlerOn (eventStreamCallbacks h) (EvChainEnd (mkMeta r Nothing [] Map.empty Nothing) Null)
      _ <- eventStreamDrain h
      tapped <- streamOfList [Number 1] >>= eventStreamTap h r
      drainAll tapped `shouldReturn` [Number 1]
      eventStreamDrain h `shouldReturn` []
    it "ends an empty tap without an event" $ do
      h <- newEventStreamHandler defaultEventFilter
      startR h
      _ <- eventStreamDrain h
      tapped <- streamOfList [] >>= eventStreamTap h r
      streamNext tapped `shouldReturn` Nothing
      eventStreamDrain h `shouldReturn` []
    it "silences the tokens of a tapped run" $ do
      h <- newEventStreamHandler defaultEventFilter
      let m = mkMeta r Nothing [] Map.empty (Just "l")
      handlerOn (eventStreamCallbacks h) (evLlmStart m Null "p")
      _ <- eventStreamDrain h
      _ <- streamOfList [] >>= eventStreamTap h r
      handlerOn (eventStreamCallbacks h) (evLlmNewToken m "t" Nothing)
      eventStreamDrain h `shouldReturn` []
  describe "the memory stream between a writer and a reader" $ do
    it "delivers 0, 1, 2 then the end after close" $ do
      m <- newMemoryStream
      mapM_ (memorySend m) [0, 1, 2 :: Int]
      memoryClose m
      r <- sequence (replicate 4 (memoryReceive m))
      r `shouldBe` [Just 0, Just 1, Just 2, Nothing]
    it "ignores a send after close without raising" $ do
      m <- newMemoryStream
      memorySend m (1 :: Int)
      memoryClose m
      memorySend m 2
      r <- sequence (replicate 2 (memoryReceive m))
      r `shouldBe` [Just 1, Nothing]
    it "closes twice without raising and returns the end to every later read" $ do
      m <- newMemoryStream :: IO (MemoryStream Int)
      memoryClose m
      memoryClose m
      r <- sequence (replicate 3 (memoryReceive m))
      r `shouldBe` [Nothing, Nothing, Nothing]
    it "delivers from a writer on a second thread while the reader drains" $ do
      m <- newMemoryStream
      _ <- forkIO $ do
        forM_ [0, 1, 2 :: Int] $ \i -> threadDelay 10000 >> memorySend m i
        memoryClose m
      r <- sequence (replicate 4 (memoryReceive m))
      r `shouldBe` [Just 0, Just 1, Just 2, Nothing]
    it "drains every queued item without waiting and leaves the channel open" $ do
      m <- newMemoryStream
      mapM_ (memorySend m) [0, 1, 2 :: Int]
      memoryDrain m >>= (`shouldBe` [0, 1, 2])
      memoryDrain m >>= (`shouldBe` [])
      memorySend m 3
      memoryDrain m >>= (`shouldBe` [3])
      memoryClose m
      memoryReceive m >>= (`shouldBe` Nothing)
    it "drains an empty channel to []" $ do
      m <- newMemoryStream :: IO (MemoryStream Int)
      memoryDrain m >>= (`shouldBe` [])
  describe "monotonic time-ordered run identifiers" $ do
    it "starts the 1704067200123456789 identifier with 018cc251-f47b-7 and an RFC 9562 variant, after clock identifiers" $ do
      _ <- uuid7
      _ <- uuid7
      u <- uuid7FromNanos 1704067200123456789
      T.take 15 u `shouldBe` "018cc251-f47b-7"
      T.length u `shouldBe` 36
      (T.index u 19 `elem` ("89ab" :: String)) `shouldBe` True
    it "generates 100000 strictly increasing identifiers from the clock" $ do
      us <- mapM (const uuid7) [1 .. 100000 :: Int]
      and (zipWith (<) us (drop 1 us)) `shouldBe` True
    it "advances one millisecond and restarts the counter on overflow" $ do
      let full = Uuid7State 1704067200123 (2 ^ (42 :: Int) - 1)
          ((ms, counter), next) = uuid7Step True 1704067200123 5 full
          u = uuid7Text ms counter 0
      (ms, counter, next) `shouldBe` (1704067200124, 5, Uuid7State 1704067200124 5)
      T.take 15 u `shouldBe` "018cc251-f47c-7"
      -- the first counter nibble holds the top counter bits, whose top bit is zero
      (T.index u 15 `elem` ("01234567" :: String)) `shouldBe` True
      let ((ms2, counter2), _) = uuid7Step True 1704067200124 9 next
      (ms2, counter2) `shouldBe` (1704067200124, 6)
      (uuid7Text ms2 counter2 0 > u) `shouldBe` True
    it "keeps an explicit earlier millisecond and the state, and lifts a clock one to the last millisecond" $ do
      let st = Uuid7State 2000 7
      uuid7Step True 1000 3 st `shouldBe` ((1000, 3), st)
      uuid7Step False 1000 3 st `shouldBe` ((2000, 8), Uuid7State 2000 8)
    it "draws fresh 32 random bits for every identifier" $ do
      us <- mapM (const (uuid7FromNanos 1704067200123456789)) [1 .. 50 :: Int]
      length (Set.fromList (map (T.takeEnd 8) us)) > 1 `shouldBe` True
    it "exports uuid7 unchanged from LangChain.Core.Utils.Uuid" $ do
      u <- UtilsUuid.uuid7
      T.length u `shouldBe` 36
      T.index u 14 `shouldBe` '7'
      v <- UtilsUuid.uuid7FromNanos 1704067200123456789
      T.take 15 v `shouldBe` "018cc251-f47b-7"
  describe "the record of a stream event" $ do
    it "round-trips a standard event's name, run name, identifier, parents, tags, metadata and data" $ do
      let d = emptyEventData {edInput = Just (EventJson (String "hello")), edOutput = Just (EventText "olleh")}
          ev =
            StandardEvent
              { seEvent = "on_chain_end"
              , seName = "reverse"
              , seRunId = "r2"
              , seParentIds = ["r0", "r1"]
              , seTags = ["t"]
              , seMetadata = Map.fromList [("a", String "b")]
              , seData = d
              }
      (seEvent ev, seName ev, seRunId ev, seParentIds ev, seTags ev) `shouldBe` ("on_chain_end", "reverse", "r2", ["r0", "r1"], ["t"])
      seMetadata ev `shouldBe` Map.fromList [("a", String "b")]
      seData ev `shouldBe` d
      streamEventJSON ev
        `shouldBe` object
          [ "event" .= ("on_chain_end" :: Text)
          , "name" .= ("reverse" :: Text)
          , "run_id" .= ("r2" :: Text)
          , "parent_ids" .= (["r0", "r1"] :: [Text])
          , "tags" .= (["t"] :: [Text])
          , "metadata" .= object ["a" .= ("b" :: Text)]
          , "data" .= object ["input" .= ("hello" :: Text), "output" .= ("olleh" :: Text)]
          ]
    it "keeps a JSON, text, message and message-chunk chunk apart" $ do
      let vs = [EventJson Null, EventText "x", EventMessage Null, EventMessageChunk Null]
      length [() | (a, i) <- zip vs [0 :: Int ..], (b, j) <- zip vs [0 ..], a == b, i /= j] `shouldBe` 0
    it "carries event1 {x: 1} with empty parents, tags and metadata" $ do
      let ev = CustomEvent "event1" "r" [] [] Map.empty (object ["x" .= (1 :: Int)])
      ceData ev `shouldBe` object ["x" .= (1 :: Int)]
      streamEventJSON ev
        `shouldBe` object
          [ "event" .= ("on_custom_event" :: Text)
          , "name" .= ("event1" :: Text)
          , "run_id" .= ("r" :: Text)
          , "parent_ids" .= ([] :: [Text])
          , "tags" .= ([] :: [Text])
          , "metadata" .= object []
          , "data" .= object ["x" .= (1 :: Int)]
          ]
    it "omits the input key of a chain start with no input and writes tool_call_id null on a tool error" $ do
      let start = StandardEvent "on_chain_start" "c" "r" [] [] Map.empty emptyEventData
          failing =
            StandardEvent
              "on_tool_error"
              "t"
              "r2"
              []
              []
              Map.empty
              emptyEventData {edError = Just (EventText "boom"), edToolCallId = ToolCallNull}
          dataOf ev = case streamEventJSON ev of
            Object o -> KeyMap.lookup "data" o
            _ -> Nothing
      dataOf start `shouldBe` Just (object [])
      dataOf failing `shouldBe` Just (object ["error" .= ("boom" :: Text), "tool_call_id" .= Null])
    it "encodes a message and a message chunk through their serialized form" $ do
      let m = object ["lc" .= (1 :: Int), "type" .= ("constructor" :: Text)]
          d = emptyEventData {edInput = Just (EventMessage m), edChunk = Just (EventMessageChunk m)}
      eventDataJSON d `shouldBe` object ["input" .= m, "chunk" .= m]
  describe "start events and the inputs they carry" $ do
    let meta name tags md =
          mkMeta (RunId "r") Nothing tags md name
        run ev = case handleEvent defaultEventFilter emptyEventStreamState ev of
          (st, Right [e]) -> (st, e)
          _ -> error "expected exactly one event"
        dataOf e = case e of
          StandardEvent {} -> seData e
          _ -> emptyEventData
        hello = humanText "hello"
    it "starts my_model on [[HumanMessage hello]] with tags and metadata" $ do
      let md = Map.fromList [("a", String "b")]
          (_, e) = run (evChatModelStart (meta (Just "my_model") ["my_model"] md) Null [[hello]])
      (seEvent e, seName e, seTags e, seMetadata e) `shouldBe` ("on_chat_model_start", "my_model", ["my_model"], md)
      edInput (dataOf e)
        `shouldBe` Just (EventJson (object ["messages" .= [[messageDump hello]]]))
    it "starts my_lambda with {question: hello}" $ do
      let q = object ["question" .= ("hello" :: Text)]
          (_, e) = run (evChainStart (meta (Just "my_lambda") [] Map.empty) Nothing Null q)
      (seEvent e, seName e) `shouldBe` ("on_chain_start", "my_lambda")
      edInput (dataOf e) `shouldBe` Just (EventJson q)
    it "starts a tool with {x: 5} and with {} when no structured inputs" $ do
      let x = object ["x" .= (5 :: Int)]
          (_, e1) = run (evToolStart (meta (Just "t") [] Map.empty) Null (Just x) Nothing)
          (_, e2) = run (evToolStart (meta (Just "t") [] Map.empty) Null Nothing Nothing)
      seEvent e1 `shouldBe` "on_tool_start"
      edInput (dataOf e1) `shouldBe` Just (EventJson x)
      edInput (dataOf e2) `shouldBe` Just (EventJson (object []))
    it "starts HardCodedRetriever with {query: hello}" $ do
      let (_, e) = run (EvRetrieverStart (meta (Just "HardCodedRetriever") [] Map.empty) Null "hello")
      (seEvent e, seName e) `shouldBe` ("on_retriever_start", "HardCodedRetriever")
      edInput (dataOf e) `shouldBe` Just (EventJson (object ["query" .= ("hello" :: Text)]))
    it "starts an LLM with {prompts: [...]}" $ do
      let (_, e) = run (evLlmStart (meta (Just "l") [] Map.empty) Null "hi")
      seEvent e `shouldBe` "on_llm_start"
      edInput (dataOf e) `shouldBe` Just (EventJson (object ["prompts" .= ["hi" :: Text]]))
    it "omits the chain input for the {input: ''} placeholder" $ do
      let (_, e) = run (evChainStart (meta (Just "c") [] Map.empty) Nothing Null (object ["input" .= ("" :: Text)]))
      edInput (dataOf e) `shouldBe` Nothing
    it "uses the chain run type for the event name" $ do
      let (_, e) = run (evChainStart (meta (Just "c") [] Map.empty) (Just "prompt") Null Null)
      seEvent e `shouldBe` "on_prompt_start"
    it "stores the run name, type, tags, metadata, parent and input for the later events" $ do
      let m = (meta (Just "t") ["g"] Map.empty) {eventParentRunId = Just (RunId "p")}
          (st, _) = run (evToolStart m Null (Just (object [])) (Just "call-1"))
      Map.lookup (RunId "r") (eventRuns st)
        `shouldBe` Just
          RunInfo
            { runInfoName = "t"
            , runInfoType = "tool"
            , runInfoTags = ["g"]
            , runInfoMetadata = Map.empty
            , runInfoInputs = InputValue (object [])
            , runInfoParentId = Just (RunId "p")
            , runInfoToolCallId = ToolCallId "call-1"
            }
    it "names from the serialized id MyModel and Unnamed when nothing exists" $ do
      let ser = object ["id" .= (["langchain", "llm", "MyModel"] :: [Text])]
          (_, e1) = run (evLlmStart (meta Nothing [] Map.empty) ser "p")
          (_, e2) = run (evLlmStart (meta Nothing [] Map.empty) Null "p")
          (_, e3) = run (evLlmStart (meta Nothing [] Map.empty) (object ["name" .= ("N" :: Text), "id" .= (["x"] :: [Text])]) "p")
      (seName e1, seName e2, seName e3) `shouldBe` ("MyModel", "Unnamed", "N")
  describe "stream events and the chunks they carry" $ do
    let md = Map.fromList [("a", String "b")]
        meta = mkMeta (RunId "r") Nothing ["my_model"] md (Just "my_model")
        step st ev = case handleEvent defaultEventFilter st ev of
          (st', Right es) -> (st', es)
          (_, Left err) -> error (show err)
        tokens ev0 toks =
          let (st0, _) = step emptyEventStreamState ev0
           in concat [snd (step st0 (evLlmNewToken meta t Nothing)) | t <- toks]
        chunkOf e = case e of
          StandardEvent {} -> edChunk (seData e)
          _ -> Nothing
        aiChunk :: Text -> EventValue
        aiChunk t = EventMessageChunk (messageChunkDump (aiChunkText t))
    it "emits three on_chat_model_stream events for hello, space, world!" $ do
      let es = tokens (evChatModelStart meta Null [[humanText "hi"]]) ["hello", " ", "world!"]
      map seEvent es `shouldBe` replicate 3 "on_chat_model_stream"
      map chunkOf es `shouldBe` map (Just . aiChunk) ["hello", " ", "world!"]
      map seTags es `shouldBe` replicate 3 ["my_model"]
      map seMetadata es `shouldBe` replicate 3 md
      map (edInput . seData) es `shouldBe` replicate 3 Nothing
    it "prefers the message chunk the callback supplies" $ do
      let (st0, _) = step emptyEventStreamState (evChatModelStart meta Null [[humanText "hi"]])
          c = aiChunkText "supplied"
          (_, es) = step st0 (evLlmNewToken meta "x" (Just c))
      map chunkOf es `shouldBe` [Just (EventMessageChunk (messageChunkDump c))]
    it "puts an LLM token in a text chunk" $ do
      let es = tokens (evLlmStart meta Null "p") ["foo"]
      map seEvent es `shouldBe` ["on_llm_stream"]
      map chunkOf es `shouldBe` [Just (EventText "foo")]
    it "emits nothing for a token of a tapped run" $ do
      let (st0, _) = step emptyEventStreamState (evLlmStart meta Null "p")
          st1 = st0 {eventTappedRuns = Set.singleton (RunId "r")}
      step st1 (evLlmNewToken meta "foo" Nothing) `shouldBe` (st1, [])
    it "refuses a token for an unknown run" $ do
      fmap (const ()) (snd (handleEvent defaultEventFilter emptyEventStreamState (evLlmNewToken meta "t" Nothing)))
        `shouldBe` Left (EventRunNotFound (RunId "r"))
    it "puts {x: 5} in the on_chain_stream chunk" $ do
      let x = object ["x" .= (5 :: Int)]
          ev =
            StandardEvent
              { seEvent = "on_chain_stream"
              , seName = "c"
              , seRunId = "r"
              , seParentIds = []
              , seTags = []
              , seMetadata = Map.empty
              , seData = emptyEventData {edChunk = Just (EventJson x)}
              }
      eventDataJSON (seData ev) `shouldBe` object ["chunk" .= x]
  describe "end events and the outputs they carry" $ do
    let meta name = mkMeta (RunId "r") Nothing [] Map.empty (Just name)
        step st ev = case handleEvent defaultEventFilter st ev of
          (st', Right es) -> (st', es)
          (_, Left err) -> error (show err)
        startEnd start end =
          let (st0, _) = step emptyEventStreamState start
           in step st0 end
        dataOf e = case e of
          StandardEvent {} -> seData e
          _ -> emptyEventData
        msg = aiText
        hello = humanText "hello"
        response gens raw = LlmResponse gens Nothing raw
        query = object ["query" .= ("hello" :: Text)]
    it "ends my_model with input messages and output hello world!" $ do
      let resp = response [[], [msg "hello world!", msg "other"]] Null
          (st, es) = startEnd (evChatModelStart (meta "my_model") Null [[hello]]) (EvLlmEnd (meta "my_model") resp)
      map seEvent es `shouldBe` ["on_chat_model_end"]
      map (edOutput . dataOf) es `shouldBe` [Just (EventMessage (messageDump (msg "hello world!")))]
      map (edInput . dataOf) es `shouldBe` [Just (EventJson (object ["messages" .= [[messageDump hello]]]))]
      Map.member (RunId "r") (eventRuns st) `shouldBe` False
    it "ends a chat model with no generation with the output {}" $ do
      let (_, es) = startEnd (evChatModelStart (meta "m") Null [[hello]]) (EvLlmEnd (meta "m") (response [[]] Null))
      map (edOutput . dataOf) es `shouldBe` [Just (EventMessage (object []))]
    it "ends an LLM with the generations object and null llm_output" $ do
      let raw =
            object
              [ "generations"
                  .= [[object ["text" .= ("foo" :: Text), "generation_info" .= Null, "type" .= ("Generation" :: Text)]]]
              , "llm_output" .= Null
              ]
          (_, es) = startEnd (evLlmStart (meta "l") Null "p") (EvLlmEnd (meta "l") (response [[msg "foo"]] raw))
      map seEvent es `shouldBe` ["on_llm_end"]
      map (edOutput . dataOf) es `shouldBe` [Just (EventJson raw)]
    it "ends HardCodedRetriever with input {query: hello} and two documents" $ do
      let docs = [object ["page_content" .= ("a" :: Text)], object ["page_content" .= ("b" :: Text)]]
          (_, es) = startEnd (EvRetrieverStart (meta "HardCodedRetriever") Null "hello") (EvRetrieverEnd (meta "HardCodedRetriever") docs)
      map seEvent es `shouldBe` ["on_retriever_end"]
      map (edInput . dataOf) es `shouldBe` [Just (EventJson query)]
      map (edOutput . dataOf) es `shouldBe` [Just (EventJson (toJSON docs))]
    it "ends a chain with its output object as is" $ do
      let out = object ["x" .= (1 :: Int)]
          (_, es) = startEnd (evChainStart (meta "c") Nothing Null Null) (EvChainEnd (meta "c") out)
      map (edOutput . dataOf) es `shouldBe` [Just (EventJson out)]
    it "ends a tool with its output and recorded inputs" $ do
      let x = object ["x" .= (5 :: Int)]
          (_, es) = startEnd (evToolStart (meta "t") Null (Just x) Nothing) (EvToolEnd (meta "t") (String "10"))
      map seEvent es `shouldBe` ["on_tool_end"]
      map (edInput . dataOf) es `shouldBe` [Just (EventJson x)]
      map (edOutput . dataOf) es `shouldBe` [Just (EventJson (String "10"))]
    it "refuses a later event for a run that has ended" $ do
      let (st, _) = startEnd (evChainStart (meta "c") Nothing Null Null) (EvChainEnd (meta "c") Null)
      fmap (const ()) (snd (handleEvent defaultEventFilter st (EvChainEnd (meta "c") Null)))
        `shouldBe` Left (EventRunNotFound (RunId "r"))
  describe "tool errors" $ do
    let meta = mkMeta (RunId "r") Nothing [] Map.empty (Just "failing_tool")
        x42 = object ["x" .= (42 :: Int)]
        run start err =
          let (st0, _) = case handleEvent defaultEventFilter emptyEventStreamState start of
                (s, Right es) -> (s, es)
                (_, Left e) -> error (show e)
           in handleEvent defaultEventFilter st0 err
        dataOf e = case e of
          StandardEvent {} -> seData e
          _ -> emptyEventData
        ok (st, r) = either (error . show) (\es -> (st, es)) r
    it "reports failing_tool with Tool execution failed, {x: 42} and test-tool-call-id-123, then raises" $ do
      let (st, es) = ok (run (evToolStart meta Null (Just x42) (Just "test-tool-call-id-123")) (evToolError meta "Tool execution failed" Nothing))
      map seEvent es `shouldBe` ["on_tool_error"]
      map seName es `shouldBe` ["failing_tool"]
      map (edError . dataOf) es `shouldBe` [Just (EventText "Tool execution failed")]
      map (edInput . dataOf) es `shouldBe` [Just (EventJson x42)]
      map (edToolCallId . dataOf) es `shouldBe` [ToolCallId "test-tool-call-id-123"]
      Map.member (RunId "r") (eventRuns st) `shouldBe` False
    it "prefers the identifier of the error event" $ do
      let (_, es) = ok (run (evToolStart meta Null (Just x42) (Just "start-id")) (evToolError meta "e" (Just "err-id")))
      map (edToolCallId . dataOf) es `shouldBe` [ToolCallId "err-id"]
    it "writes a null tool_call_id for failing_tool_no_id" $ do
      let (_, es) = ok (run (evToolStart meta Null (Just x42) Nothing) (evToolError meta "e" Nothing))
      map (edToolCallId . dataOf) es `shouldBe` [ToolCallNull]
      fmap (KeyMap.lookup "tool_call_id" . (\d -> case eventDataJSON d of Object o -> o; _ -> KeyMap.empty) . dataOf) es
        `shouldBe` [Just Null]
    it "raises an internal error for an error event whose run is not a live tool run" $ do
      let (_, r) = run (evChainStart meta Nothing Null Null) (evToolError meta "e" Nothing)
      fmap (const ()) r `shouldBe` Left (UnexpectedEventRunType (RunId "r") "chain")
    it "refuses an end or an error for a tool that never started" $ do
      let f ev = fmap (const ()) (snd (handleEvent defaultEventFilter emptyEventStreamState ev))
      f (evToolError meta "e" Nothing) `shouldBe` Left (EventRunNotFound (RunId "r"))
      f (EvToolEnd meta Null) `shouldBe` Left (EventRunNotFound (RunId "r"))
  describe "custom events" $ do
    let rid :: Text -> RunId
        rid = RunId
        metaOf r parent name = mkMeta (rid r) (rid <$> parent) [] Map.empty (Just name)
        chainStart r parent name =
          evChainStart (metaOf r parent name) Nothing Null (object ["x" .= (1 :: Int)])
        feed flt evs = do
          h <- newEventStreamHandler flt
          mapM_ (handlerOn (eventStreamCallbacks h)) evs
          eventStreamClose h
          let readAll s = do
                r <- streamNext s
                case r of
                  Nothing -> pure []
                  Just e -> (e :) <$> readAll s
          readAll (eventStreamEvents h)
        customOf e = case e of
          CustomEvent {} -> Just (ceName e, ceData e, ceRunId e, ceParentIds e)
          _ -> Nothing
        x1 = object ["x" .= (1 :: Int)]
        seEventName e = case e of
          CustomEvent {} -> "on_custom_event" :: Text
          StandardEvent {} -> seEvent e
    it "carries event1 {x: 1} with empty parents, tags and metadata" $ do
      evs <- feed defaultEventFilter [chainStart "foo" Nothing "foo", EvCustom (metaOf "foo" Nothing "foo") "event1" x1]
      [(ceTags e, ceMetadata e) | e@CustomEvent {} <- evs] `shouldBe` [([], Map.empty)]
      map customOf evs `shouldBe` [Nothing, Just ("event1", x1, "foo", [])]
    it "delivers event1 then event2 of foo in order" $ do
      evs <-
        feed
          defaultEventFilter
          [ chainStart "foo" Nothing "foo"
          , EvCustom (metaOf "foo" Nothing "foo") "event1" x1
          , EvCustom (metaOf "foo" Nothing "foo") "event2" (String "foo")
          , EvChainEnd (metaOf "foo" Nothing "foo") Null
          ]
      map seEventName evs `shouldBe` ["on_chain_start", "on_custom_event", "on_custom_event", "on_chain_end"]
      [(n, d) | Just (n, d, _, _) <- map customOf evs]
        `shouldBe` [("event1", x1), ("event2", String "foo")]
    it "gives event1 of foo the parent [bar]" $ do
      evs <-
        feed
          defaultEventFilter
          [ chainStart "bar" Nothing "bar"
          , chainStart "foo" (Just "bar") "foo"
          , EvCustom (metaOf "foo" (Just "bar") "foo") "event1" x1
          ]
      [(r, p) | Just (_, _, r, p) <- map customOf evs] `shouldBe` [("foo", ["bar"])]
    it "gives a root custom event empty parents" $ do
      evs <- feed defaultEventFilter [EvCustom (metaOf "root" Nothing "root") "event1" x1]
      [p | Just (_, _, _, p) <- map customOf evs] `shouldBe` [[]]
    it "gives a custom event dispatched in a tool that tool's parents" $ do
      evs <-
        feed
          defaultEventFilter
          [ chainStart "bar" Nothing "bar"
          , evToolStart (metaOf "t" (Just "bar") "t") Null Nothing Nothing
          , EvCustom (metaOf "t" (Just "bar") "t") "event1" x1
          ]
      [(r, p) | Just (_, _, r, p) <- map customOf evs] `shouldBe` [("t", ["bar"])]
    it "matches the custom event event1 in the type filter through the handler" $ do
      let f = defaultEventFilter {efIncludeTypes = Just ["event1"]}
      evs <-
        feed
          f
          [ chainStart "foo" Nothing "foo"
          , EvCustom (metaOf "foo" Nothing "foo") "event1" x1
          ]
      map seEventName evs `shouldBe` ["on_custom_event"]
    it "applies the include and exclude filters of task 3.3 through the handler" $ do
      let tagged t r parent = evChainStart (mkMeta (rid r) (rid <$> parent) t Map.empty (Just r)) Nothing Null x1
          script =
            [ tagged [] "seq" Nothing
            , tagged [] "1" (Just "seq")
            , tagged ["my_tag"] "2" (Just "seq")
            , tagged ["my_tag"] "3" (Just "seq")
            ]
      byName <- feed defaultEventFilter {efIncludeNames = Just ["1"]} script
      map seName byName `shouldBe` ["1"]
      byTag <- feed defaultEventFilter {efIncludeTags = Just ["my_tag"], efExcludeNames = Just ["2"]} script
      map seName byTag `shouldBe` ["3"]
  describe "the name and the parent identifiers of a run" $ do
    let rid :: Int -> RunId
        rid n = RunId ("00000000-0000-0000-0000-00000000000" <> T.pack (show n))
        startOf n parent =
          evChainStart
            (mkMeta (rid n) (rid <$> parent) [] Map.empty (Just "c"))
            Nothing
            Null
            (object ["x" .= (1 :: Int)])
        readAll s = do
          r <- streamNext s
          case r of
            Nothing -> pure []
            Just e -> (e :) <$> readAll s
    it "reports parents 7 and 8 for run 9" $ do
      h <- newEventStreamHandler defaultEventFilter
      let on = handlerOn (eventStreamCallbacks h)
      on (startOf 7 Nothing)
      on (startOf 8 (Just 7))
      on (startOf 9 (Just 8))
      eventStreamClose h
      evs <- readAll (eventStreamEvents h)
      map seParentIds evs
        `shouldBe` [[], [unRunId (rid 7)], [unRunId (rid 7), unRunId (rid 8)]]
    it "keeps only the root start when parent and child share run 7" $ do
      h <- newEventStreamHandler defaultEventFilter
      let on = handlerOn (eventStreamCallbacks h)
      on (startOf 7 Nothing)
      r <- try (on (startOf 7 (Just 7)))
      r `shouldBe` Left (RepeatedParentId (rid 7))
      eventStreamClose h
      evs <- readAll (eventStreamEvents h)
      map seEvent evs `shouldBe` ["on_chain_start"]
    it "never raises the repeated-identifier error to the caller of a callback manager" $ do
      h <- newEventStreamHandler defaultEventFilter
      logged <- newIORef []
      let manager =
            emptyManager
              { managerHandlers = [eventStreamCallbacks h]
              , managerLog = \t -> atomicModifyIORef' logged (\xs -> (xs ++ [t], ()))
              }
          options = defaultStartOptions {startRunId = Just (rid 7), startRunName = Just "c"}
      _ <- onChainStart manager options Null (object [])
      _ <- onChainStart manager {managerParentRunId = Just (rid 7)} options Null (object [])
      eventStreamClose h
      evs <- readAll (eventStreamEvents h)
      map seEvent evs `shouldBe` ["on_chain_start"]
      fmap length (readIORef logged) `shouldReturn` 1
    it "recomputes a late child's parents from a table that survives the parent's end" $ do
      h <- newEventStreamHandler defaultEventFilter
      let on = handlerOn (eventStreamCallbacks h)
      on (startOf 7 Nothing)
      on (EvChainEnd (mkMeta (rid 7) Nothing [] Map.empty Nothing) Null)
      on (startOf 8 (Just 7))
      eventStreamClose h
      evs <- readAll (eventStreamEvents h)
      map seParentIds evs `shouldBe` [[], [], [unRunId (rid 7)]]
  describe "filters by name, type and tag" $ do
    let run n = (n, "chain" :: Text, ["my_tag" | n `elem` ["2", "3"]] :: [Text])
        kept f = [n | n <- ["seq", "1", "2", "3"], let (nm, ty, tg) = run n, includeEvent f nm ty tg]
    it "keeps only run 1 for include_names [1]" $
      kept defaultEventFilter {efIncludeNames = Just ["1"]} `shouldBe` ["1"]
    it "keeps only run 3 for include_tags [my_tag] and exclude_names [2]" $
      kept defaultEventFilter {efIncludeTags = Just ["my_tag"], efExcludeNames = Just ["2"]}
        `shouldBe` ["3"]
    it "matches the custom event event1 in the type filter and not the chain start" $ do
      let f = defaultEventFilter {efIncludeTypes = Just ["event1"]}
      includeEvent f "foo" "event1" [] `shouldBe` True
      includeEvent f "foo" "chain" [] `shouldBe` False
    it "includes nobody for an empty include list" $
      includeEvent defaultEventFilter {efIncludeNames = Just []} "a" "chain" [] `shouldBe` False
    it "never includes the root in a run-log entry" $ do
      includeRun defaultEventFilter True "a" "chain" [] `shouldBe` False
      includeRun defaultEventFilter False "a" "chain" [] `shouldBe` True
  describe "the order of nested events" $ do
    let rid :: Text -> RunId
        rid = RunId
        meta r parent name = mkMeta (rid r) (rid <$> parent) [] Map.empty (Just name)
        start r parent name = evChainStart (meta r parent name) Nothing Null (String "in")
        end r parent name = EvChainEnd (meta r parent name) (String "out")
        readAll s = do
          r <- streamNext s
          case r of
            Nothing -> pure []
            Just e -> (e :) <$> readAll s
        -- Run a script of callback events and output chunks, then read every
        -- event. The chunks of one run go through one tap of that run, read one
        -- chunk at a time.
        script steps = do
          h <- newEventStreamHandler defaultEventFilter
          taps <- newIORef Map.empty
          forM_ steps $ \step -> case step of
            Left ev -> handlerOn (eventStreamCallbacks h) ev
            Right (r, chunk) -> do
              known <- readIORef taps
              (box, tapped) <- case Map.lookup r known of
                Just t -> pure t
                Nothing -> do
                  box <- newIORef []
                  let source = Stream . atomicModifyIORef' box $ \xs -> case xs of
                        [] -> ([], Nothing)
                        (y : ys) -> (ys, Just y)
                  tapped <- eventStreamTap h (rid r) source
                  atomicModifyIORef' taps (\m -> (Map.insert r (box, tapped) m, ()))
                  pure (box, tapped)
              atomicModifyIORef' box (\xs -> (xs ++ [chunk], ()))
              _ <- streamNext tapped
              pure ()
          eventStreamClose h
          readAll (eventStreamEvents h)
        label e = case e of
          StandardEvent {} -> (seEvent e, seName e)
          CustomEvent {} -> ("on_custom_event", ceName e)
        sequenceSteps =
          [ Left (start "s" Nothing "seq")
          , Left (start "f" (Just "s") "foo")
          , Right ("f", String "foo")
          , Left (end "f" (Just "s") "foo")
          , Left (start "b" (Just "s") "bar")
          , Right ("b", String "bar")
          , Right ("s", String "bar")
          , Left (end "b" (Just "s") "bar")
          , Left (end "s" Nothing "seq")
          ]
    it "reads the nine events of foo then bar in order" $ do
      evs <- script sequenceSteps
      map label evs
        `shouldBe` [ ("on_chain_start", "seq")
                   , ("on_chain_start", "foo")
                   , ("on_chain_stream", "foo")
                   , ("on_chain_end", "foo")
                   , ("on_chain_start", "bar")
                   , ("on_chain_stream", "bar")
                   , ("on_chain_stream", "seq")
                   , ("on_chain_end", "bar")
                   , ("on_chain_end", "seq")
                   ]
    it "keeps every child event after the parent start and before the parent end" $ do
      evs <-
        script
          [ Left (start "p" Nothing "parent")
          , Left (start "a" (Just "p") "a")
          , Left (end "a" (Just "p") "a")
          , Left (start "c" (Just "p") "c")
          , Left (end "c" (Just "p") "c")
          , Left (end "p" Nothing "parent")
          ]
      map label evs
        `shouldBe` [ ("on_chain_start", "parent")
                   , ("on_chain_start", "a")
                   , ("on_chain_end", "a")
                   , ("on_chain_start", "c")
                   , ("on_chain_end", "c")
                   , ("on_chain_end", "parent")
                   ]
    it "lets a parent stream event precede the end of the child that produced the chunk" $ do
      evs <- script sequenceSteps
      let names = map label evs
          idx x = length (takeWhile (/= x) names)
      (idx ("on_chain_stream", "seq") < idx ("on_chain_end", "bar")) `shouldBe` True
    it "puts a custom event between the start and the end of the run that dispatches it" $ do
      evs <-
        script
          [ Left (start "f" Nothing "foo")
          , Left (EvCustom (meta "f" Nothing "foo") "event1" (String "x"))
          , Left (end "f" Nothing "foo")
          ]
      map label evs
        `shouldBe` [("on_chain_start", "foo"), ("on_custom_event", "event1"), ("on_chain_end", "foo")]
  describe "the event stream driver" $ do
    let rid :: Int -> RunId
        rid n = RunId ("00000000-0000-0000-0000-00000000000" <> T.pack (show n))
        fire cfg ev = forM_ (handlersOf cfg) (\h -> handlerOn h ev)
        readAll s = do
          r <- streamNext s
          case r of
            Nothing -> pure []
            Just e -> (e :) <$> readAll s
        opts = EventStreamOptions defaultEventFilter
    it "puts hello in the first chat model start even when the handler had no input" $ do
      let meta = mkMeta (rid 1) Nothing [] Map.empty (Just "my_model")
          call cfg = do
            done <- newIORef False
            pure . Stream $ do
              d <- readIORef done
              if d
                then fire cfg (EvChainEnd meta Null) >> pure Nothing
                else do
                  atomicModifyIORef' done (const (True, ()))
                  fire cfg (evChainStart meta Nothing Null (object ["input" .= ("" :: Text)]))
                  pure (Just (String "x"))
      s <- streamEvents opts (String "hello") call defaultRunnableConfig {rcRunId = Just (rid 1)}
      evs <- readAll s
      fmap (edInput . seData) (take 1 evs) `shouldBe` [Just (EventJson (String "hello"))]
      map seEvent (take 1 evs) `shouldBe` ["on_chain_start"]
    it "keeps input on the ends of 8 and 9 and drops it from the end of 7" $ do
      let meta n p = mkMeta (rid n) (rid <$> p) [] Map.empty (Just "c")
          inp = object ["x" .= (1 :: Int)]
          call cfg = do
            done <- newIORef False
            pure . Stream $ do
              d <- readIORef done
              if d
                then do
                  fire cfg (EvChainEnd (meta 9 (Just 8)) Null)
                  fire cfg (EvChainEnd (meta 8 (Just 7)) Null)
                  fire cfg (EvChainEnd (meta 7 Nothing) Null)
                  pure Nothing
                else do
                  atomicModifyIORef' done (const (True, ()))
                  fire cfg (evChainStart (meta 7 Nothing) Nothing Null inp)
                  fire cfg (evChainStart (meta 8 (Just 7)) Nothing Null inp)
                  fire cfg (evChainStart (meta 9 (Just 8)) Nothing Null inp)
                  pure (Just (String "x"))
      s <- streamEvents opts inp call defaultRunnableConfig {rcRunId = Just (rid 7)}
      evs <- readAll s
      [ (seRunId e, edInput (seData e))
        | e <- evs
        , seEvent e == "on_chain_end"
        ]
        `shouldBe` [ (unRunId (rid 9), Just (EventJson inp))
                   , (unRunId (rid 8), Just (EventJson inp))
                   , (unRunId (rid 7), Nothing)
                   ]
    it "emits one on_chain_stream event for each of the root's chunks" $ do
      let meta = mkMeta (rid 1) Nothing [] Map.empty (Just "abc")
          call cfg = do
            n <- newIORef (0 :: Int)
            pure . Stream $ do
              i <- atomicModifyIORef' n (\k -> (k + 1, k))
              case i of
                0 -> fire cfg (evChainStart meta Nothing Null (String "in")) >> pure (Just (String "a"))
                1 -> pure (Just (String "b"))
                2 -> pure (Just (String "c"))
                _ -> fire cfg (EvChainEnd meta (String "abc")) >> pure Nothing
      s <- streamEvents opts (String "in") call defaultRunnableConfig {rcRunId = Just (rid 1)}
      evs <- readAll s
      [(seEvent e, edChunk (seData e)) | e <- evs]
        `shouldBe` [ ("on_chain_start", Nothing)
                   , ("on_chain_stream", Just (EventJson (String "a")))
                   , ("on_chain_stream", Just (EventJson (String "b")))
                   , ("on_chain_stream", Just (EventJson (String "c")))
                   , ("on_chain_end", Nothing)
                   ]
    it "yields the events before ERR and raises ERR on the next read" $ do
      let meta n = mkMeta (rid n) Nothing [] Map.empty (Just "step")
          call cfg = do
            n <- newIORef (0 :: Int)
            pure . Stream $ do
              i <- readIORef n
              writeIORef n (i + 1)
              case i of
                0 -> do
                  fire cfg (evChainStart (meta 1) Nothing Null (String "in"))
                  pure (Just (String "one"))
                _ -> throwIO (ErrorCall "ERR")
      s <- streamEvents opts (String "in") call defaultRunnableConfig {rcRunId = Just (rid 1)}
      first <- streamNext s
      fmap seEvent first `shouldBe` Just "on_chain_start"
      second <- streamNext s
      fmap seEvent second `shouldBe` Just "on_chain_stream"
      r <- try (streamNext s)
      r `shouldBe` Left (ErrorCall "ERR")
  describe "the run log entry and the run state" $ do
    let t0 = UTCTime (fromGregorian 2023 1 1) 0
        mkRun rid name typ tags =
          LogRun
            { lrId = rid, lrName = name, lrType = typ, lrTags = tags, lrMetadata = Map.empty
            , lrStartTime = t0, lrEndTime = Nothing, lrOutputs = Nothing }
        patchesOf h = concatMap rlpOps <$> logStreamDrain h
        newHandler = newLogStreamHandler (defaultLogStreamOptions defaultEventFilter)
    it "formats a UTC start time as 2023-01-01T00:00:00.000+00:00" $
      formatLogTime t0 `shouldBe` "2023-01-01T00:00:00.000+00:00"
    it "replaces the document with the empty list_producer state" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "list_producer" "chain" [])
      ops <- patchesOf h
      ops
        `shouldBe` [ LogOperation PatchReplace "" . Just $
                       object
                         [ "id" .= ("root" :: Text), "name" .= ("list_producer" :: Text)
                         , "type" .= ("chain" :: Text), "streamed_output" .= ([] :: [Value])
                         , "final_output" .= Null, "logs" .= object [] ]
                   ]
    it "adds the ChatPromptTemplate prompt entry with seq:step:1" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "RunnableSequence" "chain" [])
      _ <- logStreamDrain h
      onRunCreate h (mkRun "p" "ChatPromptTemplate" "prompt" ["seq:step:1"])
      ops <- patchesOf h
      ops
        `shouldBe` [ LogOperation PatchAdd "/logs/ChatPromptTemplate" . Just $
                       object
                         [ "id" .= ("p" :: Text), "name" .= ("ChatPromptTemplate" :: Text)
                         , "type" .= ("prompt" :: Text), "tags" .= (["seq:step:1"] :: [Text])
                         , "metadata" .= object [], "start_time" .= ("2023-01-01T00:00:00.000+00:00" :: Text)
                         , "streamed_output" .= ([] :: [Value]), "streamed_output_str" .= ([] :: [Value])
                         , "final_output" .= Null, "end_time" .= Null ]
                   ]
    it "keys three FakeListLLM runs FakeListLLM, :2 and :3" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "seq" "chain" [])
      _ <- logStreamDrain h
      forM_ ["a", "b", "c"] $ \i -> onRunCreate h (mkRun i "FakeListLLM" "llm" [])
      ops <- patchesOf h
      map loPath ops
        `shouldBe` ["/logs/FakeListLLM", "/logs/FakeListLLM:2", "/logs/FakeListLLM:3"]
    it "never puts the root run among the entries and counts only kept runs" $ do
      h <-
        newLogStreamHandler
          (defaultLogStreamOptions defaultEventFilter {efIncludeNames = Just ["keep"]})
      onRunCreate h (mkRun "root" "keep" "chain" [])
      onRunCreate h (mkRun "a" "skip" "llm" [])
      onRunCreate h (mkRun "b" "keep" "llm" [])
      ops <- patchesOf h
      map loPath ops `shouldBe` ["", "/logs/keep"]
    it "adds the end of a run, a token and ignores an unkept run" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "seq" "chain" [])
      onRunCreate h (mkRun "l" "FakeListLLM" "llm" [])
      _ <- logStreamDrain h
      onLlmNewToken h (mkRun "l" "FakeListLLM" "llm" []) "foo" Nothing
      onRunUpdate h (mkRun "l" "FakeListLLM" "llm" []) {lrEndTime = Just t0, lrOutputs = Just (String "x")}
      onRunUpdate h (mkRun "zz" "other" "llm" [])
      ops <- patchesOf h
      ops
        `shouldBe` [ LogOperation PatchAdd "/logs/FakeListLLM/streamed_output_str/-" (Just (String "foo"))
                   , LogOperation PatchAdd "/logs/FakeListLLM/streamed_output/-" (Just (String "foo"))
                   , LogOperation PatchAdd "/logs/FakeListLLM/final_output" (Just (String "x"))
                   , LogOperation PatchAdd "/logs/FakeListLLM/end_time" (Just (String "2023-01-01T00:00:00.000+00:00"))
                   ]
  describe "the JSON patch operations of the run log" $ do
    let t0 = UTCTime (fromGregorian 2023 1 1) 0
        mkRun rid name typ =
          LogRun
            { lrId = rid, lrName = name, lrType = typ, lrTags = [], lrMetadata = Map.empty
            , lrStartTime = t0, lrEndTime = Nothing, lrOutputs = Nothing }
        patchesOf h = concatMap rlpOps <$> logStreamDrain h
        newHandler = newLogStreamHandler (defaultLogStreamOptions defaultEventFilter)
        timeText = String "2023-01-01T00:00:00.000+00:00"
    it "adds final_output and end_time for ChatPromptTemplate" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "seq" "chain")
      onRunCreate h (mkRun "p" "ChatPromptTemplate" "prompt")
      _ <- logStreamDrain h
      let pv = object ["messages" .= ([] :: [Value])]
      onRunUpdate h (mkRun "p" "ChatPromptTemplate" "prompt") {lrEndTime = Just t0, lrOutputs = Just (object ["output" .= pv])}
      ops <- patchesOf h
      ops
        `shouldBe` [ LogOperation PatchAdd "/logs/ChatPromptTemplate/final_output" (Just pv)
                   , LogOperation PatchAdd "/logs/ChatPromptTemplate/end_time" (Just timeText)
                   ]
    it "adds token foo to streamed_output_str and streamed_output, and a message chunk to the second list" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "seq" "chain")
      onRunCreate h (mkRun "l" "FakeListLLM" "llm")
      onRunCreate h (mkRun "c" "Chat" "llm")
      _ <- logStreamDrain h
      let chunk = object ["content" .= ("foo" :: Text)]
      onLlmNewToken h (mkRun "l" "FakeListLLM" "llm") "foo" Nothing
      onLlmNewToken h (mkRun "c" "Chat" "llm") "foo" (Just chunk)
      ops <- patchesOf h
      ops
        `shouldBe` [ LogOperation PatchAdd "/logs/FakeListLLM/streamed_output_str/-" (Just (String "foo"))
                   , LogOperation PatchAdd "/logs/FakeListLLM/streamed_output/-" (Just (String "foo"))
                   , LogOperation PatchAdd "/logs/Chat/streamed_output_str/-" (Just (String "foo"))
                   , LogOperation PatchAdd "/logs/Chat/streamed_output/-" (Just chunk)
                   ]
    it "ends the log after the root run ends" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "seq" "chain")
      onRunUpdate h (mkRun "root" "seq" "chain") {lrEndTime = Just t0, lrOutputs = Just (String "x")}
      a <- streamNext (logStreamPatches h)
      fmap (map loPath . rlpOps) a `shouldBe` Just [""]
      b <- streamNext (logStreamPatches h)
      b `shouldBe` Nothing
      c <- streamNext (logStreamPatches h)
      c `shouldBe` Nothing
    it "adds the sub-run output chunk at /logs/<key>/streamed_output/-" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "seq" "chain")
      onRunCreate h (mkRun "s" "sub" "chain")
      _ <- logStreamDrain h
      tapped <- streamOfList [String "a", String "b"] >>= logStreamTap h (RunId "s")
      sequence [streamNext tapped, streamNext tapped, streamNext tapped]
        `shouldReturn` [Just (String "a"), Just (String "b"), Nothing]
      ops <- patchesOf h
      ops
        `shouldBe` [ LogOperation PatchAdd "/logs/sub/streamed_output/-" (Just (String "a"))
                   , LogOperation PatchAdd "/logs/sub/streamed_output/-" (Just (String "b"))
                   ]
    it "produces no log tap patch for the root or an unknown run" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "seq" "chain")
      _ <- logStreamDrain h
      rootTap <- streamOfList [String "a"] >>= logStreamTap h (RunId "root")
      otherTap <- streamOfList [String "b"] >>= logStreamTap h (RunId "nobody")
      streamNext rootTap `shouldReturn` Just (String "a")
      streamNext otherTap `shouldReturn` Just (String "b")
      ops <- patchesOf h
      ops `shouldBe` []
    it "stops the tap on a closed queue" $ do
      h <- newHandler
      onRunCreate h (mkRun "root" "seq" "chain")
      onRunCreate h (mkRun "s" "sub" "chain")
      logStreamClose h
      tapped <- streamOfList [String "a"] >>= logStreamTap h (RunId "s")
      streamNext tapped `shouldReturn` Nothing
  describe "rebuilding the run log and its state" $ do
    let alist xs = object ["alist" .= (xs :: [Text])]
    it "adds /final_output/alist/1 for the growing list" $ do
      let doc = object ["final_output" .= alist ["0"]]
      applyOperation doc (LogOperation PatchAdd "/final_output/alist/1" (Just (String "1")))
        `shouldBe` Right (object ["final_output" .= alist ["0", "1"]])
    it "appends with - and replaces the root from the empty document" $ do
      applyPatch Null [LogOperation PatchReplace "" (Just (object []))]
        `shouldBe` Right (object [])
      applyPatch (alist ["0"]) [LogOperation PatchAdd "/alist/-" (Just (String "1"))]
        `shouldBe` Right (alist ["0", "1"])
    it "returns Left for add /logs/missing/final_output and leaves the state unchanged" $ do
      let doc = object ["logs" .= object []]
      applyOperation doc (LogOperation PatchAdd "/logs/missing/final_output" (Just Null))
        `shouldBe` Left (PatchParentMissing "/logs/missing/final_output")
      doc `shouldBe` object ["logs" .= object []]
    it "refuses a missing target, an out-of-range index and a bad path" $ do
      applyOperation (object []) (LogOperation PatchRemove "/a" Nothing)
        `shouldBe` Left (PatchPathMissing "/a")
      applyOperation (alist []) (LogOperation PatchAdd "/alist/x/y" (Just Null))
        `shouldBe` Left (PatchParentMissing "/alist/x/y")
      applyOperation (object ["l" .= ([] :: [Int])]) (LogOperation PatchAdd "/l/3" (Just Null))
        `shouldBe` Left (PatchIndexOutOfRange "/l/3")
      applyOperation Null (LogOperation PatchAdd "a" (Just Null))
        `shouldBe` Left (PatchInvalidPath "a")
    let one o = RunLogPatch [o]
        chunk xs = object ["alist" .= (xs :: [Text])]
        initial =
          one (LogOperation PatchReplace "" (Just (object
            [ "final_output" .= Null, "logs" .= object [], "name" .= ("list_producer" :: Text)
            , "streamed_output" .= ([] :: [Value]), "type" .= ("chain" :: Text) ])))
        chunkPatch t =
          RunLogPatch
            [ LogOperation PatchAdd "/streamed_output/-" (Just (chunk [t]))
            , if t == "0"
                then LogOperation PatchReplace "/final_output" (Just (chunk ["0"]))
                else LogOperation PatchAdd ("/final_output/alist/" <> t) (Just (String t))
            ]
    it "rebuilds the list_producer state from five patches" $ do
      let patches = initial : map chunkPatch ["0", "1", "2", "3"]
          rebuilt = foldl (\acc p -> acc >>= (`combineLog` p)) (Right (RunLog [] Null)) patches
      length patches `shouldBe` 5
      fmap rlState rebuilt
        `shouldBe` Right
          ( object
              [ "final_output" .= chunk ["0", "1", "2", "3"]
              , "logs" .= object []
              , "name" .= ("list_producer" :: Text)
              , "streamed_output" .= map (chunk . (: [])) ["0", "1", "2", "3"]
              , "type" .= ("chain" :: Text)
              ]
          )
      fmap (length . rlOps) rebuilt `shouldBe` Right 9
    it "updates a log with add /final_output/alist/1" $ do
      let base = RunLog [LogOperation PatchReplace "" (Just (object ["final_output" .= chunk ["0"]]))]
                   (object ["final_output" .= chunk ["0"]])
          new = LogOperation PatchAdd "/final_output/alist/1" (Just (String "1"))
      combineLog base (one new)
        `shouldBe` Right (RunLog (rlOps base ++ [new]) (object ["final_output" .= chunk ["0", "1"]]))
    it "returns Left from combineLog for a patch that does not fit" $
      combineLog (RunLog [] (object ["logs" .= object []]))
        (one (LogOperation PatchAdd "/logs/missing/final_output" (Just Null)))
        `shouldBe` Left (PatchParentMissing "/logs/missing/final_output")
    it "starts combinePatches from the empty document" $
      combinePatches (one (LogOperation PatchReplace "" (Just (object []))))
        (one (LogOperation PatchAdd "/a" (Just (Number 1))))
        `shouldBe` Right (RunLog
          [ LogOperation PatchReplace "" (Just (object []))
          , LogOperation PatchAdd "/a" (Just (Number 1)) ]
          (object ["a" .= (1 :: Int)]))
    it "compares two logs by state and ops and two patches by ops" $ do
      one (LogOperation PatchRemove "/a" Nothing) `shouldBe` one (LogOperation PatchRemove "/a" Nothing)
      RunLog [] Null `shouldBe` RunLog [] Null
      (RunLog [] Null == RunLog [] (object [])) `shouldBe` False
    it "produces one add /alist/1 from the growing list diff" $
      diffValues (Just (alist ["0"])) (alist ["0", "1"])
        `shouldBe` [LogOperation PatchAdd "/alist/1" (Just (String "1"))]
    it "produces no operation for an equal pair" $
      diffValues (Just (alist ["0"])) (alist ["0"]) `shouldBe` []
    it "produces one replace at the empty path for an absent left side" $
      diffValues Nothing (alist ["0"])
        `shouldBe` [LogOperation PatchReplace "" (Just (alist ["0"]))]
    it "diffs object keys and scalars" $
      diffValues (Just (object ["a" .= (1 :: Int), "b" .= (2 :: Int)])) (object ["a" .= (3 :: Int), "c" .= (4 :: Int)])
        `shouldBe`
          [ LogOperation PatchReplace "/a" (Just (Number 3))
          , LogOperation PatchRemove "/b" Nothing
          , LogOperation PatchAdd "/c" (Just (Number 4))
          ]
    it "merges objects, concatenates lists and refuses mismatched values on addJsonValues" $ do
      addJsonValues (alist ["0"]) (alist ["1"]) `shouldBe` Just (alist ["0", "1"])
      addJsonValues (String "a") (String "b") `shouldBe` Just (String "ab")
      addJsonValues (Number 1) (Number 2) `shouldBe` Just (Number 3)
      addJsonValues (object ["x" .= (1 :: Int)]) (object ["y" .= (2 :: Int)])
        `shouldBe` Just (object ["x" .= (1 :: Int), "y" .= (2 :: Int)])
      addJsonValues (String "a") (Number 1) `shouldBe` Nothing
    it "writes an operation with op, path and value and no value for a remove" $ do
      logOperationJSON (LogOperation PatchAdd "/a" (Just (Number 1)))
        `shouldBe` object ["op" .= ("add" :: Text), "path" .= ("/a" :: Text), "value" .= (1 :: Int)]
      logOperationJSON (LogOperation PatchRemove "/a" Nothing)
        `shouldBe` object ["op" .= ("remove" :: Text), "path" .= ("/a" :: Text)]
      runLogPatchJSON (one (LogOperation PatchRemove "/a" Nothing))
        `shouldBe` object ["ops" .= [object ["op" .= ("remove" :: Text), "path" .= ("/a" :: Text)]]]
  describe "the run log driver" $ do
    let meta = mkMeta (RunId "root") Nothing [] Map.empty (Just "list_producer")
        fire cfg ev = forM_ (handlersOf cfg) (\h -> handlerOn h ev)
        -- A call that starts the root run on its first pull, yields the chunks
        -- one per read and ends the root run with the stream.
        callOf chunks cfg = do
          rest <- newIORef (Nothing :: Maybe [Value])
          pure . Stream $ do
            st <- readIORef rest
            case st of
              Nothing -> do
                fire cfg (evChainStart meta Nothing Null Null)
                writeIORef rest (Just chunks)
                step rest
              Just _ -> step rest
        step rest = do
          st <- readIORef rest
          case st of
            Just (c : cs) -> writeIORef rest (Just cs) >> pure (Just c)
            _ -> pure Nothing
        readAll s = do
          r <- streamNext s
          case r of
            Nothing -> pure []
            Just e -> (e :) <$> readAll s
        opts = defaultRunLogOptions
        chunk t = object ["alist" .= ([t] :: [Text])]
        cfg0 = defaultRunnableConfig
        rootState =
          object
            [ "id" .= ("root" :: Text), "streamed_output" .= ([] :: [Value])
            , "final_output" .= Null, "logs" .= object []
            , "name" .= ("list_producer" :: Text), "type" .= ("chain" :: Text) ]
    it "yields callback patches, then /streamed_output/-, then replace /final_output" $ do
      s <- streamRunLog opts cfg0 (callOf [chunk "0"])
      ps <- readAll s
      ps
        `shouldBe` [ RunLogPatch [LogOperation PatchReplace "" (Just rootState)]
                   , RunLogPatch
                       [ LogOperation PatchAdd "/streamed_output/-" (Just (chunk "0"))
                       , LogOperation PatchReplace "/final_output" (Just (chunk "0"))
                       ]
                   ]
    it "adds /final_output/alist/1 for the second chunk of the driver" $ do
      s <- streamRunLog opts cfg0 (callOf [chunk "0", object ["alist" .= (["1"] :: [Text])]])
      ps <- readAll s
      map rlpOps (drop 2 ps)
        `shouldBe` [ [ LogOperation PatchAdd "/streamed_output/-" (Just (object ["alist" .= (["1"] :: [Text])]))
                     , LogOperation PatchAdd "/final_output/alist/1" (Just (String "1"))
                     ] ]
    it "emits no /streamed_output/- patch when the list is off" $ do
      s <- streamRunLog opts {runLogWithStreamedOutput = False} cfg0 (callOf [String "foo"])
      ps <- readAll s
      concatMap (map loPath . rlpOps) ps `shouldBe` ["", "/final_output"]
    it "returns a log with both chunks and their sum at the second read" $ do
      s <- streamRunLogs opts cfg0 (callOf [chunk "0", object ["alist" .= (["1"] :: [Text])]])
      _ <- streamNext s
      _ <- streamNext s
      Just lg <- streamNext s
      rlState lg
        `shouldBe` object
          [ "id" .= ("root" :: Text)
          , "streamed_output" .= [chunk "0", object ["alist" .= (["1"] :: [Text])]]
          , "final_output" .= object ["alist" .= (["0", "1"] :: [Text])]
          , "logs" .= object [], "name" .= ("list_producer" :: Text), "type" .= ("chain" :: Text) ]
    it "rebuilds the list_producer state from the patches of the driver" $ do
      s <- streamRunLogs opts cfg0 (callOf (map chunk ["0"] ++ [object ["alist" .= (["1"] :: [Text])]]))
      logs <- readAll s
      fmap (lookupKey "final_output" . rlState) (lastMay logs)
        `shouldBe` Just (Just (object ["alist" .= (["0", "1"] :: [Text])]))
    it "restarts the final output at the chunk when the addition fails" $ do
      s <- streamRunLog opts cfg0 (callOf [String "a", Number 1])
      ps <- readAll s
      map rlpOps (drop 2 ps)
        `shouldBe` [ [ LogOperation PatchAdd "/streamed_output/-" (Just (Number 1))
                     , LogOperation PatchReplace "/final_output" (Just (Number 1)) ] ]
    it "ends after the handler is closed and keeps the end sticky" $ do
      s <- streamRunLog opts cfg0 (callOf [String "a"])
      _ <- readAll s
      a <- streamNext s
      b <- streamNext s
      (fmap rlpOps a, fmap rlpOps b) `shouldBe` (Nothing, Nothing)
    it "builds the entry of a sub-run and its tokens from the callback events" $ do
      let llm = mkMeta (RunId "l") (Just (RunId "root")) [] Map.empty (Just "FakeListLLM")
          call cfg = do
            n <- newIORef (0 :: Int)
            pure . Stream $ do
              i <- atomicModifyIORef' n (\k -> (k + 1, k))
              case i of
                0 -> do
                  fire cfg (evChainStart meta Nothing Null Null)
                  fire cfg (evLlmStart llm Null "p")
                  fire cfg (evLlmNewToken llm "foo" Nothing)
                  fire cfg (EvLlmEnd llm (LlmResponse [[aiText "foo"]] Nothing (object [])))
                  pure (Just (String "foo"))
                _ -> pure Nothing
      s <- streamRunLog opts cfg0 call
      ps <- readAll s
      concatMap (map loPath . rlpOps) ps
        `shouldBe` [ ""
                   , "/logs/FakeListLLM"
                   , "/logs/FakeListLLM/streamed_output_str/-"
                   , "/logs/FakeListLLM/streamed_output/-"
                   , "/logs/FakeListLLM/final_output"
                   , "/logs/FakeListLLM/end_time"
                   , "/streamed_output/-"
                   , "/final_output"
                   ]
    it "raises the call's error after the patches produced before it" $ do
      let failing cfg = do
            n <- newIORef (0 :: Int)
            pure . Stream $ do
              i <- readIORef n
              writeIORef n (i + 1)
              if i == 0
                then fire cfg (evChainStart meta Nothing Null Null) >> pure (Just (String "one"))
                else throwIO (ErrorCall "ERR")
      s <- streamRunLog opts cfg0 failing
      p1 <- streamNext s
      p2 <- streamNext s
      fmap (map loPath . rlpOps) p1 `shouldBe` Just [""]
      fmap (map loPath . rlpOps) p2 `shouldBe` Just ["/streamed_output/-", "/final_output"]
      r <- try (streamNext s)
      r `shouldBe` Left (ErrorCall "ERR")
      end <- streamNext s
      fmap rlpOps end `shouldBe` Nothing
  describe "the names later changes reuse" $ do
    it "imports each exported type and function from the umbrella module" $ do
      let types ::
            ( Maybe (S.Stream Int), Maybe S.EventValue, Maybe S.EventData, Maybe S.ToolCallRef
            , Maybe S.StreamEvent, Maybe S.EventFilter, Maybe (S.MemoryStream Int), Maybe S.PatchOp
            , Maybe S.LogOperation, Maybe S.PatchError, Maybe S.RunLogPatch, Maybe S.RunLog )
            -> ( Maybe S.EventStreamHandler, Maybe S.EventStreamOptions, Maybe S.StreamError
               , Maybe S.LogEntry, Maybe S.LogStreamOptions, Maybe S.LogStreamHandler
               , Maybe S.RunLogOptions )
            -> ()
          types _ _ = ()
      types (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
            (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
        `shouldBe` ()
      -- Each function is the one of its defining module, not a copy.
      let fns :: [Bool]
          fns =
            [ S.includeEvent S.defaultEventFilter "n" "t" [] == includeEvent defaultEventFilter "n" "t" []
            , S.includeRun S.defaultEventFilter False "n" "t" [] == includeRun defaultEventFilter False "n" "t" []
            , S.diffValues Nothing Null == diffValues Nothing Null
            , S.addJsonValues (Number 1) (Number 2) == addJsonValues (Number 1) (Number 2)
            , either (const False) (const True) (S.combinePatches (S.RunLogPatch []) (S.RunLogPatch []))
            ]
      fns `shouldBe` replicate (length fns) True
      S.uuid7FromNanos 1704067200123456789 `seq` pure ()
      _ <- pure (S.streamEventJSON, S.logEntryJSON, S.logOperationJSON, S.applyOperation, S.applyPatch, S.combineLog)
      _ <- pure (S.addConfigHandler, S.configWithRunId, S.newEventStreamHandler, S.streamEvents)
      _ <- pure (S.newLogStreamHandler, S.streamRunLog, S.streamRunLogs, S.uuid7)
      _ <- pure (S.newMemoryStream :: IO (S.MemoryStream Int))
      _ <- pure (S.memorySend :: S.MemoryStream Int -> Int -> IO (), S.memoryClose :: S.MemoryStream Int -> IO ())
      _ <- pure (S.memoryReceive :: S.MemoryStream Int -> IO (Maybe Int), S.memoryDrain :: S.MemoryStream Int -> IO [Int])
      _ <- pure (S.streamOfList :: [Int] -> IO (S.Stream Int))
      pure ()
    it "exports uuid7 unchanged from LangChain.Core.Utils.Uuid" $ do
      a <- S.uuid7
      b <- UtilsUuid.uuid7
      (T.length a, T.length b) `shouldBe` (36, 36)
    it "defines Stream and EventFilter in exactly one module of the tree" $ do
      files <- haskellFiles "src"
      contents <- mapM (\f -> (,) f <$> readFile f) files
      let definers kw = [f | (f, c) <- contents, any (defines kw) (lines c)]
          defines kw l = any (`isPrefixOf` l) ["data " ++ kw ++ " ", "newtype " ++ kw ++ " ", "type " ++ kw ++ " "] || l `elem` ["data " ++ kw, "newtype " ++ kw]
      -- The graph engine has its own pull stream in LangGraph.Stream.Source
      -- (a2a-langgraph-streaming); the tracer stream stays defined once here.
      filter ("src/LangChain/" `isPrefixOf`) (definers "Stream")
        `shouldBe` ["src/LangChain/Core/Tracers/Stream/Source.hs"]
      definers "EventFilter" `shouldBe` ["src/LangChain/Core/Tracers/Stream/Filter.hs"]
  where
    haskellFiles dir = do
      names <- listDirectory dir
      fmap concat . mapM (\n -> do
        let p = dir ++ "/" ++ n
        isDir <- doesDirectoryExist p
        if isDir then haskellFiles p else pure [p | ".hs" `isSuffixOf` n]) $ names
    lastMay [] = Nothing
    lastMay xs = Just (last xs)
    lookupKey k (Object o) = KeyMap.lookup k o
    lookupKey _ _ = Nothing

-- | The metadata of a run, in the order the stream tests write it.
mkMeta :: RunId -> Maybe RunId -> [Text] -> Map Text Value -> Maybe Text -> EventMeta
mkMeta r parent tags md name =
  (eventMetaFor r)
    { eventParentRunId = parent
    , eventTags = tags
    , eventMetadata = md
    , eventName = name
    }

-- | A chain start with an optional run type other than @chain@.
evChainStart :: EventMeta -> Maybe Text -> Value -> Value -> CallbackEvent
evChainStart meta runType = EvChainStart meta {eventRunType = runType}

-- | An LLM start with one prompt.
evLlmStart :: EventMeta -> Value -> Text -> CallbackEvent
evLlmStart meta serialized prompt = EvLlmStart meta serialized [prompt]

-- | A chat model start with its message batches.
evChatModelStart :: EventMeta -> Value -> [[Message]] -> CallbackEvent
evChatModelStart meta serialized messages =
  EvChatModelStart meta serialized messages [] Map.empty Map.empty 1

-- | A tool start with its structured inputs and its tool-call identifier.
evToolStart :: EventMeta -> Value -> Maybe Value -> Maybe Text -> CallbackEvent
evToolStart meta serialized inputs callId =
  EvToolStart meta {eventToolCallId = callId} serialized "" inputs

-- | A tool error whose rendered text is the given message.
evToolError :: EventMeta -> Text -> Maybe Text -> CallbackEvent
evToolError meta message callId =
  EvToolError meta {eventToolCallId = callId} (toException (ErrorCall (T.unpack message)))

-- | A new token, with an optional message chunk.
evLlmNewToken :: EventMeta -> Text -> Maybe MessageChunk -> CallbackEvent
evLlmNewToken = EvLlmNewToken

-- | The handlers of a configuration's callbacks.
handlersOf :: RunnableConfig -> [CallbackHandler]
handlersOf cfg = case rcCallbacks cfg of
  NoCallbacks -> []
  HandlerList hs -> hs
  ManagerCallbacks m -> managerHandlers m

-- | A human message with a text content.
humanText :: Text -> Message
humanText = MessageHuman . humanMessage . TextContent

-- | An AI message with a text content.
aiText :: Text -> Message
aiText = MessageAI . aiMessage . TextContent

-- | An AI message chunk with a text content.
aiChunkText :: Text -> MessageChunk
aiChunkText = AIChunk . aiMessageChunk . TextContent
