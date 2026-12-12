-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | The event stream handler and its driver.
--
-- The handler turns callback events into stream events: one start, one stream
-- event per chunk, one end per run, plus tool errors and custom events. The
-- driver 'streamEvents' returns a pull stream: the call advances only when the
-- caller reads, and the driver pulls one chunk of the call per read, draining
-- the events the callbacks queued before it pulls again. A consumer that stops
-- reading therefore stops the call; no thread produces events meanwhile. When
-- the call fails, the events produced before the failure are delivered and the
-- same error is then raised.
--
-- The handler is an ordinary 'CallbackHandler' of "LangChain.Core.Callbacks.Base":
-- a callback manager dispatches the library's own events to it, and reports an
-- internal error of the handler instead of raising it to the caller. It is also
-- a 'StreamingHandler': its tap observes the output chunks of a run as they are
-- read, and the first tap of a live run emits one stream event per chunk.
--
-- This 'Stream' is separate from the engine stream of
-- @a2a-langgraph-streaming@: that one carries typed graph parts, this one
-- carries events; both are read with the same one-item read.
module LangChain.Core.Tracers.Stream.Event
  ( InputState (..)
  , RunInfo (..)
  , EventStreamState (..)
  , emptyEventStreamState
  , StreamError (..)
  , EventStreamHandler (..)
  , newEventStreamHandler
  , eventStreamingHandler
  , addConfigHandler
  , configWithRunId
  , EventStreamOptions (..)
  , streamEvents
  , handleEvent
  , parentIds
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Exception (Exception, SomeException, throwIO, try)
import Control.Monad (forM_)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , LlmResponse (..)
  , RunId (..)
  , addHandler
  , copyManager
  , defaultHandlerIgnore
  )
import LangChain.Core.Callbacks.Config (RunnableConfig (..))
import LangChain.Core.Messages (MessageChunk (..), aiMessageChunk)
import LangChain.Core.Messages.Base (Content (..))
import LangChain.Core.Tracers.Core (errorText, messageChunkDump, messageDump)
import LangChain.Core.Tracers.Stream.Filter (EventFilter, includeEvent)
import LangChain.Core.Tracers.Stream.Memory
  ( memoryClose
  , memoryDrain
  , memoryReceive
  , memorySend
  , newMemoryStream
  )
import LangChain.Core.Tracers.Stream.Protocol (StreamingHandler (..))
import LangChain.Core.Tracers.Stream.Schema
  ( EventData (..)
  , EventValue (..)
  , StreamEvent (..)
  , ToolCallRef (..)
  , emptyEventData
  )
import LangChain.Core.Tracers.Stream.Source (Stream (..))
import LangChain.Core.Tracers.Stream.Uuid (uuid7)

-- | The input recorded at a run's start.
data InputState = InputAbsent | InputNull | InputValue Value
  deriving (Eq, Show)

-- | What the handler stores of a run for its later events.
data RunInfo = RunInfo
  { runInfoName :: Text
  , runInfoType :: Text
  , runInfoTags :: [Text]
  , runInfoMetadata :: Map Text Value
  , runInfoInputs :: InputState
  , runInfoParentId :: Maybe RunId
  , runInfoToolCallId :: ToolCallRef
  }
  deriving (Eq, Show)

-- | The three tables of the handler. 'eventRuns' is pruned at every end;
-- 'eventParents' never is, so a late child still finds its ancestors.
-- 'eventTappedRuns' holds every run whose output has been tapped once.
data EventStreamState = EventStreamState
  { eventRuns :: Map RunId RunInfo
  , eventParents :: Map RunId (Maybe RunId)
  , eventTappedRuns :: Set RunId
  }
  deriving (Eq, Show)

-- | The state of a handler that has seen no run.
emptyEventStreamState :: EventStreamState
emptyEventStreamState = EventStreamState Map.empty Map.empty Set.empty

-- | The internal errors of the event handler. The callback manager reports
-- them and they never reach the caller of the stream, because the handler does
-- not ask for its failures to be raised.
data StreamError
  = EventRunNotFound RunId
  | UnexpectedEventRunType RunId Text
  | ToolRunInputsMissing RunId
  | RepeatedParentId RunId
  deriving (Eq, Show)

instance Exception StreamError

-- | The event handler: its callback handler, the stream of events it
-- produces, the drain of the events queued so far, the output tap and the
-- idempotent close of that stream.
data EventStreamHandler = EventStreamHandler
  { eventStreamCallbacks :: CallbackHandler
  , eventStreamEvents :: Stream StreamEvent
  , eventStreamDrain :: IO [StreamEvent]
  -- ^ Take every queued event without waiting.
  , eventStreamTap :: RunId -> Stream Value -> IO (Stream Value)
  -- ^ Tap the output of a run. Whether the tap emits is decided once, when it
  -- is created: the first tap of a run emits one stream event per chunk, at
  -- the moment the chunk is read; a later tap of the same run passes its
  -- chunks through without an event. A run that is unknown or has already
  -- ended when the first chunk is read gets no event either.
  , eventStreamClose :: IO ()
  }

-- | The handler as a 'StreamingHandler'.
eventStreamingHandler :: EventStreamHandler -> StreamingHandler
eventStreamingHandler h =
  StreamingHandler
    { streamingCallbacks = eventStreamCallbacks h
    , streamingTapOutput = eventStreamTap h
    }

-- | Create a handler whose events pass the filter.
--
-- Every transition reads and writes the state under one lock and queues its
-- events before releasing it, so callbacks fired from several threads neither
-- lose a run nor reorder the events of one run.
newEventStreamHandler :: EventFilter -> IO EventStreamHandler
newEventStreamHandler flt = do
  queue <- newMemoryStream
  var <- newMVar emptyEventStreamState :: IO (MVar EventStreamState)
  let onEvent ev = do
        result <- modifyMVar var $ \st -> do
          let (st', r) = handleEvent flt st ev
          forM_ r (mapM_ (memorySend queue))
          pure (st', r)
        either throwIO (const (pure ())) result
      tap rid src = do
        firstTap <- modifyMVar var $ \st ->
          pure $
            if rid `Set.member` eventTappedRuns st
              then (st, False)
              else (st {eventTappedRuns = Set.insert rid (eventTappedRuns st)}, True)
        modeRef <- newIORef Nothing
        pure . Stream $ do
          next <- streamNext src
          case next of
            Nothing -> pure Nothing
            Just chunk -> do
              mode <- readIORef modeRef
              template <- case mode of
                Just t -> pure t
                Nothing -> do
                  t <-
                    if not firstTap
                      then pure Nothing
                      else withMVar var $ \st -> case Map.lookup rid (eventRuns st) of
                        Nothing -> pure Nothing
                        Just info -> either throwIO (\pids -> pure (Just (info, pids))) (parentIds st rid)
                  writeIORef modeRef (Just t)
                  pure t
              forM_ template $ \(info, pids) ->
                mapM_ (memorySend queue) (runEvent flt info rid pids "stream" (emptyEventData {edChunk = Just (EventJson chunk)}))
              pure (Just chunk)
  pure
    EventStreamHandler
      { eventStreamCallbacks =
          CallbackHandler
            { handlerName = "event stream"
            , handlerIgnore = defaultHandlerIgnore
            , handlerRaiseError = False
            , handlerOn = onEvent
            }
      , eventStreamEvents = Stream (memoryReceive queue)
      , eventStreamDrain = memoryDrain queue
      , eventStreamTap = tap
      , eventStreamClose = memoryClose queue
      }

-- | The standard event of one phase of a run, when the filter keeps it.
runEvent :: EventFilter -> RunInfo -> RunId -> [Text] -> Text -> EventData -> [StreamEvent]
runEvent flt info rid pids phase dat =
  [ StandardEvent
      { seEvent = "on_" <> typ <> "_" <> phase
      , seName = name
      , seRunId = unRunId rid
      , seParentIds = pids
      , seTags = tags
      , seMetadata = runInfoMetadata info
      , seData = dat
      }
  | includeEvent flt name typ tags
  ]
  where
    typ = runInfoType info
    name = runInfoName info
    tags = runInfoTags info

-- | Append a handler to the callbacks of a configuration, keeping the others:
-- an absent list becomes a list of one, a list gets the handler at its end,
-- and a manager is copied and gets it as an inheritable handler.
addConfigHandler :: CallbackHandler -> RunnableConfig -> RunnableConfig
addConfigHandler h cfg = cfg {rcCallbacks = added}
  where
    added = case rcCallbacks cfg of
      NoCallbacks -> HandlerList [h]
      HandlerList hs -> HandlerList (hs ++ [h])
      ManagerCallbacks m -> ManagerCallbacks (addHandler True h (copyManager m))

-- | Keep an explicit run identifier, or give the configuration a fresh UUIDv7.
configWithRunId :: RunnableConfig -> IO RunnableConfig
configWithRunId cfg = case rcRunId cfg of
  Just _ -> pure cfg
  Nothing -> do
    u <- uuid7
    pure cfg {rcRunId = Just (RunId u)}

-- | The options of 'streamEvents'.
newtype EventStreamOptions = EventStreamOptions
  { eventStreamFilter :: EventFilter
  -- ^ The filter of the events.
  }

-- | The state of one event stream read loop.
data DriverState = DriverState
  { dsPending :: [StreamEvent]
  , dsSource :: Maybe (Stream Value)
  , dsFirstDone :: Bool
  , dsEnded :: Bool
  , dsError :: Maybe SomeException
  }

-- | Turn a call into its event stream. The call runs only when the stream is
-- read, one output chunk per read: the queued events are delivered before the
-- next chunk is pulled, the end is sticky and the call's error is raised once,
-- after the events produced before it. The output of the call is tapped as the
-- root run, so every chunk of the root becomes one stream event.
streamEvents
  :: EventStreamOptions
  -> Value
  -- ^ The top-level input of the call.
  -> (RunnableConfig -> IO (Stream Value))
  -- ^ The call, in streaming mode.
  -> RunnableConfig
  -> IO (Stream StreamEvent)
streamEvents opts input call config0 = do
  h <- newEventStreamHandler (eventStreamFilter opts)
  cfg <- addConfigHandler (eventStreamCallbacks h) <$> configWithRunId config0
  let root = fromMaybe (RunId "") (rcRunId cfg)
  ref <- newIORef (DriverState [] Nothing False False Nothing)
  let adjust ev = case ev of
        StandardEvent {} -> ev {seData = fixData ev (seData ev)}
        _ -> ev
      fixData ev dat
        | seRunId ev == unRunId root && "_end" `T.isSuffixOf` seEvent ev = dat {edInput = Nothing}
        | otherwise = dat
      deliver ev = do
        st <- readIORef ref
        let ev'
              | dsFirstDone st = adjust ev
              | otherwise = case adjust ev of
                  e@StandardEvent {} -> e {seData = (seData e) {edInput = Just (EventJson input)}}
                  e -> e
        writeIORef ref st {dsFirstDone = True}
        pure (Just ev')
      finish merr = do
        eventStreamClose h
        rest <- eventStreamDrain h
        modifyIORef' ref $ \s ->
          s {dsEnded = True, dsError = merr, dsPending = dsPending s ++ rest}
      step = do
        st <- readIORef ref
        case dsPending st of
          (e : es) -> writeIORef ref st {dsPending = es} >> deliver e
          []
            | dsEnded st -> case dsError st of
                Just err -> writeIORef ref st {dsError = Nothing} >> throwIO err
                Nothing -> pure Nothing
            | otherwise -> do
                queued <- eventStreamDrain h
                if not (null queued)
                  then modifyIORef' ref (\s -> s {dsPending = queued}) >> step
                  else pull st >> step
      pull st = do
        r <- try $ case dsSource st of
          Just s -> streamNext s
          Nothing -> do
            s <- call cfg >>= eventStreamTap h root
            modifyIORef' ref (\x -> x {dsSource = Just s})
            streamNext s
        case r of
          Left err -> finish (Just err)
          Right Nothing -> finish Nothing
          Right (Just _) -> pure ()
  pure (Stream step)

-- | One transition of the handler. The state is updated even when the result
-- is an error, as the Python tables are written before the parent walk.
handleEvent
  :: EventFilter
  -> EventStreamState
  -> CallbackEvent
  -> (EventStreamState, Either StreamError [StreamEvent])
handleEvent flt st ev = case ev of
  EvChainStart meta serialized inputs ->
    let stored
          | inputs == object ["input" .= ("" :: Text)] = InputAbsent
          | otherwise = InputValue inputs
     in start meta (fromMaybe "chain" (eventRunType meta)) serialized stored ToolCallAbsent
  EvLlmStart meta serialized prompts ->
    start meta "llm" serialized (InputValue (object ["prompts" .= prompts])) ToolCallAbsent
  EvChatModelStart meta serialized messages _ _ _ _ ->
    start
      meta
      "chat_model"
      serialized
      (InputValue (object ["messages" .= map (map messageDump) messages]))
      ToolCallAbsent
  EvToolStart meta serialized _ inputs ->
    start
      meta
      "tool"
      serialized
      (InputValue (fromMaybe (object []) inputs))
      (maybe ToolCallAbsent ToolCallId (eventToolCallId meta))
  EvRetrieverStart meta serialized query ->
    start meta "retriever" serialized (InputValue (object ["query" .= query])) ToolCallAbsent
  EvChainEnd meta output ->
    endRun meta (const True) $ \info ->
      Right (EventJson output, inputOf info)
  EvLlmEnd meta response ->
    endRun meta (`elem` ["llm", "chat_model"]) $ \info ->
      if runInfoType info == "chat_model"
        then
          -- The first message of the first prompt that has one; @{}@ when no
          -- prompt has a generation, as the Python handler starts from @{}@.
          let firstMessage = case concat (take 1 (filter (not . null) (llmResponseGenerations response))) of
                (m : _) -> messageDump m
                [] -> object []
           in Right (EventMessage firstMessage, inputOf info)
        else Right (EventJson (llmResponseRaw response), inputOf info)
  EvToolEnd meta output ->
    endRun meta (== "tool") $ \info ->
      Right (EventJson output, inputOf info)
  EvRetrieverEnd meta documents ->
    endRun meta (== "retriever") $ \info ->
      Right (EventJson (toJSON documents), inputOf info)
  EvToolError meta failure ->
    let rid = eventRunId meta
        err = errorText failure
     in case Map.lookup rid (eventRuns st) of
          Just info
            | runInfoType info == "tool" -> case runInfoInputs info of
                InputValue input ->
                  let st' = st {eventRuns = Map.delete rid (eventRuns st)}
                      toolCallId = case eventToolCallId meta of
                        Just i -> ToolCallId i
                        Nothing -> case runInfoToolCallId info of
                          ToolCallAbsent -> ToolCallNull
                          other -> other
                      dat =
                        emptyEventData
                          { edError = Just (EventText err)
                          , edInput = Just (EventJson input)
                          , edToolCallId = toolCallId
                          }
                   in (st', send info rid "error" dat st')
                _ -> (st, Left (ToolRunInputsMissing rid))
            | otherwise -> (st, Left (UnexpectedEventRunType rid (runInfoType info)))
          Nothing -> (st, Left (EventRunNotFound rid))
  EvCustom meta name payload ->
    -- The caller's name is also the type tested by the filter.
    let rid = eventRunId meta
     in ( st
        , do
            pids <- parentIds st rid
            pure
              [ CustomEvent
                  { ceName = name
                  , ceRunId = unRunId rid
                  , ceParentIds = pids
                  , ceTags = eventTags meta
                  , ceMetadata = eventMetadata meta
                  , ceData = payload
                  }
              | includeEvent flt name name (eventTags meta)
              ]
        )
  EvLlmNewToken meta token mchunk ->
    let rid = eventRunId meta
     in case Map.lookup rid (eventRuns st) of
          Nothing -> (st, Left (EventRunNotFound rid))
          Just info
            | rid `Set.member` eventTappedRuns st -> (st, Right [])
            | otherwise -> case runInfoType info of
                "chat_model" ->
                  let chunk =
                        EventMessageChunk . messageChunkDump $
                          fromMaybe (AIChunk (aiMessageChunk (TextContent token))) mchunk
                   in (st, send info rid "stream" (emptyEventData {edChunk = Just chunk}) st)
                "llm" ->
                  (st, send info rid "stream" (emptyEventData {edChunk = Just (EventText token)}) st)
                other -> (st, Left (UnexpectedEventRunType rid other))
  -- The errors of a chain, a model and a retriever, the retries, the texts and
  -- the agent events produce no stream event, as in the Python handler.
  _ -> (st, Right [])
  where
    inputOf info = case runInfoInputs info of
      InputValue v -> v
      _ -> object []
    -- Pop the run after checking its type, and emit the end event whose
    -- output the builder gives with the input recorded at the start. A tool
    -- end requires the recorded input, as the Python helper does.
    endRun meta okType build =
      let rid = eventRunId meta
       in case Map.lookup rid (eventRuns st) of
            Nothing -> (st, Left (EventRunNotFound rid))
            Just info
              | not (okType (runInfoType info)) ->
                  (st, Left (UnexpectedEventRunType rid (runInfoType info)))
              | runInfoType info == "tool" && runInfoInputs info == InputAbsent ->
                  (st, Left (ToolRunInputsMissing rid))
              | otherwise -> case build info of
                  Left err -> (st, Left err)
                  Right (output, input) ->
                    let st' = st {eventRuns = Map.delete rid (eventRuns st)}
                        dat =
                          emptyEventData
                            { edOutput = Just output
                            , edInput = Just (EventJson input)
                            }
                     in (st', send info rid "end" dat st')
    start meta typ serialized stored toolCallId =
      let info =
            RunInfo
              { runInfoName = assignName meta serialized
              , runInfoType = typ
              , runInfoTags = eventTags meta
              , runInfoMetadata = eventMetadata meta
              , runInfoInputs = stored
              , runInfoParentId = eventParentRunId meta
              , runInfoToolCallId = toolCallId
              }
          rid = eventRunId meta
          st' =
            st
              { eventRuns = Map.insert rid info (eventRuns st)
              , eventParents = Map.insert rid (eventParentRunId meta) (eventParents st)
              }
          dat = case stored of
            InputValue v -> emptyEventData {edInput = Just (EventJson v)}
            _ -> emptyEventData
       in (st', send info rid "start" dat st')
    send info rid phase dat s = do
      pids <- parentIds s rid
      pure (runEvent flt info rid pids phase dat)

-- | The name of a run: the event's name, then the @name@ entry of the
-- serialized form, then the last segment of its @id@, then @Unnamed@.
assignName :: EventMeta -> Value -> Text
assignName meta serialized = case eventName meta of
  Just n -> n
  Nothing -> case serialized of
    Object o
      | Just (String n) <- KeyMap.lookup "name" o -> n
      | Just (Array ids) <- KeyMap.lookup "id" o
      , (String n : _) <- reverse (foldr (:) [] ids) ->
          n
    _ -> "Unnamed"

-- | The ancestors of a run, from the root to the immediate parent, walked over
-- the table that survives ends. An identifier that repeats in the chain is a
-- 'RepeatedParentId' error.
parentIds :: EventStreamState -> RunId -> Either StreamError [Text]
parentIds st = go []
  where
    go acc rid = case Map.lookup rid (eventParents st) of
      Just (Just p)
        | unRunId p `elem` acc -> Left (RepeatedParentId p)
        | otherwise -> go (unRunId p : acc) p
      _ -> Right acc
