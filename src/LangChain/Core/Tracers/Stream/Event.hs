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
-- This 'Stream' is separate from the engine stream of
-- @a2a-langgraph-streaming@: that one carries typed graph parts, this one
-- carries events; both are read with the same one-item read.
module LangChain.Core.Tracers.Stream.Event
  ( RunId (..)
  , EventMeta (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , LlmResponse (..)
  , InputState (..)
  , RunInfo (..)
  , EventStreamState (..)
  , emptyEventStreamState
  , StreamError (..)
  , EventStreamHandler (..)
  , newEventStreamHandler
  , RunnableConfig (..)
  , addConfigHandler
  , configWithRunId
  , EventStreamOptions (..)
  , streamEvents
  , handleEvent
  , parentIds
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (Exception, SomeException, throwIO, try)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import LangChain.Core.Tracers.Stream.Uuid (uuid7)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import LangChain.Core.Tracers.Stream.Filter (EventFilter, includeEvent)
import LangChain.Core.Tracers.Stream.Memory
  ( memoryClose
  , memoryDrain
  , memoryReceive
  , memorySend
  , newMemoryStream
  )
import LangChain.Core.Tracers.Stream.Schema
  ( EventData (..)
  , EventValue (..)
  , StreamEvent (..)
  , ToolCallRef (..)
  , emptyEventData
  )
import LangChain.Core.Tracers.Stream.Source (Stream (..))

-- | The identifier of a run.
newtype RunId = RunId {unRunId :: Text}
  deriving (Eq, Ord, Show)

-- | What every callback event says about its run.
data EventMeta = EventMeta
  { emRunId :: RunId
  , emParentRunId :: Maybe RunId
  , emTags :: [Text]
  , emMetadata :: Map Text Value
  , emName :: Maybe Text
  -- ^ The name carried by the event, which wins over the serialized form.
  }
  deriving (Eq, Show)

-- | The callback events the event handler reacts to.
data CallbackEvent
  = -- | A chain start: the meta, the run type (default @chain@), the
    -- serialized form and the inputs.
    EvChainStart EventMeta (Maybe Text) Value Value
  | -- | An LLM start: the meta, the serialized form and the prompt.
    EvLlmStart EventMeta Value Text
  | -- | A chat model start: the meta, the serialized form and the message
    -- batches, each message in its JSON form.
    EvChatModelStart EventMeta Value [[Value]]
  | -- | A tool start: the meta, the serialized form, the structured inputs
    -- and the tool-call identifier.
    EvToolStart EventMeta Value (Maybe Value) (Maybe Text)
  | -- | A retriever start: the meta, the serialized form and the query.
    EvRetrieverStart EventMeta Value Text
  | -- | A chain end: the meta and the output.
    EvChainEnd EventMeta Value
  | -- | A new token of an LLM or chat model run: the meta, the token and the
    -- message chunk (in its JSON form) when the callback supplies one.
    EvLlmNewToken EventMeta Text (Maybe Value)
  | -- | An LLM or chat model end: the meta and the model result.
    EvLlmEnd EventMeta LlmResponse
  | -- | A tool end: the meta and the tool's output.
    EvToolEnd EventMeta Value
  | -- | A retriever end: the meta and the documents in their JSON form.
    EvRetrieverEnd EventMeta [Value]
  | -- | A tool error: the meta, the rendered error and the tool-call
    -- identifier carried by the error event, when there is one.
    EvToolError EventMeta Text (Maybe Text)
  | -- | A custom event dispatched by a run: the meta of the dispatching run
    -- (its tags and metadata), the caller's name and the free-form data.
    EvCustom EventMeta Text Value
  deriving (Eq, Show)

-- | The result of a model call, as the end events read it.
data LlmResponse = LlmResponse
  { llmResponseGenerations :: [[Value]]
  -- ^ The batches of generations, each message in its JSON form.
  , llmResponseGenerationInfo :: [[Value]]
  -- ^ The @generation_info@ of the matching generation; null when absent.
  , llmResponseOutput :: Value
  -- ^ The model output (@llm_output@); null when absent.
  }
  deriving (Eq, Show)

-- | A callback handler: a name and the action run for every event. An
-- exception raised by the action is reported by the callback manager.
data CallbackHandler = CallbackHandler
  { handlerName :: Text
  , handlerOnEvent :: CallbackEvent -> IO ()
  }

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
-- them; they never reach the caller of the stream.
data StreamError
  = EventRunNotFound RunId
  | UnexpectedEventRunType RunId Text
  | ToolRunInputsMissing RunId
  | RepeatedParentId RunId
  deriving (Eq, Show)

instance Exception StreamError

-- | The event handler: its callback handler, the stream of events it
-- produces, the drain of the events queued so far, the tap of a run's output
-- chunk and the idempotent close of that stream.
data EventStreamHandler = EventStreamHandler
  { eventStreamCallbacks :: CallbackHandler
  , eventStreamEvents :: Stream StreamEvent
  , eventStreamDrain :: IO [StreamEvent]
  -- ^ Take every queued event without waiting.
  , eventStreamTap :: RunId -> Value -> IO ()
  -- ^ Tap one output chunk of a run: the first tap of a live run emits one
  -- stream event; a later tap, or a finished or unknown run, emits none.
  , eventStreamClose :: IO ()
  }

-- | Create a handler whose events pass the filter.
newEventStreamHandler :: EventFilter -> IO EventStreamHandler
newEventStreamHandler flt = do
  queue <- newMemoryStream
  var <- newMVar emptyEventStreamState :: IO (MVar EventStreamState)
  let onEvent ev = do
        st <- readMVar var
        let (st', result) = handleEvent flt st ev
        modifyMVar_ var (const (pure st'))
        case result of
          Left err -> throwIO err
          Right evs -> mapM_ (memorySend queue) evs
      tap rid chunk = do
        st <- readMVar var
        case Map.lookup rid (eventRuns st) of
          Just info
            | not (rid `Set.member` eventTappedRuns st) -> do
                modifyMVar_ var (const (pure st {eventTappedRuns = Set.insert rid (eventTappedRuns st)}))
                case tapEvents flt st info rid chunk of
                  Left err -> throwIO err
                  Right evs -> mapM_ (memorySend queue) evs
          _ -> pure ()
  pure
    EventStreamHandler
      { eventStreamCallbacks = CallbackHandler "event stream" onEvent
      , eventStreamEvents = Stream (memoryReceive queue)
      , eventStreamDrain = memoryDrain queue
      , eventStreamTap = tap
      , eventStreamClose = memoryClose queue
      }

-- | The stream event of a tapped chunk of a live run.
tapEvents
  :: EventFilter -> EventStreamState -> RunInfo -> RunId -> Value -> Either StreamError [StreamEvent]
tapEvents flt st info rid chunk = do
  pids <- parentIds st rid
  let typ = runInfoType info
      name = runInfoName info
      tags = runInfoTags info
  pure
    [ StandardEvent
        { seEvent = "on_" <> typ <> "_stream"
        , seName = name
        , seRunId = unRunId rid
        , seParentIds = pids
        , seTags = tags
        , seMetadata = runInfoMetadata info
        , seData = emptyEventData {edChunk = Just (EventJson chunk)}
        }
    | includeEvent flt name typ tags
    ]

-- | The part of a run configuration the event stream reads: the callback
-- handlers and the root run identifier.
data RunnableConfig = RunnableConfig
  { rcCallbacks :: [CallbackHandler]
  , rcRunId :: Maybe RunId
  }

-- | Append a handler to the callbacks of a configuration, keeping the others.
addConfigHandler :: CallbackHandler -> RunnableConfig -> RunnableConfig
addConfigHandler h cfg = cfg {rcCallbacks = rcCallbacks cfg ++ [h]}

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
-- after the events produced before it.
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
  let root = maybe (RunId "") id (rcRunId cfg)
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
            s <- call cfg
            modifyIORef' ref (\x -> x {dsSource = Just s})
            streamNext s
        case r of
          Left err -> finish (Just err)
          Right Nothing -> finish Nothing
          Right (Just chunk) -> eventStreamTap h root chunk
  pure (Stream step)

-- | One transition of the handler. The state is updated even when the result
-- is an error, as the Python tables are written before the parent walk.
handleEvent
  :: EventFilter
  -> EventStreamState
  -> CallbackEvent
  -> (EventStreamState, Either StreamError [StreamEvent])
handleEvent flt st ev = case ev of
  EvChainStart meta mtyp serialized inputs ->
    let stored
          | inputs == object ["input" .= ("" :: Text)] = InputAbsent
          | otherwise = InputValue inputs
     in start meta (maybe "chain" id mtyp) serialized stored ToolCallAbsent
  EvLlmStart meta serialized prompt ->
    start meta "llm" serialized (InputValue (object ["prompts" .= [prompt]])) ToolCallAbsent
  EvChatModelStart meta serialized messages ->
    start meta "chat_model" serialized (InputValue (object ["messages" .= messages])) ToolCallAbsent
  EvToolStart meta serialized inputs toolCallId ->
    start
      meta
      "tool"
      serialized
      (InputValue (maybe (object []) id inputs))
      (maybe ToolCallAbsent ToolCallId toolCallId)
  EvRetrieverStart meta serialized query ->
    start meta "retriever" serialized (InputValue (object ["query" .= query])) ToolCallAbsent
  EvChainEnd meta output ->
    endRun meta (const True) $ \info ->
      Right (EventJson output, inputOf info)
  EvLlmEnd meta response ->
    endRun meta (`elem` ["llm", "chat_model"]) $ \info ->
      if runInfoType info == "chat_model"
        then
          let firstMessage = case concat (take 1 (filter (not . null) (llmResponseGenerations response))) of
                (m : _) -> m
                [] -> Null
           in Right (EventMessage firstMessage, inputOf info)
        else Right (EventJson (llmResult response), inputOf info)
  EvToolEnd meta output ->
    endRun meta (== "tool") $ \info ->
      Right (EventJson output, inputOf info)
  EvRetrieverEnd meta documents ->
    endRun meta (== "retriever") $ \info ->
      Right (EventJson (toJSON documents), inputOf info)
  EvToolError meta err errToolCallId ->
    let rid = emRunId meta
     in case Map.lookup rid (eventRuns st) of
          Just info
            | runInfoType info == "tool" -> case runInfoInputs info of
                InputValue input ->
                  let st' = st {eventRuns = Map.delete rid (eventRuns st)}
                      toolCallId = case errToolCallId of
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
    let rid = emRunId meta
     in ( st
        , do
            pids <- parentIds st rid
            pure
              [ CustomEvent
                  { ceName = name
                  , ceRunId = unRunId rid
                  , ceParentIds = pids
                  , ceTags = emTags meta
                  , ceMetadata = emMetadata meta
                  , ceData = payload
                  }
              | includeEvent flt name name (emTags meta)
              ]
        )
  EvLlmNewToken meta token mchunk ->
    let rid = emRunId meta
     in case Map.lookup rid (eventRuns st) of
          Nothing -> (st, Left (EventRunNotFound rid))
          Just info
            | rid `Set.member` eventTappedRuns st -> (st, Right [])
            | otherwise -> case runInfoType info of
                "chat_model" ->
                  let chunk = case mchunk of
                        Just j -> EventMessageChunk j
                        Nothing ->
                          EventMessageChunk
                            ( object
                                [ "type" .= ("AIMessageChunk" :: Text)
                                , "content" .= token
                                ]
                            )
                   in (st, send info rid "stream" (emptyEventData {edChunk = Just chunk}) st)
                "llm" ->
                  (st, send info rid "stream" (emptyEventData {edChunk = Just (EventText token)}) st)
                other -> (st, Left (UnexpectedEventRunType rid other))
  where
    inputOf info = case runInfoInputs info of
      InputValue v -> v
      _ -> object []
    -- Pop the run after checking its type, and emit the end event whose
    -- output the builder gives with the input recorded at the start. A tool
    -- end requires the recorded input, as the Python helper does.
    endRun meta okType build =
      let rid = emRunId meta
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
    llmResult response =
      object
        [ "generations"
            .= [ [ object
                     [ "text" .= messageText g
                     , "generation_info" .= info
                     , "type" .= ("Generation" :: Text)
                     ]
                 | (g, info) <- zip batch (infos ++ repeat Null)
                 ]
               | (batch, infos) <- zip (llmResponseGenerations response) (llmResponseGenerationInfo response ++ repeat [])
               ]
        , "llm_output" .= llmResponseOutput response
        ]
    messageText m = case m of
      Object o | Just (String t) <- KeyMap.lookup "content" o -> t
      _ -> ""
    start meta typ serialized stored toolCallId =
      let info =
            RunInfo
              { runInfoName = assignName meta serialized
              , runInfoType = typ
              , runInfoTags = emTags meta
              , runInfoMetadata = emMetadata meta
              , runInfoInputs = stored
              , runInfoParentId = emParentRunId meta
              , runInfoToolCallId = toolCallId
              }
          rid = emRunId meta
          st' =
            st
              { eventRuns = Map.insert rid info (eventRuns st)
              , eventParents = Map.insert rid (emParentRunId meta) (eventParents st)
              }
          dat = case stored of
            InputValue v -> emptyEventData {edInput = Just (EventJson v)}
            _ -> emptyEventData
       in (st', send info rid "start" dat st')
    send info rid phase dat s = do
      pids <- parentIds s rid
      let typ = runInfoType info
          name = runInfoName info
          tags = runInfoTags info
      pure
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

-- | The name of a run: the event's name, then the @name@ entry of the
-- serialized form, then the last segment of its @id@, then @Unnamed@.
assignName :: EventMeta -> Value -> Text
assignName meta serialized = case emName meta of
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
