-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | The WAI server of the Agent2Agent (A2A) protocol.
module Network.A2A.Server
  ( -- * Configuration
    ServerConfig (..)

    -- * The agent handler
  , AgentHandler (..)
  , AgentJob (..)
  , AgentOutcome (..)

    -- * The server
  , Server
  , newServer
  , serverApplication
  ) where

import Control.Concurrent (MVar, forkIO, newMVar, withMVar)
import Control.Concurrent.STM
  ( TMVar
  , TVar
  , atomically
  , newEmptyTMVarIO
  , newTVarIO
  , readTVar
  , readTVarIO
  , takeTMVar
  , tryPutTMVar
  , writeTVar
  )
import Control.Exception (SomeException, displayException, finally, try)
import Control.Monad (void, when)
import Data.Aeson (FromJSON, Result (..), Value (..), eitherDecodeStrict', encode, fromJSON, toJSON)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (UTCTime)
import Network.A2A.Internal.Sse (encodeEvent)
import Network.A2A.Internal.Streams (Streams, Subscriber)
import Network.A2A.Internal.Streams qualified as Streams
import Network.A2A.JsonRpc
  ( A2AError (..)
  , RpcError
  , RpcResponse (..)
  , invalidParams
  , negotiate
  , rpcError
  , rpcErrorWith
  , standardMessage
  )
import Network.A2A.TaskStore
  ( TaskFilter (..)
  , TaskPage (..)
  , TaskStore
  , TaskStoreError (..)
  , taskStoreDelete
  , taskStoreGet
  , taskStoreList
  , taskStorePut
  )
import Network.A2A.Types
  ( AgentCard (..)
  , AgentCapabilities (..)
  , AgentExtension (..)
  , Artifact (..)
  , CancelTaskRequest (..)
  , GetTaskRequest (..)
  , ListTasksRequest (..)
  , ListTasksResponse (..)
  , Message (..)
  , Role (..)
  , SendMessageConfiguration (..)
  , SendMessageRequest (..)
  , SendMessageResponse (..)
  , StreamResponse (..)
  , SubscribeToTaskRequest (..)
  , Task (..)
  , TaskArtifactUpdateEvent (..)
  , TaskState (..)
  , TaskStatus (..)
  , TaskStatusUpdateEvent (..)
  , isInterrupted
  , isTerminal
  , textPart
  , trimTask
  )
import Network.HTTP.Types
  ( HeaderName
  , hCacheControl
  , hContentType
  , hETag
  , hIfNoneMatch
  , methodGet
  , methodPost
  , status200
  , status304
  , status404
  , status405
  , status413
  )
import Network.Wai
  ( Application
  , Request
  , RequestBodyLength (..)
  , Response
  , getRequestBodyChunk
  , queryString
  , rawPathInfo
  , requestBodyLength
  , requestHeaders
  , requestMethod
  , responseLBS
  , responseStream
  )
import System.Timeout (timeout)

-- | The request header that names the protocol version the client speaks.
versionHeader :: HeaderName
versionHeader = "A2A-Version"

-- | The request header that names the extensions the client supports.
extensionsHeader :: HeaderName
extensionsHeader = "A2A-Extensions"

-- | The version and the extensions a request names, read from its headers and its query before any
-- method is dispatched.
data RequestGates = RequestGates
  { gatesVersionHeader :: Maybe Text
  -- ^ The @A2A-Version@ header, when the request carries one.
  , gatesVersionParameter :: Maybe Text
  -- ^ The @A2A-Version@ query parameter, when the request carries one.
  , gatesExtensions :: [Text]
  -- ^ The URIs of the @A2A-Extensions@ header, with the spaces around each URI removed.
  }

-- | What a server needs to answer: the card it publishes, the handler it runs, the store it owns and
-- the paths and bounds it answers within.
data ServerConfig = ServerConfig
  { serverCard :: AgentCard
  -- ^ The agent card served at @\/.well-known\/agent-card.json@.
  , serverHandler :: AgentHandler
  -- ^ The handler called once per incoming message.
  , serverStore :: TaskStore
  -- ^ The store that holds the tasks of the server.
  , serverRpcPath :: Text
  -- ^ The path of the JSON-RPC endpoint, for example @\/rpc@.
  , serverMaxRequestBytes :: Int
  -- ^ The largest request body the server reads; 1 048 576 bytes by default.
  , serverClock :: IO UTCTime
  -- ^ The clock the server reads for status timestamps.
  , serverNewId :: IO Text
  -- ^ How the server makes a task, context or message identifier.
  , serverCardMaxAge :: Int
  -- ^ The @max-age@ of the card in @Cache-Control@, in seconds; 3600 by default.
  }

-- | The agent a server runs: a function from a job to the outcome it reached. The server calls it once
-- per incoming message, in a thread of its own.
data AgentHandler = AgentHandler
  { agentHandle :: AgentJob -> IO AgentOutcome
  -- ^ Handle one message of one task.
  }

-- | One run of the agent: the task and message it handles, the configuration of the request, a way to
-- publish events and a way to observe a cancellation.
data AgentJob = AgentJob
  { jobTask :: Task
  -- ^ The task the message belongs to, as the server has it when the run starts.
  , jobMessage :: Message
  -- ^ The message that started the run.
  , jobConfiguration :: Maybe SendMessageConfiguration
  -- ^ The configuration of the request, or 'Nothing' when it named none.
  , jobEmit :: StreamResponse -> IO ()
  -- ^ Publish a status update or an artifact update to the task and its subscribers.
  , jobCancelled :: IO Bool
  -- ^ Whether the task has been canceled; a handler that honours it ends promptly.
  }

-- | What the handler did with a message. The server turns the outcome into a state and a history: a
-- direct message is answered without a task, and every other outcome ends the run.
data AgentOutcome
  = -- | Answer with a message and create no task.
    OutcomeMessage Message
  | -- | Finish the task, with an optional final message.
    OutcomeCompleted (Maybe Message)
  | -- | Wait for the caller to provide input, with the message that asks for it.
    OutcomeInputRequired Message
  | -- | Wait for the caller to authenticate, with the message that asks for it.
    OutcomeAuthRequired Message
  | -- | Fail the task, with the message that explains why.
    OutcomeFailed Message
  | -- | Reject the task, with the message that explains why.
    OutcomeRejected Message

-- | The bookkeeping of the runs of one task: the lock that lets one run of a task be in flight, the
-- flag a cancellation sets and the signal of the run that is currently in flight.
data Run = Run
  { runLock :: MVar ()
  -- ^ Held while a run of the task is in flight, so a later run waits for it to finish.
  , runCancel :: TVar Bool
  -- ^ Whether the task has been canceled; 'jobCancelled' reads it.
  , runSettled :: TVar (Maybe (TMVar (Maybe Message)))
  -- ^ The settlement signal of the newest run of the task, or 'Nothing' before its first run.
  }

-- | A server ready to answer requests.
data Server = Server
  { serverConfig :: ServerConfig
  -- ^ The configuration the server was built from.
  , serverRuns :: TVar (Map Text Run)
  -- ^ The bookkeeping of one task identifier, kept for the life of the task.
  , serverStreams :: Streams
  -- ^ The subscribers of the events of every task.
  }

-- | Build a server from its configuration.
newServer :: ServerConfig -> IO Server
newServer config = do
  runs <- newTVarIO Map.empty
  streams <- Streams.newStreams
  pure Server {serverConfig = config, serverRuns = runs, serverStreams = streams}

-- | The bookkeeping of a task, made when its first message arrives and kept for the life of the task.
runFor :: Server -> Text -> IO Run
runFor server identifier = do
  fresh <- Run <$> newMVar () <*> newTVarIO False <*> newTVarIO Nothing
  atomically $ do
    runs <- readTVar (serverRuns server)
    case Map.lookup identifier runs of
      Just existing -> pure existing
      Nothing -> do
        writeTVar (serverRuns server) (Map.insert identifier fresh runs)
        pure fresh

-- | Start one run of a task in a thread of its own and return the signal that fills when the run
-- settles. The run waits for an earlier run of the same task to finish before it starts the handler.
startRun :: Server -> Task -> Message -> Maybe SendMessageConfiguration -> IO (TMVar (Maybe Message))
startRun server task incoming configuration = do
  run <- runFor server (taskId task)
  runSettledSignal <- newEmptyTMVarIO
  atomically (writeTVar (runSettled run) (Just runSettledSignal))
  let config = serverConfig server
  _ <- forkIO $
    withMVar (runLock run) $ \_ ->
      ( do
          -- The flag starts false with the run and is only raised by a cancellation. A canceled
          -- task is terminal, so no later run of the same task reuses a raised flag.
          current <- moveToWorking server task
          let job =
                AgentJob
                  { jobTask = current
                  , jobMessage = incoming
                  , jobConfiguration = configuration
                  , jobEmit = emitEvent server runSettledSignal current
                  , jobCancelled = readTVarIO (runCancel run)
                  }
          outcome <- try (agentHandle (serverHandler config) job)
          case outcome of
            Left exception -> applyFailure server runSettledSignal task exception
            Right result -> applyOutcome server runSettledSignal task result
      )
        `finally` atomically (tryPutTMVar runSettledSignal Nothing)
  pure runSettledSignal

-- | Move a task to 'TaskWorking' just before its run starts the handler.
moveToWorking :: Server -> Task -> IO Task
moveToWorking server task = do
  stored <- taskStoreGet store (taskId task)
  case stored of
    Just current
      | not (isTerminal (statusState (taskStatus current))) -> do
          timestamp <- serverClock config
          let working = current {taskStatus = TaskStatus TaskWorking Nothing (Just timestamp)}
          taskStorePut store working
          pure working
    Just current -> pure current
    Nothing -> pure task
  where
    config = serverConfig server
    store = serverStore config

-- | Apply an event the handler publishes: a status update becomes the task status and appends its
-- message to the history, an artifact update joins the task artifacts, and an event that arrives
-- after the task reached a terminal state is dropped.
emitEvent :: Server -> TMVar (Maybe Message) -> Task -> StreamResponse -> IO ()
emitEvent server settled task = \case
  StreamStatusUpdate event -> do
    stored <- taskStoreGet store (taskId task)
    case stored of
      Just current
        | not (isTerminal (statusState (taskStatus current))) -> do
            timestamp <- serverClock config
            let eventStatus = statusUpdateStatus event
                publishedStatus = eventStatus {statusTimestamp = Just timestamp}
                published = fmap (attachToTask (taskId current) (taskContextId current)) (statusMessage eventStatus)
                history = fromMaybe [] (taskHistory current)
                updated =
                  current
                    { taskStatus = publishedStatus
                    , taskHistory = maybe (taskHistory current) (\message -> Just (history <> [message])) published
                    }
            taskStorePut store updated
            Streams.publish (serverStreams server) (taskId current) (StreamStatusUpdate (event {statusUpdateStatus = publishedStatus}))
            when (isTerminal (statusState publishedStatus)) (Streams.close (serverStreams server) (taskId current))
            signalSettled settled updated
      _ -> pure ()
  StreamArtifactUpdate event -> do
    stored <- taskStoreGet store (taskId task)
    case stored of
      Just current
        | not (isTerminal (statusState (taskStatus current))) -> do
            let artifacts = fromMaybe [] (taskArtifacts current)
                updated =
                  current
                    { taskArtifacts =
                        Just (mergeArtifact (artifactUpdateAppend event) (artifactUpdateArtifact event) artifacts)
                    }
            taskStorePut store updated
            Streams.publish (serverStreams server) (taskId current) (StreamArtifactUpdate event)
      _ -> pure ()
  _ -> pure ()
  where
    config = serverConfig server
    store = serverStore config

-- | Fill the settlement signal of a run when its task has reached a terminal or an interrupted state.
signalSettled :: TMVar (Maybe Message) -> Task -> IO ()
signalSettled settled task
  | isTerminal state || isInterrupted state = void (atomically (tryPutTMVar settled Nothing))
  | otherwise = pure ()
  where
    state = statusState (taskStatus task)

-- | Add an artifact to the artifacts of a task, appending its parts to the artifact of the same
-- identifier when the event asks for it.
mergeArtifact :: Bool -> Artifact -> [Artifact] -> [Artifact]
mergeArtifact append artifact artifacts =
  case break ((== artifactId artifact) . artifactId) artifacts of
    (_, []) -> artifacts <> [artifact]
    (before, existing : after)
      | append ->
          before <> [existing {artifactParts = artifactParts existing <> artifactParts artifact}] <> after
      | otherwise -> before <> [artifact] <> after

-- | Apply the outcome the handler returned, unless a terminal state was published first.
applyOutcome :: Server -> TMVar (Maybe Message) -> Task -> AgentOutcome -> IO ()
applyOutcome server settled task = \case
  OutcomeMessage message -> do
    Streams.publish (serverStreams server) (taskId task) (StreamMessage message)
    Streams.close (serverStreams server) (taskId task)
    void (taskStoreDelete store (taskId task))
    void (atomically (tryPutTMVar settled (Just message)))
  OutcomeCompleted message -> settle TaskCompleted message
  OutcomeInputRequired message -> settle TaskInputRequired (Just message)
  OutcomeAuthRequired message -> settle TaskAuthRequired (Just message)
  OutcomeFailed message -> settle TaskFailed (Just message)
  OutcomeRejected message -> settle TaskRejected (Just message)
  where
    config = serverConfig server
    store = serverStore config
    settle state message = do
      timestamp <- serverClock config
      putStatus server task state message timestamp
      void (atomically (tryPutTMVar settled Nothing))

-- | End a task in 'TaskFailed' with a status message that carries the text of the exception.
applyFailure :: Server -> TMVar (Maybe Message) -> Task -> SomeException -> IO ()
applyFailure server settled task exception = do
  timestamp <- serverClock (serverConfig server)
  let message = failureMessage task (T.pack (displayException exception))
  putStatus server task TaskFailed (Just message) timestamp
  void (atomically (tryPutTMVar settled Nothing))

-- | Write a state and an optional message to a task, appending the message to its history, unless the
-- task already reached a terminal state.
putStatus :: Server -> Task -> TaskState -> Maybe Message -> UTCTime -> IO ()
putStatus server task state message timestamp = do
  stored <- taskStoreGet store (taskId task)
  case stored of
    Just current
      | not (isTerminal (statusState (taskStatus current))) -> do
          let attached = fmap (attachToTask (taskId current) (taskContextId current)) message
              history = fromMaybe [] (taskHistory current)
              status = TaskStatus state attached (Just timestamp)
              updated =
                current
                  { taskStatus = status
                  , taskHistory = maybe (taskHistory current) (\published -> Just (history <> [published])) attached
                  }
              event =
                TaskStatusUpdateEvent
                  { statusUpdateTaskId = taskId current
                  , statusUpdateContextId = fromMaybe "" (taskContextId current)
                  , statusUpdateStatus = status
                  , statusUpdateMetadata = Nothing
                  }
          taskStorePut store updated
          Streams.publish (serverStreams server) (taskId current) (StreamStatusUpdate event)
          when (isTerminal state) (Streams.close (serverStreams server) (taskId current))
    _ -> pure ()
  where
    store = serverStore (serverConfig server)

-- | The status message of a task that failed because its handler raised an exception.
failureMessage :: Task -> Text -> Message
failureMessage task text =
  Message
    { messageId = "failure-" <> taskId task
    , messageContextId = taskContextId task
    , messageTaskId = Just (taskId task)
    , messageRole = RoleAgent
    , messageParts = [textPart text]
    , messageMetadata = Nothing
    , messageExtensions = []
    , messageReferenceTaskIds = []
    }

-- | A message with the task and the context identifiers of the task it belongs to.
attachToTask :: Text -> Maybe Text -> Message -> Message
attachToTask identifier context message =
  message
    { messageTaskId = Just identifier
    , messageContextId = maybe (messageContextId message) Just context
    }

-- | Find or make the task an incoming message belongs to: a message that names a task continues it,
-- and one that names no task opens a new task, in its context when it names one.
resolveIncoming :: Server -> Message -> IO (Either RpcError (Task, Message))
resolveIncoming server message =
  case messageTaskId message of
    Just identifier -> do
      found <- taskStoreGet store identifier
      case found of
        Nothing -> pure (Left (taskNotFound identifier))
        Just task
          | contextMismatch task ->
              pure (Left (invalidParams "message.contextId" "the context identifier does not match the task"))
          | isTerminal (statusState (taskStatus task)) ->
              pure
                ( Left
                    ( rpcErrorWith
                        UnsupportedOperationError
                        (standardMessage UnsupportedOperationError)
                        [("taskId", String identifier)]
                    )
                )
          | otherwise -> do
              let (continued, incoming) = continue task
              taskStorePut store continued
              pure (Right (continued, incoming))
    Nothing -> do
      identifier <- serverNewId config
      context <- case messageContextId message of
        Just contextId -> pure contextId
        Nothing -> serverNewId config
      timestamp <- serverClock config
      let incoming = attachToTask identifier (Just context) message
          task = newTask identifier context timestamp incoming
      taskStorePut store task
      pure (Right (task, incoming))
  where
    config = serverConfig server
    store = serverStore config
    contextMismatch task = case (messageContextId message, taskContextId task) of
      (Just incomingContext, Just taskContext) -> incomingContext /= taskContext
      _ -> False
    continue task =
      let incoming = attachToTask (taskId task) (taskContextId task) message
          history = fromMaybe [] (taskHistory task)
       in (task {taskHistory = Just (history <> [incoming])}, incoming)

-- | The error of a message that names a task the server does not hold.
taskNotFound :: Text -> RpcError
taskNotFound identifier =
  rpcErrorWith TaskNotFoundError (standardMessage TaskNotFoundError) [("taskId", String identifier)]

-- | A task that has just been submitted, with the incoming message as its first history entry.
newTask :: Text -> Text -> UTCTime -> Message -> Task
newTask identifier context timestamp message =
  Task
    { taskId = identifier
    , taskContextId = Just context
    , taskStatus = TaskStatus TaskSubmitted Nothing (Just timestamp)
    , taskArtifacts = Nothing
    , taskHistory = Just [message]
    , taskMetadata = Nothing
    }

-- | The WAI application of a server: the card route, the JSON-RPC path and the refusals of everything
-- else.
serverApplication :: Server -> Application
serverApplication server request respond
  | rawPathInfo request == cardPath = respond cardResponse
  | rawPathInfo request == rpcPath = rpcEndpoint
  | otherwise = respond (responseLBS status404 [] "")
  where
    config = serverConfig server
    card = serverCard config
    cardPath = "/.well-known/agent-card.json"
    rpcPath = encodeUtf8 (serverRpcPath config)
    etag = quote (encodeUtf8 (cardVersion card))
    cacheControl = "max-age=" <> BC.pack (show (serverCardMaxAge config))

    cardResponse
      | requestMethod request /= methodGet = responseLBS status405 [] ""
      | conditional = responseLBS status304 [etagHeader, cacheHeader] ""
      | otherwise =
          responseLBS
            status200
            (contentTypeHeader : etagHeader : cacheHeader : [])
            (encode card)

    conditional = case lookup hIfNoneMatch (requestHeaders request) of
      Nothing -> False
      Just received -> matches etag received

    etagHeader = (hETag, etag)
    cacheHeader = (hCacheControl, cacheControl)
    contentTypeHeader = (hContentType, "application/json")

    rpcEndpoint
      | requestMethod request == methodPost = rpcRoute server request >>= respond
      | otherwise = respond (responseLBS status405 [] "")

-- | What the JSON-RPC route answers with: one JSON document, or an event stream.
data RpcAnswer
  = -- | One JSON-RPC answer.
    JsonAnswer RpcResponse
  | -- | An event stream: the identifier of the call, the mode of the stream, its subscriber and the
    -- task the stream begins with.
    StreamAnswer Value StreamMode Subscriber Task

-- | The events a stream sends before the events the registry publishes. A send first decides whether
-- the agent answered with a task or with a direct message; a subscription always begins with the
-- current task.
data StreamMode
  = -- | A stream of a send: the task, or the single message of a direct answer.
    SendStream
  | -- | A stream of a subscription: the current task, then the updates that follow.
    SubscribeStream

-- | The JSON-RPC route: read a body no larger than the configured bound and answer it with one
-- JSON-RPC object or with an event stream. A body above the bound is refused with 413 before it is
-- read.
rpcRoute :: Server -> Request -> IO Response
rpcRoute server request = do
  body <- readRequestBytes (serverMaxRequestBytes (serverConfig server)) request
  case body of
    Nothing -> pure (responseLBS status413 [] "")
    Just bytes -> do
      answer <- answerBody server (requestGates request) bytes
      pure (answerResponse answer)

-- | The WAI response of an answer: a JSON document, or an event stream whose every event is one
-- JSON-RPC answer.
answerResponse :: RpcAnswer -> Response
answerResponse = \case
  JsonAnswer answer ->
    responseLBS status200 [(hContentType, "application/json")] (encode answer)
  StreamAnswer identifier mode subscriber task ->
    responseStream
      status200
      [(hContentType, "text/event-stream")]
      (streamBody identifier mode subscriber task)

-- | Write the events of a stream, one @data:@ field each, in the order they were generated, and stop
-- when the registry closes the subscriber. A send begins with the task unless the agent answered
-- with a direct message, in which case the message is the only event.
streamBody :: Value -> StreamMode -> Subscriber -> Task -> (Builder -> IO ()) -> IO () -> IO ()
streamBody identifier mode subscriber task send flush =
  (case mode of
     SubscribeStream -> emit (StreamTask task) >> consume
     SendStream -> do
       first <- Streams.nextEvent subscriber
       case first of
         Just (StreamMessage message) -> emit (StreamMessage message)
         Just event -> emit (StreamTask task) >> emit event >> consume
         Nothing -> emit (StreamTask task))
    `finally` Streams.unsubscribe subscriber
  where
    emit event = do
      send (encodeEvent (encode (RpcResult identifier (toJSON event))))
      flush

    consume = Streams.nextEvent subscriber >>= \case
      Nothing -> pure ()
      Just event -> emit event >> consume

-- | Read the version and the extensions a request names, from its headers and its query.
requestGates :: Request -> RequestGates
requestGates request =
  RequestGates
    { gatesVersionHeader = headerText versionHeader request
    , gatesVersionParameter =
        listToMaybe
          [ text
          | (name, Just value) <- queryString request
          , name == "A2A-Version"
          , Just text <- [decodeText value]
          ]
    , gatesExtensions =
        concatMap
          splitExtensions
          [value | (name, value) <- requestHeaders request, name == extensionsHeader]
    }
  where
    headerText name = (>>= decodeText) . lookup name . requestHeaders

    decodeText = either (const Nothing) Just . decodeUtf8'

    splitExtensions =
      filter (not . T.null) . map T.strip . T.splitOn "," . decodeUtf8With lenientDecode

-- | Read at most that many bytes of the request body; 'Nothing' when the body is larger. A known
-- content length above the bound is refused before a byte is read.
readRequestBytes :: Int -> Request -> IO (Maybe ByteString)
readRequestBytes limit request
  | knownLength > fromIntegral limit = pure Nothing
  | otherwise = go [] 0
  where
    knownLength = case requestBodyLength request of
      KnownLength lengthValue -> lengthValue
      ChunkedBody -> 0

    go chunks total = do
      chunk <- getRequestBodyChunk request
      if BC.null chunk
        then pure (Just (BC.concat (reverse chunks)))
        else
          let total' = total + BC.length chunk
           in if total' > limit
                then pure Nothing
                else go (chunk : chunks) total'

-- | Read a body as a JSON-RPC request and answer it, or answer what is wrong with it.
answerBody :: Server -> RequestGates -> ByteString -> IO RpcAnswer
answerBody server gates bytes =
  case eitherDecodeStrict' bytes :: Either String Value of
    Left _ -> pure (JsonAnswer (failureResponse Null JsonParseError))
    Right value -> answerValue server gates value

-- | Answer one decoded JSON value: the version and the extensions are checked before the JSON-RPC
-- envelope and the method, and an object that is not a JSON-RPC 2.0 request is refused.
answerValue :: Server -> RequestGates -> Value -> IO RpcAnswer
answerValue server gates = \case
  Object object -> do
    let identifier = fromMaybe Null (KM.lookup "id" object)
    case negotiate (gatesVersionHeader gates) (gatesVersionParameter gates) of
      Left failure -> pure (JsonAnswer (failureResponse identifier failure))
      Right _ -> answerCall server gates identifier object
  _ -> pure (JsonAnswer (failureResponse Null InvalidRequestError))

-- | Answer a JSON-RPC 2.0 object: the required extensions are checked, then the method must be a
-- text, and dispatch decides the rest.
answerCall :: Server -> RequestGates -> Value -> KM.KeyMap Value -> IO RpcAnswer
answerCall server gates identifier object =
  case KM.lookup "jsonrpc" object of
    Just (String "2.0") ->
      case missingRequiredExtension (serverCard (serverConfig server)) (gatesExtensions gates) of
        Just _ -> pure (JsonAnswer (failureResponse identifier ExtensionSupportRequiredError))
        Nothing -> case KM.lookup "method" object of
          Just (String method) -> dispatch server identifier method (KM.lookup "params" object)
          _ -> pure (JsonAnswer (failureResponse identifier InvalidRequestError))
    _ -> pure (JsonAnswer (failureResponse identifier InvalidRequestError))

-- | The first required extension of the card that the request does not name, when there is one.
missingRequiredExtension :: AgentCard -> [Text] -> Maybe Text
missingRequiredExtension card announced =
  listToMaybe
    [ extensionUri extension
    | extension <- capabilityExtensions (cardCapabilities card)
    , extensionRequired extension
    , extensionUri extension `notElem` announced
    ]

-- | Dispatch a method: the capability of the card is checked before the parameters are read, and an
-- unknown method answers before any parameter is read at all.
dispatch :: Server -> Value -> Text -> Maybe Value -> IO RpcAnswer
dispatch server identifier method params = case method of
  "CreateTaskPushNotificationConfig" -> pushNotification
  "GetTaskPushNotificationConfig" -> pushNotification
  "ListTaskPushNotificationConfigs" -> pushNotification
  "DeleteTaskPushNotificationConfig" -> pushNotification
  "GetExtendedAgentCard" -> extendedAgentCard
  "GetTask" -> JsonAnswer <$> handleGetTask server identifier params
  "SendMessage" -> JsonAnswer <$> handleSendMessage server identifier params
  "SendStreamingMessage" -> streaming (handleSendStreaming server identifier params)
  "ListTasks" -> JsonAnswer <$> handleListTasks server identifier params
  "CancelTask" -> JsonAnswer <$> handleCancelTask server identifier params
  "SubscribeToTask" -> streaming (handleSubscribe server identifier params)
  _ -> pure (JsonAnswer (failureResponse identifier MethodNotFoundError))
  where
    capabilities = cardCapabilities (serverCard (serverConfig server))

    pushNotification = pure (JsonAnswer (failureResponse identifier PushNotificationNotSupportedError))

    streaming action
      | capabilityStreaming capabilities == Just True = action
      | otherwise = pure (JsonAnswer (failureResponse identifier UnsupportedOperationError))

    extendedAgentCard
      | capabilityExtendedAgentCard capabilities == Just True =
          pure (JsonAnswer (failureResponse identifier ExtendedAgentCardNotConfiguredError))
      | otherwise = pure (JsonAnswer (failureResponse identifier UnsupportedOperationError))

-- | Answer @SendMessage@: open or continue the task, start its run in its own thread, and answer with
-- the task once the run settles or, when the request asks to return immediately, as soon as the task
-- exists. A handler that answers with a direct message leaves no task in the store and its message is
-- the answer, whether or not the request asked to return immediately.
handleSendMessage :: Server -> Value -> Maybe Value -> IO RpcResponse
handleSendMessage server identifier params =
  case validateParams @SendMessageRequest "message" params of
    Left failure -> pure (RpcFailure identifier failure)
    Right request -> do
      resolved <- resolveIncoming server (sendMessage request)
      case resolved of
        Left failure -> pure (RpcFailure identifier failure)
        Right (task, incoming) -> do
          runSettledSignal <- startRun server task incoming (sendConfiguration request)
          let historyLength = configurationHistoryLength =<< sendConfiguration request
          if returnImmediately (sendConfiguration request)
            then answerImmediately server identifier historyLength task runSettledSignal
            else answerSettled server identifier historyLength task runSettledSignal

-- | Answer @SendStreamingMessage@: open or continue the task, subscribe to its events before the run
-- starts, and answer with a stream that begins with the task, or with the single message of a direct
-- answer, and closes when the task reaches a terminal state.
handleSendStreaming :: Server -> Value -> Maybe Value -> IO RpcAnswer
handleSendStreaming server identifier params =
  case validateParams @SendMessageRequest "message" params of
    Left failure -> pure (JsonAnswer (RpcFailure identifier failure))
    Right request -> do
      resolved <- resolveIncoming server (sendMessage request)
      case resolved of
        Left failure -> pure (JsonAnswer (RpcFailure identifier failure))
        Right (task, incoming) -> do
          subscriber <- Streams.subscribe (serverStreams server) (taskId task)
          _ <- startRun server task incoming (sendConfiguration request)
          let historyLength = configurationHistoryLength =<< sendConfiguration request
              first = trimTask historyLength True task
          pure (StreamAnswer identifier SendStream subscriber first)

-- | Answer @SubscribeToTask@: refuse a task the server does not hold with @-32001@ and a task in a
-- terminal state with @-32004@, both as one JSON answer; otherwise subscribe and answer with a stream
-- that begins with the current task.
handleSubscribe :: Server -> Value -> Maybe Value -> IO RpcAnswer
handleSubscribe server identifier params =
  case validateParams @SubscribeToTaskRequest "id" params of
    Left failure -> pure (JsonAnswer (RpcFailure identifier failure))
    Right request -> do
      let wanted = subscribeTaskId request
      found <- taskStoreGet store wanted
      case found of
        Nothing -> pure (JsonAnswer (taskError TaskNotFoundError identifier wanted))
        Just task
          | isTerminal (statusState (taskStatus task)) ->
              pure (JsonAnswer (taskError UnsupportedOperationError identifier wanted))
          | otherwise -> do
              subscriber <- Streams.subscribe (serverStreams server) wanted
              confirmed <- taskStoreGet store wanted
              case confirmed of
                Nothing -> refuse subscriber (taskError TaskNotFoundError identifier wanted)
                Just current
                  | isTerminal (statusState (taskStatus current)) ->
                      refuse subscriber (taskError UnsupportedOperationError identifier wanted)
                  | otherwise ->
                      pure (StreamAnswer identifier SubscribeStream subscriber current)
  where
    store = serverStore (serverConfig server)
    refuse subscriber failure = do
      Streams.unsubscribe subscriber
      pure (JsonAnswer failure)

-- | The error of a subscription or of a task identifier the server does not hold, with the task
-- identifier as its metadata.
taskError :: A2AError -> Value -> Text -> RpcResponse
taskError failure identifier taskIdentifier =
  RpcFailure identifier (rpcErrorWith failure (standardMessage failure) [("taskId", String taskIdentifier)])

-- | Whether a send asks the server to answer as soon as the task exists.
returnImmediately :: Maybe SendMessageConfiguration -> Bool
returnImmediately = maybe False configurationReturnImmediately

-- | Answer a blocking send once its run reaches a terminal or an interrupted state. A direct message
-- replaces the task and is the answer.
answerSettled :: Server -> Value -> Maybe Int -> Task -> TMVar (Maybe Message) -> IO RpcResponse
answerSettled server identifier historyLength task runSettledSignal = do
  settled <- atomically (takeTMVar runSettledSignal)
  case settled of
    Just message -> pure (RpcResult identifier (toJSON (ResponseMessage message)))
    Nothing -> answerStoredTask server identifier historyLength task

-- | Answer a send that returns immediately with the task as it stands, or with the direct message when
-- the handler answers without a task. A short window lets a direct answer settle before the task is
-- read, so the flag has no effect on it.
answerImmediately :: Server -> Value -> Maybe Int -> Task -> TMVar (Maybe Message) -> IO RpcResponse
answerImmediately server identifier historyLength task runSettledSignal = do
  settled <- timeout directAnswerWindow (atomically (takeTMVar runSettledSignal))
  case settled of
    Just (Just message) -> pure (RpcResult identifier (toJSON (ResponseMessage message)))
    Just Nothing -> answerStoredTask server identifier historyLength task
    Nothing -> do
      stored <- taskStoreGet (serverStore (serverConfig server)) (taskId task)
      case stored of
        Just current ->
          pure (RpcResult identifier (toJSON (ResponseTask (trimTask historyLength True current))))
        Nothing -> do
          direct <- atomically (takeTMVar runSettledSignal)
          case direct of
            Just message -> pure (RpcResult identifier (toJSON (ResponseMessage message)))
            Nothing -> pure (failureResponse identifier InternalError)

-- | How long a send that returns immediately waits for a direct answer before it answers with the task,
-- in microseconds.
directAnswerWindow :: Int
directAnswerWindow = 5000

-- | Answer with the task as the store now holds it, trimmed to the history the request asks for.
answerStoredTask :: Server -> Value -> Maybe Int -> Task -> IO RpcResponse
answerStoredTask server identifier historyLength task = do
  finished <- taskStoreGet (serverStore (serverConfig server)) (taskId task)
  case finished of
    Nothing -> pure (failureResponse identifier InternalError)
    Just stored ->
      pure (RpcResult identifier (toJSON (ResponseTask (trimTask historyLength True stored))))

-- | Answer @GetTask@: read the task from the store, or say that the store holds no such task.
handleGetTask :: Server -> Value -> Maybe Value -> IO RpcResponse
handleGetTask server identifier params =
  case validateParams @GetTaskRequest "id" params of
    Left failure -> pure (RpcFailure identifier failure)
    Right request -> do
      found <- taskStoreGet (serverStore (serverConfig server)) (getTaskId request)
      case found of
        Nothing ->
          pure
            ( RpcFailure
                identifier
                ( rpcErrorWith
                    TaskNotFoundError
                    (standardMessage TaskNotFoundError)
                    [("taskId", String (getTaskId request))]
                )
            )
        Just task ->
          pure (RpcResult identifier (toJSON (trimTask (getTaskHistoryLength request) True task)))

-- | The page size of a listing when the request names none.
defaultListPageSize :: Int
defaultListPageSize = 50

-- | Answer @ListTasks@: read one page of the tasks that match the context, the state and the status
-- timestamp of the request, then trim each task to the artifacts and the history the caller asked
-- for. A page size or a page token the store refuses is an invalid-parameters error.
handleListTasks :: Server -> Value -> Maybe Value -> IO RpcResponse
handleListTasks server identifier params =
  case validateParams @ListTasksRequest "params" params of
    Left failure -> pure (RpcFailure identifier failure)
    Right request -> do
      let pageSize = fromMaybe defaultListPageSize (listPageSize request)
          filterValue =
            TaskFilter
              { filterContextId = listContextId request
              , filterState = listStatus request
              , filterStatusTimestampAfter = listStatusTimestampAfter request
              }
          trim task = trimTask (listHistoryLength request) (listIncludeArtifacts request) task
      listed <-
        taskStoreList
          (serverStore (serverConfig server))
          filterValue
          pageSize
          (listPageToken request)
      case listed of
        Left problem -> pure (RpcFailure identifier (storeError problem))
        Right page ->
          pure
            ( RpcResult
                identifier
                ( toJSON
                    ListTasksResponse
                      { listTasks = map trim (pageTasks page)
                      , listNextPageToken = pageNextToken page
                      , listResponsePageSize = pageSize
                      , listTotalSize = pageTotalSize page
                      }
                )
            )

-- | The invalid-parameters error a task-store refusal becomes: a page size outside the range names
-- @pageSize@ and a token the store did not issue names @pageToken@.
storeError :: TaskStoreError -> RpcError
storeError = \case
  TaskPageSizeOutOfRange size ->
    invalidParams
      "pageSize"
      ("the page size must be between 1 and 100, not " <> T.pack (show size))
  TaskBadPageToken _ ->
    invalidParams "pageToken" "the page token was not issued by this server"

-- | Answer @CancelTask@: a task the server does not hold is @-32001@, a task in a terminal state is
-- @-32002@, and a live task is moved to 'TaskCanceled', published to its subscribers and reported
-- to its running handler.
handleCancelTask :: Server -> Value -> Maybe Value -> IO RpcResponse
handleCancelTask server identifier params =
  case validateParams @CancelTaskRequest "id" params of
    Left failure -> pure (RpcFailure identifier failure)
    Right request -> do
      found <- taskStoreGet store (cancelTaskId request)
      case found of
        Nothing -> pure (taskError TaskNotFoundError identifier (cancelTaskId request))
        Just task
          | isTerminal (statusState (taskStatus task)) ->
              pure (taskError TaskNotCancelableError identifier (cancelTaskId request))
          | otherwise -> do
              canceled <- cancelTask server task
              pure (RpcResult identifier (toJSON canceled))
  where
    store = serverStore (serverConfig server)

-- | Move a live task to 'TaskCanceled', publish the new status to its subscribers, close its stream
-- and tell its run that it has been canceled, so a handler that reads 'jobCancelled' can stop.
cancelTask :: Server -> Task -> IO Task
cancelTask server task = do
  run <- runFor server (taskId task)
  atomically (writeTVar (runCancel run) True)
  timestamp <- serverClock config
  let status = TaskStatus TaskCanceled Nothing (Just timestamp)
      updated = task {taskStatus = status}
      event =
        TaskStatusUpdateEvent
          { statusUpdateTaskId = taskId task
          , statusUpdateContextId = fromMaybe "" (taskContextId task)
          , statusUpdateStatus = status
          , statusUpdateMetadata = Nothing
          }
  taskStorePut store updated
  Streams.publish (serverStreams server) (taskId task) (StreamStatusUpdate event)
  Streams.close (serverStreams server) (taskId task)
  settled <- readTVarIO (runSettled run)
  case settled of
    Just signal -> void (atomically (tryPutTMVar signal Nothing))
    Nothing -> pure ()
  pure updated
  where
    config = serverConfig server
    store = serverStore config

-- | Decode the parameters of a method, naming the field that could not be read.
validateParams :: (FromJSON a) => Text -> Maybe Value -> Either RpcError a
validateParams field params = case params of
  Nothing -> Left (invalidParams field "the parameter object is required")
  Just value -> case fromJSON value of
    Error _ -> Left (invalidParams field "the parameter is missing or invalid")
    Success decoded -> Right decoded

-- | A failed answer that carries the standard message of the error.
failureResponse :: Value -> A2AError -> RpcResponse
failureResponse identifier failure =
  RpcFailure identifier (rpcError failure (standardMessage failure))

-- | A quoted entity tag, as the @ETag@ header carries it.
quote :: ByteString -> ByteString
quote value = "\"" <> value <> "\""

-- | Whether an @If-None-Match@ header names the entity tag, either alone, in a comma-separated list
-- or by the wildcard @*@.
matches :: ByteString -> ByteString -> Bool
matches etag received =
  BC.strip received == "*" || etag `elem` map BC.strip (BC.split ',' received)
