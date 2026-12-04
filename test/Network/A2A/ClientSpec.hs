-- | The tests of the client of the Agent2Agent (A2A) protocol.
module Network.A2A.ClientSpec (spec) where

import Control.Concurrent (newEmptyMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async (async, cancel, wait)
import Control.Exception (finally)
import Data.Aeson (ToJSON, Value (..), eitherDecode, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Builder (byteString)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Network.A2A.Client
  ( Client
  , ClientError (..)
  , cancelTask
  , clientFromCard
  , fetchAgentCard
  , getTask
  , listTasks
  , newClient
  , sendMessage
  , sendStreamingMessage
  , subscribeToTask
  , withClientHeaders
  )
import Network.A2A.JsonRpc (A2AError (..), RpcError (..), RpcResponse (..), errorOf, rpcErrorCode)
import Network.A2A.Server
  ( AgentHandler (..)
  , AgentJob (..)
  , AgentOutcome (..)
  , ServerConfig (..)
  , newServer
  , serverApplication
  )
import Network.A2A.TaskStore (TaskStore, newMemoryTaskStore, taskStorePut)
import Network.A2A.Types
  ( AgentCapabilities (..)
  , AgentCard (..)
  , AgentInterface (..)
  , Artifact (artifactId)
  , ListTasksRequest (listPageSize, listPageToken, listStatus)
  , ListTasksResponse (ListTasksResponse)
  , Message (..)
  , Role (..)
  , SendMessageConfiguration (configurationReturnImmediately)
  , SendMessageRequest (sendConfiguration)
  , SendMessageResponse (ResponseMessage, ResponseTask)
  , StreamResponse (..)
  , Task (..)
  , TaskArtifactUpdateEvent (..)
  , TaskState (..)
  , TaskStatus (..)
  , TaskStatusUpdateEvent (..)
  , artifactOf
  , defaultConfiguration
  , defaultListTasksRequest
  , messageText
  , newId
  , newMessage
  , noCapabilities
  , sendRequest
  , textPart
  )
import Network.HTTP.Client (Manager, defaultManagerSettings, newManager)
import Network.HTTP.Types.Header (HeaderName, hContentType)
import Network.HTTP.Types.Status (status200, status401, statusCode)
import Network.Wai
  ( Application
  , Request (..)
  , RequestBodyLength (KnownLength)
  , Response
  , responseLBS
  , responseStream
  , setRequestBodyChunks
  , strictRequestBody
  )
import Network.Wai.Handler.Warp
  ( defaultSettings
  , openFreePort
  , runSettingsSocket
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

-- | The request header that names the protocol version the client speaks.
versionHeader :: HeaderName
versionHeader = "A2A-Version"

-- | A card with the given interfaces, streaming supported and the rest of its fields filled in.
testCard :: [AgentInterface] -> AgentCard
testCard interfaces =
  AgentCard
    { cardName = "Recipe Agent"
    , cardDescription = "An agent that suggests recipes"
    , cardSupportedInterfaces = interfaces
    , cardProvider = Nothing
    , cardVersion = "1.0.0"
    , cardDocumentationUrl = Nothing
    , cardCapabilities = noCapabilities {capabilityStreaming = Just True}
    , cardSecuritySchemes = Nothing
    , cardSecurityRequirements = []
    , cardDefaultInputModes = ["text/plain"]
    , cardDefaultOutputModes = ["text/plain"]
    , cardSkills = []
    , cardSignatures = []
    , cardIconUrl = Nothing
    }

-- | A card that declares no streaming.
cardWithoutStreaming :: [AgentInterface] -> AgentCard
cardWithoutStreaming interfaces =
  (testCard interfaces) {cardCapabilities = noCapabilities}

-- | An interface on the path @\/rpc@; the test server turns it into the URL of its own port.
rpcInterface :: Maybe Text -> AgentInterface
rpcInterface tenant = AgentInterface "/rpc" "JSONRPC" tenant "1.0"

-- | A GRPC interface, which the client cannot speak.
grpcInterface :: AgentInterface
grpcInterface = AgentInterface "https://example.test/grpc" "GRPC" Nothing "1.0"

-- | A JSONRPC interface at an absolute URL and a protocol version.
jsonRpcInterface :: Text -> AgentInterface
jsonRpcInterface version = AgentInterface "https://example.test/rpc" "JSONRPC" Nothing version

-- | Run an action against an application on a port the operating system chose, with a manager and
-- the base URL of the application.
withWarpApp :: (String -> IO Application) -> (Manager -> Text -> IO a) -> IO a
withWarpApp makeApp action = do
  (port, socket) <- openFreePort
  let baseString = "http://127.0.0.1:" <> show port
  app <- makeApp baseString
  running <- async (runSettingsSocket defaultSettings socket app)
  manager <- newManager defaultManagerSettings
  action manager (T.pack baseString) `finally` cancel running

-- | Run an action against the library's server, whose card names the loopback URL of its own port.
withServer :: AgentCard -> (Manager -> Text -> IO a) -> IO a
withServer card = withWarpApp (serverApp card)

-- | Run an action against the library's server, recording the body of every JSON-RPC request.
withCapturingServer :: IORef (Maybe LBS.ByteString) -> AgentCard -> (Manager -> Text -> IO a) -> IO a
withCapturingServer capture card =
  withWarpApp (\base -> captureBodies capture <$> serverApp card base)

-- | Run an action against the library's server, recording the headers of every JSON-RPC request.
withHeaderRecordingServer :: IORef [[(HeaderName, BS.ByteString)]] -> AgentCard -> (Manager -> Text -> IO a) -> IO a
withHeaderRecordingServer seen card =
  withWarpApp (\base -> recordHeaders seen <$> serverApp card base)

-- | Record the headers of every request to the JSON-RPC path and then replay it to the application.
recordHeaders :: IORef [[(HeaderName, BS.ByteString)]] -> Application -> Application
recordHeaders seen application request respond
  | rawPathInfo request == "/rpc" = do
      atomicModifyIORef' seen (\requests -> (requestHeaders request : requests, ()))
      application request respond
  | otherwise = application request respond

-- | An application that answers every request with one fixed response.
fixedApplication :: Response -> Application
fixedApplication response _ respond = respond response

-- | Run an action against a server that answers every request with one fixed response.
withFixedApplication :: Response -> (Manager -> Text -> IO a) -> IO a
withFixedApplication response =
  withWarpApp (\_ -> pure (fixedApplication response))

-- | A JSON answer of the protocol.
jsonResponse :: (ToJSON a) => a -> Response
jsonResponse value = responseLBS status200 [(hContentType, "application/json")] (encode value)

-- | A client of a fake server whose JSON-RPC interface is on the path @\/rpc@.
fakeClient :: Manager -> Text -> IO Client
fakeClient manager base =
  expectClient
    ( clientFromCard
        manager
        (testCard [AgentInterface (base <> "/rpc") "JSONRPC" Nothing "1.0"])
    )

-- | A handler that completes every task without a final message.
completingHandler :: AgentHandler
completingHandler = AgentHandler (\_ -> pure (OutcomeCompleted Nothing))

-- | The application of the library's server, with the default completing handler.
serverApp :: AgentCard -> String -> IO Application
serverApp = serverAppWith completingHandler

-- | The application of the library's server with a handler.
serverAppWith :: AgentHandler -> AgentCard -> String -> IO Application
serverAppWith handler card base = do
  store <- newMemoryTaskStore
  serverAppWithStore handler store card base

-- | The application of the library's server with a handler and a store, with the relative interface
-- paths resolved against the port the server listens on.
serverAppWithStore :: AgentHandler -> TaskStore -> AgentCard -> String -> IO Application
serverAppWithStore handler store card base = do
  let served =
        card
          { cardSupportedInterfaces =
              map (resolveInterface base) (cardSupportedInterfaces card)
          }
      config =
        ServerConfig
          { serverCard = served
          , serverHandler = handler
          , serverStore = store
          , serverRpcPath = "/rpc"
          , serverMaxRequestBytes = 1048576
          , serverClock = getCurrentTime
          , serverNewId = newId
          , serverCardMaxAge = 3600
          }
  server <- newServer config
  pure (serverApplication server)

-- | Run an action against the library's server with a handler.
withServerHandler :: AgentCard -> AgentHandler -> (Manager -> Text -> IO a) -> IO a
withServerHandler card handler =
  withWarpApp (serverAppWith handler card)

-- | Run an action against the library's server, with access to its store.
withServerStore :: AgentCard -> (TaskStore -> Manager -> Text -> IO a) -> IO a
withServerStore card action = do
  store <- newMemoryTaskStore
  withWarpApp
    (serverAppWithStore completingHandler store card)
    (\manager base -> action store manager base)

-- | Resolve an interface URL that starts with a slash against the base URL of the server.
resolveInterface :: String -> AgentInterface -> AgentInterface
resolveInterface base interface
  | "/" `T.isPrefixOf` interfaceUrl interface =
      interface {interfaceUrl = T.pack base <> interfaceUrl interface}
  | otherwise = interface

-- | Wrap an application so that it records the body of every JSON-RPC request and then replays it
-- to the application.
captureBodies :: IORef (Maybe LBS.ByteString) -> Application -> Application
captureBodies capture application request respond
  | rawPathInfo request == "/rpc" = do
      body <- strictRequestBody request
      writeIORef capture (Just body)
      remaining <- newIORef [LBS.toStrict body]
      let nextChunk = atomicModifyIORef' remaining $ \case
            [] -> ([], BS.empty)
            chunk : rest -> (rest, chunk)
          replayed =
            setRequestBodyChunks
              nextChunk
              request {requestBodyLength = KnownLength (fromIntegral (LBS.length body))}
      application replayed respond
  | otherwise = application request respond

-- | The body of the last recorded JSON-RPC request.
expectCaptured :: IORef (Maybe LBS.ByteString) -> IO LBS.ByteString
expectCaptured capture = do
  recorded <- readIORef capture
  case recorded of
    Nothing -> expectationFailure "no request was recorded" >> pure ""
    Just body -> pure body

-- | The parameter object of a recorded JSON-RPC call.
expectParams :: LBS.ByteString -> IO (KeyMap.KeyMap Value)
expectParams body =
  case eitherDecode body :: Either String Value of
    Right (Object document) ->
      case KeyMap.lookup "params" document of
        Just (Object params) -> pure params
        _ -> expectationFailure "the call carries no parameter object" >> pure KeyMap.empty
    _ -> expectationFailure "the recorded body is not a JSON object" >> pure KeyMap.empty

-- | The client of an answer, or a failure.
expectClient :: Either ClientError Client -> IO Client
expectClient (Left problem) = expectationFailure ("could not build the client: " <> show problem) >> fail "no client"
expectClient (Right client) = pure client

-- | A completed task answer of a fake or real server.
expectSent :: Either ClientError a -> IO ()
expectSent (Left problem) = expectationFailure ("the send failed: " <> show problem)
expectSent (Right _) = pure ()

-- | A message from the caller.
callerMessage :: IO Message
callerMessage = newMessage RoleUser [textPart "hello"]

-- | A working task of the store, without history or artifacts.
storedTask :: Text -> Task
storedTask identifier =
  Task
    { taskId = identifier
    , taskContextId = Just "c1"
    , taskStatus = TaskStatus TaskWorking Nothing Nothing
    , taskArtifacts = Nothing
    , taskHistory = Nothing
    , taskMetadata = Nothing
    }

-- | The @ErrorInfo@ detail of a task that the server does not hold.
taskNotFoundDetail :: Text -> Value
taskNotFoundDetail identifier =
  toJSON
    [ object
        [ "@type" .= ("type.googleapis.com/google.rpc.ErrorInfo" :: Text)
        , "reason" .= ("TASK_NOT_FOUND" :: Text)
        , "domain" .= ("a2a-protocol.org" :: Text)
        , "metadata" .= object ["taskId" .= identifier]
        ]
    ]

-- | A message of the history of the task @t1@.
historyMessage :: Text -> Message
historyMessage identifier =
  Message
    { messageId = identifier
    , messageContextId = Just "c1"
    , messageTaskId = Just "t1"
    , messageRole = RoleAgent
    , messageParts = [textPart identifier]
    , messageMetadata = Nothing
    , messageExtensions = []
    , messageReferenceTaskIds = []
    }

-- | A handler that publishes one artifact after 50 milliseconds and completes the task.
artifactHandler :: AgentHandler
artifactHandler = AgentHandler $ \job -> do
  threadDelay 50000
  let task = jobTask job
      context = fromMaybe "" (taskContextId task)
  jobEmit job
    ( StreamArtifactUpdate
        TaskArtifactUpdateEvent
          { artifactUpdateTaskId = taskId task
          , artifactUpdateContextId = context
          , artifactUpdateArtifact = artifactOf "a1" [textPart "the result"]
          , artifactUpdateAppend = False
          , artifactUpdateLastChunk = True
          , artifactUpdateMetadata = Nothing
          }
    )
  pure (OutcomeCompleted Nothing)

-- | A handler that answers with a direct message and creates no task.
directHandler :: AgentHandler
directHandler = AgentHandler $ \job ->
  let context = taskContextId (jobTask job)
   in pure
        ( OutcomeMessage
            Message
              { messageId = "direct"
              , messageContextId = context
              , messageTaskId = Nothing
              , messageRole = RoleAgent
              , messageParts = [textPart "direct answer"]
              , messageMetadata = Nothing
              , messageExtensions = []
              , messageReferenceTaskIds = []
              }
        )

-- | The task of a send answer, or a failure.
expectSendTask :: Either ClientError SendMessageResponse -> IO Task
expectSendTask (Left problem) =
  expectationFailure ("the send failed: " <> show problem) >> fail "no task"
expectSendTask (Right (ResponseTask task)) = pure task
expectSendTask (Right (ResponseMessage _)) =
  expectationFailure "the answer is a message, not a task" >> fail "no task"

-- | The task of a get or cancel answer, or a failure.
expectTask :: Either ClientError Task -> IO Task
expectTask (Left problem) =
  expectationFailure ("the call failed: " <> show problem) >> fail "no task"
expectTask (Right task) = pure task

-- | The tasks, next token and total size of a list answer.
expectListPage :: Either ClientError ListTasksResponse -> IO ([Task], Text, Int)
expectListPage (Left problem) =
  expectationFailure ("the listing failed: " <> show problem) >> fail "no listing"
expectListPage (Right (ListTasksResponse tasks token _ total)) = pure (tasks, token, total)

-- | Wait for a task to reach a wanted state, or fail the test.
awaitState :: Client -> Text -> TaskState -> IO Task
awaitState client identifier wanted = go (200 :: Int)
  where
    go attempts
      | attempts <= 0 =
          expectationFailure ("the task never reached " <> show wanted) >> fail "no task"
      | otherwise = do
          result <- getTask client identifier Nothing
          case result of
            Right task | statusState (taskStatus task) == wanted -> pure task
            _ -> threadDelay 10000 >> go (attempts - 1)

-- | The kind of a stream event, to compare the order of a stream.
eventKind :: StreamResponse -> Text
eventKind = \case
  StreamTask _ -> "task"
  StreamMessage _ -> "message"
  StreamStatusUpdate _ -> "status"
  StreamArtifactUpdate _ -> "artifact"

-- | Record an event the client hands to a callback.
collectEvents :: IORef [StreamResponse] -> StreamResponse -> IO ()
collectEvents events event =
  atomicModifyIORef' events (\seen -> (seen <> [event], ()))

-- | A handler that publishes a working status, an artifact and a completed status, then completes.
streamingHandler :: AgentHandler
streamingHandler = AgentHandler $ \job -> do
  let task = jobTask job
      context = fromMaybe "" (taskContextId task)
      status state =
        StreamStatusUpdate
          TaskStatusUpdateEvent
            { statusUpdateTaskId = taskId task
            , statusUpdateContextId = context
            , statusUpdateStatus = TaskStatus state Nothing Nothing
            , statusUpdateMetadata = Nothing
            }
      artifact =
        StreamArtifactUpdate
          TaskArtifactUpdateEvent
            { artifactUpdateTaskId = taskId task
            , artifactUpdateContextId = context
            , artifactUpdateArtifact = artifactOf "a1" [textPart "the result"]
            , artifactUpdateAppend = False
            , artifactUpdateLastChunk = True
            , artifactUpdateMetadata = Nothing
            }
  jobEmit job (status TaskWorking)
  jobEmit job artifact
  jobEmit job (status TaskCompleted)
  pure (OutcomeCompleted Nothing)

-- | A status update event of the task.
statusEvent :: Text -> TaskState -> StreamResponse
statusEvent identifier state =
  StreamStatusUpdate
    TaskStatusUpdateEvent
      { statusUpdateTaskId = identifier
      , statusUpdateContextId = "c1"
      , statusUpdateStatus = TaskStatus state Nothing Nothing
      , statusUpdateMetadata = Nothing
      }

-- | An event stream delivered in two chunks, the first ending in the middle of the data line of the
-- second event.
splitEventStream :: LBS.ByteString -> LBS.ByteString -> Response
splitEventStream first second =
  responseStream
    status200
    [(hContentType, "text/event-stream")]
    ( \send flush -> do
        send (byteString (LBS.toStrict first))
        flush
        threadDelay 50000
        send (byteString (LBS.toStrict second))
        flush
    )

-- | The tests of discovery, interface selection and capability refusal.
spec :: Spec
spec = describe "Network.A2A.Client" $ do
  it "The card is fetched from the well-known path: fetches the card from the well-known path and uses the interface URL" $ do
    withServer (testCard [rpcInterface Nothing]) $ \manager base -> do
      fetched <- fetchAgentCard manager base
      case fetched of
        Left problem -> expectationFailure ("the card was not fetched: " <> show problem)
        Right card ->
          map interfaceUrl (cardSupportedInterfaces card) `shouldBe` [base <> "/rpc"]
      client <- expectClient =<< newClient manager base
      result <- getTask client "t1" Nothing
      case result of
        Left (ClientRpcError failure) -> rpcErrorCode failure `shouldBe` -32001
        other -> expectationFailure ("the interface was not reached: " <> show other)

  it "The first usable interface wins: selects the first JSONRPC 1.0 interface and refuses only GRPC or 1.1" $ do
    manager <- newManager defaultManagerSettings
    let grpcThenRpc = testCard [grpcInterface, jsonRpcInterface "1.0"]
        onlyGrpc = testCard [grpcInterface]
        onlyV11 = testCard [jsonRpcInterface "1.1"]
        lowerCaseBinding =
          testCard
            [ (jsonRpcInterface "1.0") {interfaceProtocolBinding = "jsonrpc"}
            ]
    _ <- expectClient (clientFromCard manager grpcThenRpc)
    case clientFromCard manager onlyGrpc of
      Left (ClientNoInterface interfaces) -> map interfaceUrl interfaces `shouldBe` [interfaceUrl grpcInterface]
      _ -> expectationFailure "a card of only GRPC was accepted"
    case clientFromCard manager onlyV11 of
      Left (ClientNoInterface interfaces) -> map interfaceUrl interfaces `shouldBe` [interfaceUrl (jsonRpcInterface "1.1")]
      _ -> expectationFailure "a card of only JSONRPC 1.1 was accepted"
    _ <- expectClient (clientFromCard manager lowerCaseBinding)
    pure ()

  it "The tenant of the interface reaches every request: copies an interface tenant into every request and omits an absent tenant" $ do
    capture <- newIORef Nothing
    withCapturingServer capture (testCard [rpcInterface (Just "acme")]) $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      expectSent =<< sendMessage client (sendRequest message)
      params <- expectParams =<< expectCaptured capture
      KeyMap.lookup "tenant" params `shouldBe` Just (String "acme")
      _ <- getTask client "t1" Nothing
      paramsAfterGet <- expectParams =<< expectCaptured capture
      KeyMap.lookup "tenant" paramsAfterGet `shouldBe` Just (String "acme")
    writeIORef capture Nothing
    withCapturingServer capture (testCard [rpcInterface Nothing]) $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      expectSent =<< sendMessage client (sendRequest message)
      params <- expectParams =<< expectCaptured capture
      KeyMap.lookup "tenant" params `shouldBe` Nothing
      _ <- getTask client "t1" Nothing
      paramsAfterGet <- expectParams =<< expectCaptured capture
      KeyMap.lookup "tenant" paramsAfterGet `shouldBe` Nothing

  it "A streaming call on a card without streaming is refused locally: refuses a streaming call on a card without streaming without a request" $ do
    capture <- newIORef Nothing
    withCapturingServer capture (cardWithoutStreaming [rpcInterface Nothing]) $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      result <- sendStreamingMessage client (sendRequest message) (\_ -> pure ())
      case result of
        Left (ClientCapabilityError problem) -> show problem `shouldBe` show UnsupportedOperationError
        other -> expectationFailure ("the streaming call was not refused locally: " <> show other)
      recorded <- readIORef capture
      recorded `shouldBe` Nothing

  it "sends A2A-Version 1.0 on every request" $ do
    seen <- newIORef []
    withHeaderRecordingServer seen (testCard [rpcInterface Nothing]) $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      expectSent =<< sendMessage client (sendRequest message)
      _ <- getTask client "t1" Nothing
      _ <- listTasks client defaultListTasksRequest
      _ <- cancelTask client "t1"
      requests <- reverse <$> readIORef seen
      length requests `shouldBe` 4
      map (lookup versionHeader) requests `shouldBe` replicate 4 (Just "1.0")
      map (lookup hContentType) requests `shouldBe` replicate 4 (Just "application/json")

  it "sends the caller's headers on every request" $ do
    seen <- newIORef []
    withHeaderRecordingServer seen (testCard [rpcInterface Nothing]) $ \manager base -> do
      client <-
        withClientHeaders [("Authorization", "Bearer secret")]
          <$> (expectClient =<< newClient manager base)
      message <- callerMessage
      expectSent =<< sendMessage client (sendRequest message)
      _ <- getTask client "t1" Nothing
      _ <- listTasks client defaultListTasksRequest
      _ <- cancelTask client "t1"
      requests <- reverse <$> readIORef seen
      map (lookup "Authorization") requests `shouldBe` replicate 4 (Just "Bearer secret")

  it "A blocking send returns the finished task: returns the completed task of a blocking send" $
    withServerHandler (testCard [rpcInterface Nothing]) artifactHandler $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      task <- expectSendTask =<< sendMessage client (sendRequest message)
      statusState (taskStatus task) `shouldBe` TaskCompleted
      fmap (map artifactId) (taskArtifacts task) `shouldBe` Just ["a1"]

  it "A non-blocking send returns at once: returns at once for returnImmediately and a later get is completed" $
    withServerHandler (testCard [rpcInterface Nothing]) artifactHandler $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      let configuration = defaultConfiguration {configurationReturnImmediately = True}
      task <- expectSendTask =<< sendMessage client ((sendRequest message) {sendConfiguration = Just configuration})
      statusState (taskStatus task) `shouldSatisfy` (`elem` [TaskSubmitted, TaskWorking])
      completed <- awaitState client (taskId task) TaskCompleted
      statusState (taskStatus completed) `shouldBe` TaskCompleted

  it "A direct answer carries no task: returns the direct message and no task" $
    withServerHandler (testCard [rpcInterface Nothing]) directHandler $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      result <- sendMessage client (sendRequest message)
      case result of
        Right (ResponseMessage answer) -> messageText answer `shouldBe` "direct answer"
        other -> expectationFailure ("the answer is not a direct message: " <> show other)

  it "A server error comes back as it was sent: reports the server's -32001 TASK_NOT_FOUND" $
    withServer (testCard [rpcInterface Nothing]) $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      let named = message {messageTaskId = Just "nonexistent-task-id"}
      result <- sendMessage client (sendRequest named)
      case result of
        Left (ClientRpcError failure) -> do
          rpcErrorCode failure `shouldBe` -32001
          errorOf failure `shouldBe` Just TaskNotFoundError
          rpcErrorData failure `shouldBe` Just (taskNotFoundDetail "nonexistent-task-id")
        other -> expectationFailure ("the error was not reported: " <> show other)

  it "A get with a history length: trims a get to its last two messages" $
    withServerStore (testCard [rpcInterface Nothing]) $ \store manager base -> do
      let task = (storedTask "t1") {taskHistory = Just (map historyMessage ["m1", "m2", "m3", "m4"])}
      taskStorePut store task
      client <- expectClient =<< newClient manager base
      got <- expectTask =<< getTask client "t1" (Just 2)
      fmap (map messageId) (taskHistory got) `shouldBe` Just ["m3", "m4"]

  it "Two pages cover five tasks: pages five tasks two at a time with totalSize five" $
    withServerStore (testCard [rpcInterface Nothing]) $ \store manager base -> do
      mapM_ (taskStorePut store) (map storedTask ["t1", "t2", "t3", "t4", "t5"])
      client <- expectClient =<< newClient manager base
      let firstRequest =
            defaultListTasksRequest
              { listStatus = Just TaskWorking
              , listPageSize = Just 2
              }
      (firstTasks, token, firstTotal) <- expectListPage =<< listTasks client firstRequest
      length firstTasks `shouldBe` 2
      firstTotal `shouldBe` 5
      T.null token `shouldBe` False
      second <- listTasks client (firstRequest {listPageToken = Just token})
      (secondTasks, _, secondTotal) <- expectListPage second
      length secondTasks `shouldBe` 2
      secondTotal `shouldBe` 5

  it "A cancel returns the canceled task: returns the canceled task" $
    withServerStore (testCard [rpcInterface Nothing]) $ \store manager base -> do
      taskStorePut store (storedTask "t1")
      client <- expectClient =<< newClient manager base
      canceled <- expectTask =<< cancelTask client "t1"
      statusState (taskStatus canceled) `shouldBe` TaskCanceled

  it "The five client failures: reports status, transport, RPC, decode and stream failures distinctly" $ do
    withFixedApplication (responseLBS status401 [] "") $ \manager base -> do
      client <- fakeClient manager base
      result <- getTask client "t1" Nothing
      case result of
        Left (ClientStatusError status _) -> statusCode status `shouldBe` 401
        other -> expectationFailure ("the status failure was not reported: " <> show other)
    transportManager <- newManager defaultManagerSettings
    transportClient <-
      expectClient
        ( clientFromCard
            transportManager
            (testCard [AgentInterface "http://127.0.0.1:1/rpc" "JSONRPC" Nothing "1.0"])
        )
    transport <- getTask transportClient "t1" Nothing
    case transport of
      Left (ClientTransportError _) -> pure ()
      other -> expectationFailure ("the transport failure was not reported: " <> show other)
    let rpcFailure = RpcFailure (Number 1) (RpcError (-32603) "Internal error" Nothing)
    withFixedApplication (jsonResponse rpcFailure) $ \manager base -> do
      client <- fakeClient manager base
      result <- getTask client "t1" Nothing
      case result of
        Left (ClientRpcError failure) -> rpcErrorCode failure `shouldBe` -32603
        other -> expectationFailure ("the RPC failure was not reported: " <> show other)
    withFixedApplication (jsonResponse (RpcResult (Number 1) (Number 42))) $ \manager base -> do
      client <- fakeClient manager base
      result <- getTask client "t1" Nothing
      case result of
        Left (ClientDecodeError _) -> pure ()
        other -> expectationFailure ("the decode failure was not reported: " <> show other)
    let truncated =
          "data: {\"jsonrpc\": \"2.0\", \"id\": 1, \"result\": null}\n"
    withFixedApplication (responseLBS status200 [(hContentType, "text/event-stream")] truncated) $ \manager base -> do
      client <- fakeClient manager base
      message <- callerMessage
      result <- sendStreamingMessage client (sendRequest message) (\_ -> pure ())
      case result of
        Left (ClientStreamError _) -> pure ()
        other -> expectationFailure ("the stream failure was not reported: " <> show other)

  it "The events of a streaming send arrive in order: delivers the four streaming events in order" $
    withServerHandler (testCard [rpcInterface Nothing]) streamingHandler $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      events <- newIORef []
      expectSent =<< sendStreamingMessage client (sendRequest message) (collectEvents events)
      delivered <- readIORef events
      map eventKind delivered `shouldBe` ["task", "status", "artifact", "status"]
      case delivered of
        [StreamTask task, StreamStatusUpdate working, StreamArtifactUpdate artifact, StreamStatusUpdate completed] -> do
          taskId task `shouldSatisfy` (not . T.null)
          statusState (statusUpdateStatus working) `shouldBe` TaskWorking
          artifactId (artifactUpdateArtifact artifact) `shouldBe` "a1"
          statusState (statusUpdateStatus completed) `shouldBe` TaskCompleted
        _ -> expectationFailure "the stream does not hold the task and the three events"

  it "An event split across two chunks is reassembled: reassembles an event split across two chunks" $ do
    let task = storedTask "t1"
        working = statusEvent "t1" TaskWorking
        firstDocument = encode (RpcResult (Number 1) (toJSON (StreamTask task)))
        secondDocument = encode (RpcResult (Number 1) (toJSON working))
        firstSse = "data: " <> firstDocument <> "\n\n"
        secondSse = "data: " <> secondDocument <> "\n\n"
        splitPoint = LBS.length secondSse `div` 2
        firstChunk = firstSse <> LBS.take splitPoint secondSse
        secondChunk = LBS.drop splitPoint secondSse
    withFixedApplication (splitEventStream firstChunk secondChunk) $ \manager base -> do
      client <- fakeClient manager base
      events <- newIORef []
      message <- callerMessage
      expectSent =<< sendStreamingMessage client (sendRequest message) (collectEvents events)
      delivered <- readIORef events
      delivered `shouldBe` [StreamTask task, working]

  it "A subscription begins with the task: begins a subscription with the current task" $
    withServerStore (testCard [rpcInterface Nothing]) $ \store manager base -> do
      taskStorePut store (storedTask "t1")
      client <- expectClient =<< newClient manager base
      events <- newIORef []
      started <- newEmptyMVar
      subscription <-
        async $
          subscribeToTask client "t1" $ \event -> do
            collectEvents events event
            case event of
              StreamTask _ -> do
                _ <- tryPutMVar started ()
                pure ()
              _ -> pure ()
      takeMVar started
      message <- callerMessage
      let continued = message {messageTaskId = Just "t1"}
      expectSent =<< sendMessage client (sendRequest continued)
      expectSent =<< wait subscription
      delivered <- readIORef events
      case delivered of
        [StreamTask current, StreamStatusUpdate completed] -> do
          taskId current `shouldBe` "t1"
          statusState (statusUpdateStatus completed) `shouldBe` TaskCompleted
        _ -> expectationFailure "the subscription did not begin with the task and end with its update"

  it "A subscription to a finished task fails: fails a subscription to a completed task with -32004" $
    withServerStore (testCard [rpcInterface Nothing]) $ \store manager base -> do
      taskStorePut store (storedTask "t1") {taskStatus = TaskStatus TaskCompleted Nothing Nothing}
      client <- expectClient =<< newClient manager base
      events <- newIORef []
      result <- subscribeToTask client "t1" (collectEvents events)
      case result of
        Left (ClientRpcError failure) -> do
          rpcErrorCode failure `shouldBe` -32004
          errorOf failure `shouldBe` Just UnsupportedOperationError
        other -> expectationFailure ("the completed subscription was not refused: " <> show other)
      delivered <- readIORef events
      delivered `shouldBe` []
