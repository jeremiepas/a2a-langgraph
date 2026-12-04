-- | The whole exchange of the Agent2Agent (A2A) protocol between its server and its client, over a
-- loopback port the operating system chose.
module Network.A2A.IntegrationSpec (spec) where

import Control.Concurrent (newEmptyMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async (async, cancel, wait)
import Control.Exception (finally)
import Data.Aeson (Value, object, toJSON, (.=))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, getCurrentTime, secondsToDiffTime)
import Network.A2A.Client
  ( Client
  , ClientError (..)
  , cancelTask
  , fetchAgentCard
  , getTask
  , listTasks
  , newClient
  , sendMessage
  , sendStreamingMessage
  , subscribeToTask
  )
import Network.A2A.JsonRpc
  ( A2AError (..)
  , errorOf
  , rpcErrorCode
  , rpcErrorData
  , rpcErrorMessage
  )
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
  , newId
  , newMessage
  , noCapabilities
  , sendRequest
  , textPart
  )
import Network.HTTP.Client (Manager, defaultManagerSettings, newManager)
import Network.Wai (Application)
import Network.Wai.Handler.Warp (defaultSettings, openFreePort, runSettingsSocket)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

-- | The card the integration server publishes, with an interface on the path @\/rpc@ of the port it
-- listens on.
testCard :: String -> AgentCard
testCard base =
  AgentCard
    { cardName = "Recipe Agent"
    , cardDescription = "An agent that suggests recipes"
    , cardSupportedInterfaces =
        [AgentInterface (T.pack (base <> "/rpc")) "JSONRPC" Nothing "1.0"]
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

-- | Run an action against an application on a loopback port the operating system chose, with a
-- manager and the base URL of the application.
withWarpApp :: (String -> IO Application) -> (Manager -> Text -> IO a) -> IO a
withWarpApp makeApp action = do
  (port, socket) <- openFreePort
  let baseString = "http://127.0.0.1:" <> show port
  app <- makeApp baseString
  running <- async (runSettingsSocket defaultSettings socket app)
  manager <- newManager defaultManagerSettings
  action manager (T.pack baseString) `finally` cancel running

-- | Run an action against the library's server, with access to the task store it owns.
withServer :: AgentHandler -> (TaskStore -> Manager -> Text -> IO a) -> IO a
withServer handler action = do
  store <- newMemoryTaskStore
  withWarpApp (serverApp handler store) (\manager base -> action store manager base)

-- | The application of the library's server, whose card names the loopback URL of its own port.
serverApp :: AgentHandler -> TaskStore -> String -> IO Application
serverApp handler store base = do
  let config =
        ServerConfig
          { serverCard = testCard base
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

-- | A handler that publishes one artifact and the status message @done@, then completes the task.
lifecycleHandler :: AgentHandler
lifecycleHandler = AgentHandler $ \job -> do
  let task = jobTask job
      context = fromMaybe "" (taskContextId task)
      artifactUpdate =
        TaskArtifactUpdateEvent
          { artifactUpdateTaskId = taskId task
          , artifactUpdateContextId = context
          , artifactUpdateArtifact = artifactOf "a1" [textPart "the result"]
          , artifactUpdateAppend = False
          , artifactUpdateLastChunk = True
          , artifactUpdateMetadata = Nothing
          }
      done =
        Message
          { messageId = "done"
          , messageContextId = Just context
          , messageTaskId = Just (taskId task)
          , messageRole = RoleAgent
          , messageParts = [textPart "done"]
          , messageMetadata = Nothing
          , messageExtensions = []
          , messageReferenceTaskIds = []
          }
      statusUpdate =
        TaskStatusUpdateEvent
          { statusUpdateTaskId = taskId task
          , statusUpdateContextId = context
          , statusUpdateStatus = TaskStatus TaskWorking (Just done) Nothing
          , statusUpdateMetadata = Nothing
          }
  jobEmit job (StreamArtifactUpdate artifactUpdate)
  jobEmit job (StreamStatusUpdate statusUpdate)
  pure (OutcomeCompleted Nothing)

-- | A handler that works for 50 milliseconds before it completes the task.
slowHandler :: AgentHandler
slowHandler = AgentHandler $ \_ -> do
  threadDelay 50000
  pure (OutcomeCompleted Nothing)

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

-- | A handler that completes every task without a final message.
completingHandler :: AgentHandler
completingHandler = AgentHandler $ \_ -> pure (OutcomeCompleted Nothing)

-- | The client of an answer, or a failure.
expectClient :: Either ClientError Client -> IO Client
expectClient (Left problem) =
  expectationFailure ("could not build the client: " <> show problem) >> fail "no client"
expectClient (Right client) = pure client

-- | A successful call, or a failure.
expectSent :: Either ClientError a -> IO ()
expectSent (Left problem) = expectationFailure ("the call failed: " <> show problem)
expectSent (Right _) = pure ()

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

-- | A task of the given context in the given state, updated at the given time.
taskAt :: Text -> Text -> TaskState -> UTCTime -> Task
taskAt identifier context state timestamp =
  Task
    { taskId = identifier
    , taskContextId = Just context
    , taskStatus = TaskStatus state Nothing (Just timestamp)
    , taskArtifacts = Nothing
    , taskHistory = Nothing
    , taskMetadata = Nothing
    }

-- | A UTC time on 15 March 2024, at the given whole hour.
at :: Integer -> UTCTime
at hours =
  UTCTime (fromGregorian 2024 3 15) (secondsToDiffTime (fromIntegral hours * 3600))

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

-- | The whole exchange of the protocol between its client and its server.
spec :: Spec
spec = describe "Network.A2A.Integration" $ do
  it "fetches the card and completes a blocking send with its artifact and done message" $
    withServer lifecycleHandler $ \_ manager base -> do
      fetched <- fetchAgentCard manager base
      case fetched of
        Left problem -> expectationFailure ("the card was not fetched: " <> show problem)
        Right card -> do
          cardName card `shouldBe` "Recipe Agent"
          map interfaceUrl (cardSupportedInterfaces card) `shouldBe` [base <> "/rpc"]
      client <- expectClient =<< newClient manager base
      message <- newMessage RoleUser [textPart "hello"]
      task <- expectSendTask =<< sendMessage client (sendRequest message)
      statusState (taskStatus task) `shouldBe` TaskCompleted
      fmap (map artifactId) (taskArtifacts task) `shouldBe` Just ["a1"]
      case taskHistory task of
        Nothing -> expectationFailure "the completed task holds no history"
        Just history -> map messageId history `shouldBe` [messageId message, "done"]

  it "returns at once for a returnImmediately send and a later get is completed" $
    withServer slowHandler $ \_ manager base -> do
      client <- expectClient =<< newClient manager base
      message <- newMessage RoleUser [textPart "hello"]
      let configuration = defaultConfiguration {configurationReturnImmediately = True}
      task <- expectSendTask =<< sendMessage client ((sendRequest message) {sendConfiguration = Just configuration})
      statusState (taskStatus task) `shouldSatisfy` (`elem` [TaskSubmitted, TaskWorking])
      completed <- awaitState client (taskId task) TaskCompleted
      statusState (taskStatus completed) `shouldBe` TaskCompleted

  it "streams the events of a send in order" $
    withServer streamingHandler $ \_ manager base -> do
      client <- expectClient =<< newClient manager base
      message <- newMessage RoleUser [textPart "hello"]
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

  it "delivers the same events to a second subscriber after the first closes" $
    withServer streamingHandler $ \store manager base -> do
      taskStorePut store (storedTask "t1")
      client <- expectClient =<< newClient manager base
      firstEvents <- newIORef []
      secondEvents <- newIORef []
      firstStarted <- newEmptyMVar
      secondStarted <- newEmptyMVar
      first <-
        async $
          subscribeToTask client "t1" $ \event -> do
            collectEvents firstEvents event
            case event of
              StreamTask _ -> do
                _ <- tryPutMVar firstStarted ()
                pure ()
              _ -> pure ()
      second <-
        async $
          subscribeToTask client "t1" $ \event -> do
            collectEvents secondEvents event
            case event of
              StreamTask _ -> do
                _ <- tryPutMVar secondStarted ()
                pure ()
              _ -> pure ()
      takeMVar firstStarted
      takeMVar secondStarted
      cancel first
      threadDelay 100000
      message <- newMessage RoleUser [textPart "more"]
      let continued = message {messageTaskId = Just "t1"}
      completed <- expectSendTask =<< sendMessage client (sendRequest continued)
      statusState (taskStatus completed) `shouldBe` TaskCompleted
      expectSent =<< wait second
      delivered <- readIORef secondEvents
      map eventKind delivered `shouldBe` ["task", "status", "artifact", "status"]
      case delivered of
        [StreamTask current, StreamStatusUpdate working, StreamArtifactUpdate artifact, StreamStatusUpdate completedEvent] -> do
          taskId current `shouldBe` "t1"
          statusState (statusUpdateStatus working) `shouldBe` TaskWorking
          artifactId (artifactUpdateArtifact artifact) `shouldBe` "a1"
          statusState (statusUpdateStatus completedEvent) `shouldBe` TaskCompleted
        _ -> expectationFailure "the second subscriber does not hold the task and the three events"

  it "lists two pages, trims a get and cancels a working task" $
    withServer completingHandler $ \store manager base -> do
      let messages = map historyMessage ["m1", "m2", "m3", "m4"]
          first = (taskAt "t1" "c1" TaskWorking (at 10)) {taskHistory = Just messages}
      mapM_
        (taskStorePut store)
        [ first
        , taskAt "t2" "c1" TaskWorking (at 11)
        , taskAt "t3" "c1" TaskWorking (at 12)
        , taskAt "t4" "c1" TaskWorking (at 13)
        , taskAt "t5" "c1" TaskWorking (at 14)
        ]
      client <- expectClient =<< newClient manager base
      let firstRequest =
            defaultListTasksRequest
              { listStatus = Just TaskWorking
              , listPageSize = Just 2
              }
      (firstTasks, token, firstTotal) <- expectListPage =<< listTasks client firstRequest
      map taskId firstTasks `shouldBe` ["t5", "t4"]
      firstTotal `shouldBe` 5
      T.null token `shouldBe` False
      (secondTasks, secondToken, secondTotal) <-
        expectListPage =<< listTasks client (firstRequest {listPageToken = Just token})
      map taskId secondTasks `shouldBe` ["t3", "t2"]
      secondTotal `shouldBe` 5
      T.null secondToken `shouldBe` False
      got <- expectTask =<< getTask client "t1" (Just 2)
      fmap (map messageId) (taskHistory got) `shouldBe` Just ["m3", "m4"]
      canceled <- expectTask =<< cancelTask client "t1"
      taskId canceled `shouldBe` "t1"
      statusState (taskStatus canceled) `shouldBe` TaskCanceled

  it "reads the server's code, message, reason and task from a ClientRpcError" $
    withServer completingHandler $ \_ manager base -> do
      client <- expectClient =<< newClient manager base
      message <- newMessage RoleUser [textPart "hello"]
      let named = message {messageTaskId = Just "nonexistent-task-id"}
      result <- sendMessage client (sendRequest named)
      case result of
        Left (ClientRpcError failure) -> do
          rpcErrorCode failure `shouldBe` -32001
          rpcErrorMessage failure `shouldBe` "Task not found"
          rpcErrorData failure `shouldBe` Just (taskNotFoundDetail "nonexistent-task-id")
          errorOf failure `shouldBe` Just TaskNotFoundError
        other -> expectationFailure ("the error was not reported: " <> show other)
