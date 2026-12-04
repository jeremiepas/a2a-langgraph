-- | The tests of the WAI server of the Agent2Agent (A2A) protocol.
module Network.A2A.ServerSpec (spec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (async, wait)
import Data.Aeson (Result (..), Value (..), decode, fromJSON, object, toJSON, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Network.A2A.JsonRpc (A2AError (..), RpcError (..), RpcResponse (..), errorOf)
import Network.A2A.Server
  ( AgentHandler (..)
  , AgentJob (..)
  , AgentOutcome (..)
  , ServerConfig (..)
  , newServer
  , serverApplication
  )
import Network.A2A.TaskStore
  ( TaskFilter (..)
  , TaskPage (..)
  , TaskStore (..)
  , newMemoryTaskStore
  )
import Network.A2A.Types
  ( AgentCapabilities (..)
  , AgentCard (..)
  , AgentExtension (..)
  , AgentInterface (..)
  , Artifact (..)
  , Message (..)
  , Role (..)
  , SendMessageResponse (..)
  , StreamResponse (..)
  , Task (..)
  , TaskArtifactUpdateEvent (..)
  , TaskState (..)
  , TaskStatus (..)
  , TaskStatusUpdateEvent (..)
  , artifactOf
  , messageText
  , newId
  , noCapabilities
  , textPart
  )
import Network.HTTP.Client
  ( Manager
  , Request (..)
  , RequestBody (RequestBodyLBS)
  , Response (responseBody, responseHeaders, responseStatus)
  , defaultManagerSettings
  , httpLbs
  , newManager
  , parseRequest
  )
import Network.HTTP.Types.Header
  ( HeaderName
  , hCacheControl
  , hContentType
  , hETag
  , hIfNoneMatch
  )
import Network.HTTP.Types.Method (methodGet, methodPost)
import Network.HTTP.Types.Status (statusCode)
import Network.Wai.Handler.Warp (withApplication)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

-- | The card the test server publishes.
testCard :: AgentCard
testCard =
  AgentCard
    { cardName = "Recipe Agent"
    , cardDescription = "An agent that suggests recipes"
    , cardSupportedInterfaces =
        [AgentInterface "https://example.test/rpc" "JSONRPC" Nothing "1.0"]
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

-- | The header the server reads the protocol version from.
versionHeader :: HeaderName
versionHeader = "A2A-Version"

-- | The header that names the extensions a client supports.
extensionsHeader :: HeaderName
extensionsHeader = "A2A-Extensions"

-- | Run an action against a server on a port the operating system chose, and a client manager.
withTestServer :: (Manager -> String -> IO a) -> IO a
withTestServer action = withTestServerStore (\_ -> action)

-- | Run an action against a server and its store, on a port the operating system chose.
withTestServerStore :: (TaskStore -> Manager -> String -> IO a) -> IO a
withTestServerStore action = withTestServerCard testCard action

-- | Run an action against a server that publishes a given card and owns a store, on a port the
-- operating system chose.
withTestServerCard :: AgentCard -> (TaskStore -> Manager -> String -> IO a) -> IO a
withTestServerCard card =
  withTestServerCardHandler card (AgentHandler (\_ -> pure (OutcomeCompleted Nothing)))

-- | Run an action against a server that publishes a given card, runs a given handler and owns a
-- store, on a port the operating system chose.
withTestServerCardHandler :: AgentCard -> AgentHandler -> (TaskStore -> Manager -> String -> IO a) -> IO a
withTestServerCardHandler card handler action = do
  store <- newMemoryTaskStore
  let config =
        ServerConfig
          { serverCard = card
          , serverHandler = handler
          , serverStore = store
          , serverRpcPath = "/rpc"
          , serverMaxRequestBytes = 1048576
          , serverClock = getCurrentTime
          , serverNewId = newId
          , serverCardMaxAge = 3600
          }
  server <- newServer config
  withApplication (pure (serverApplication server)) $ \port -> do
    manager <- newManager defaultManagerSettings
    action store manager ("http://127.0.0.1:" <> show port)

-- | Run an action against the test card and a custom handler.
withTestServerHandler :: AgentHandler -> (TaskStore -> Manager -> String -> IO a) -> IO a
withTestServerHandler = withTestServerCardHandler testCard

-- | Get a URL with the manager.
get :: Manager -> String -> IO (Response LBS.ByteString)
get manager url = parseRequest url >>= \request -> httpLbs request manager

-- | Post a body to a URL with the manager, naming the protocol version the client speaks.
post :: Manager -> String -> LBS.ByteString -> IO (Response LBS.ByteString)
post manager url body = postWithHeaders manager url [(versionHeader, "1.0")] body

-- | Post a body to a URL with the manager and the given headers in place of the default version
-- header.
postWithHeaders :: Manager -> String -> [(HeaderName, ByteString)] -> LBS.ByteString -> IO (Response LBS.ByteString)
postWithHeaders manager url headers body = do
  request <- parseRequest url
  let posted =
        request
          { method = methodPost
          , requestBody = RequestBodyLBS body
          , requestHeaders = headers <> requestHeaders request
          }
  httpLbs posted manager

-- | The value of the first header of that name, when the response carries one.
headerValue :: HeaderName -> Response LBS.ByteString -> Maybe ByteString
headerValue name response = lookup name (responseHeaders response)

-- | The error of an answer that must be a JSON-RPC failure of that code.
expectRpcFailure :: Int -> Response LBS.ByteString -> IO RpcError
expectRpcFailure code response = do
  statusCode (responseStatus response) `shouldBe` 200
  case decode (responseBody response) :: Maybe RpcResponse of
    Just (RpcFailure _ failure) -> do
      rpcErrorCode failure `shouldBe` code
      pure failure
    _ -> do
      expectationFailure "the answer is not a JSON-RPC failure"
      pure (RpcError code "" Nothing)

-- | The @ErrorInfo@ detail of a protocol error.
errorInfo :: Text -> Value
errorInfo reason =
  toJSON
    [ object
        [ "@type" .= ("type.googleapis.com/google.rpc.ErrorInfo" :: Text)
        , "reason" .= reason
        , "domain" .= ("a2a-protocol.org" :: Text)
        ]
    ]

-- | A JSON-RPC call without parameters.
callBody :: Text -> LBS.ByteString
callBody method =
  bytes
    ( "{\"jsonrpc\": \"2.0\", \"id\": 1, \"method\": \""
        <> T.unpack method
        <> "\"}"
    )

-- | A @GetTask@ call for the task @t1@.
getTaskBody :: LBS.ByteString
getTaskBody =
  bytes "{\"jsonrpc\": \"2.0\", \"id\": \"v1\", \"method\": \"GetTask\", \"params\": {\"id\": \"t1\"}}"

-- | A @SendStreamingMessage@ call with one text part.
sendStreamingBody :: LBS.ByteString
sendStreamingBody =
  bytes
    "{\"jsonrpc\": \"2.0\", \"id\": \"s1\", \"method\": \"SendStreamingMessage\", \"params\": {\"message\": {\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"hi\"}]}}}"

-- | A @SendMessage@ call that opens a new task in the context @c1@.
sendMessageBody :: LBS.ByteString
sendMessageBody =
  bytes
    "{\"jsonrpc\": \"2.0\", \"id\": \"s1\", \"method\": \"SendMessage\", \"params\": {\"message\": {\"messageId\": \"m1\", \"contextId\": \"c1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"hi\"}]}}}"

-- | A @SendMessage@ call that asks the server to answer as soon as the task exists.
sendMessageImmediatelyBody :: LBS.ByteString
sendMessageImmediatelyBody =
  bytes
    "{\"jsonrpc\": \"2.0\", \"id\": \"s1\", \"method\": \"SendMessage\", \"params\": {\"message\": {\"messageId\": \"m1\", \"contextId\": \"c1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"hi\"}]}, \"configuration\": {\"returnImmediately\": true}}}"

-- | A @GetTask@ call for the task of that identifier.
getTaskBodyFor :: Text -> LBS.ByteString
getTaskBodyFor identifier =
  bytes
    ( "{\"jsonrpc\": \"2.0\", \"id\": \"g1\", \"method\": \"GetTask\", \"params\": {\"id\": \""
        <> T.unpack identifier
        <> "\"}}"
    )

-- | A @SendMessage@ call that continues a task with a new message.
sendMessageToTaskBody :: Text -> Text -> LBS.ByteString
sendMessageToTaskBody taskIdValue messageIdValue =
  bytes
    ( "{\"jsonrpc\": \"2.0\", \"id\": \"s2\", \"method\": \"SendMessage\", \"params\": {\"message\": {\"messageId\": \""
        <> T.unpack messageIdValue
        <> "\", \"taskId\": \""
        <> T.unpack taskIdValue
        <> "\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"more\"}]}}}"
    )

-- | A @SendMessage@ call that names a task and a context, to check that they agree.
sendMessageToTaskContextBody :: Text -> Text -> Text -> LBS.ByteString
sendMessageToTaskContextBody taskIdValue contextIdValue messageIdValue =
  bytes
    ( "{\"jsonrpc\": \"2.0\", \"id\": \"s3\", \"method\": \"SendMessage\", \"params\": {\"message\": {\"messageId\": \""
        <> T.unpack messageIdValue
        <> "\", \"taskId\": \""
        <> T.unpack taskIdValue
        <> "\", \"contextId\": \""
        <> T.unpack contextIdValue
        <> "\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"more\"}]}}}"
    )

-- | The task a successful send answer holds.
expectSendTask :: Response LBS.ByteString -> IO Task
expectSendTask response =
  case decode (responseBody response) :: Maybe RpcResponse of
    Just (RpcResult _ result) ->
      case fromJSON result :: Result SendMessageResponse of
        Success (ResponseTask task) -> pure task
        Success (ResponseMessage _) -> fail "the answer is a message, not a task"
        Error problem -> fail problem
    _ -> fail "the answer is not a JSON-RPC result"

-- | The task a successful @GetTask@ answer holds.
expectGetTask :: Response LBS.ByteString -> IO Task
expectGetTask response =
  case decode (responseBody response) :: Maybe RpcResponse of
    Just (RpcResult _ result) ->
      case fromJSON result :: Result Task of
        Success task -> pure task
        Error problem -> fail problem
    _ -> fail "the answer is not a JSON-RPC result"

-- | The direct message a successful send answer holds.
expectSendMessage :: Response LBS.ByteString -> IO Message
expectSendMessage response =
  case decode (responseBody response) :: Maybe RpcResponse of
    Just (RpcResult _ result) ->
      case fromJSON result :: Result SendMessageResponse of
        Success (ResponseMessage message) -> pure message
        Success (ResponseTask _) -> fail "the answer is a task, not a message"
        Error problem -> fail problem
    _ -> fail "the answer is not a JSON-RPC result"

-- | A handler that publishes one artifact and the status message @done@, then completes.
newTaskHandler :: AgentHandler
newTaskHandler = AgentHandler $ \job -> do
  let task = jobTask job
      context = fromMaybe "" (taskContextId task)
      artifact = artifactOf "a1" [textPart "the result"]
      artifactEvent =
        TaskArtifactUpdateEvent
          { artifactUpdateTaskId = taskId task
          , artifactUpdateContextId = context
          , artifactUpdateArtifact = artifact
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
      statusEvent =
        TaskStatusUpdateEvent
          { statusUpdateTaskId = taskId task
          , statusUpdateContextId = context
          , statusUpdateStatus = TaskStatus TaskWorking (Just done) Nothing
          , statusUpdateMetadata = Nothing
          }
  jobEmit job (StreamArtifactUpdate artifactEvent)
  jobEmit job (StreamStatusUpdate statusEvent)
  pure (OutcomeCompleted Nothing)

-- | A handler that asks for input on the first message and completes the task on the next.
inputRequiredHandler :: AgentHandler
inputRequiredHandler = AgentHandler $ \job ->
  if messageId (jobMessage job) == "m1"
    then do
      let task = jobTask job
          context = fromMaybe "" (taskContextId task)
          question =
            Message
              { messageId = "q1"
              , messageContextId = Just context
              , messageTaskId = Just (taskId task)
              , messageRole = RoleAgent
              , messageParts = [textPart "Which file?"]
              , messageMetadata = Nothing
              , messageExtensions = []
              , messageReferenceTaskIds = []
              }
      pure (OutcomeInputRequired question)
    else pure (OutcomeCompleted Nothing)

-- | A handler that raises the exception @boom@.
failingHandler :: AgentHandler
failingHandler = AgentHandler $ \_ -> ioError (userError "boom")

-- | A handler that works for 50 milliseconds before it completes the task.
slowHandler :: AgentHandler
slowHandler = AgentHandler $ \_ -> do
  threadDelay 50000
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

-- | A card that declares no optional capability.
cardWithoutCapabilities :: AgentCard
cardWithoutCapabilities = testCard {cardCapabilities = noCapabilities}

-- | A card that declares the extended agent card.
cardWithExtendedCard :: AgentCard
cardWithExtendedCard =
  testCard {cardCapabilities = noCapabilities {capabilityExtendedAgentCard = Just True}}

-- | A card that declares the geolocation extension, required or not.
cardWithExtension :: Bool -> AgentCard
cardWithExtension required =
  testCard
    { cardCapabilities =
        noCapabilities
          { capabilityExtensions =
              [ AgentExtension
                  { extensionUri = "https://example.com/extensions/geolocation/v1"
                  , extensionDescription = Nothing
                  , extensionRequired = required
                  , extensionParams = Nothing
                  }
              ]
          }
    }

-- | The tests of the card route and of the paths the server does not serve.
spec :: Spec
spec = describe "Network.A2A.Server" $ do
  it "serves the card with an ETag and a max age of 3600" $
    withTestServer $ \manager base -> do
      response <- get manager (base <> "/.well-known/agent-card.json")
      statusCode (responseStatus response) `shouldBe` 200
      headerValue hContentType response `shouldBe` Just "application/json"
      headerValue hCacheControl response `shouldBe` Just "max-age=3600"
      headerValue hETag response `shouldSatisfy` isJust
      case decode (responseBody response) :: Maybe AgentCard of
        Nothing -> expectationFailure "the card body does not decode"
        Just card -> do
          cardName card `shouldBe` "Recipe Agent"
          capabilityStreaming (cardCapabilities card) `shouldBe` Just True

  it "answers 304 to a conditional card request" $
    withTestServer $ \manager base -> do
      let url = base <> "/.well-known/agent-card.json"
      first <- get manager url
      etag <- case headerValue hETag first of
        Nothing -> expectationFailure "the card answer carries no ETag" >> pure ""
        Just value -> pure value
      request <- parseRequest url
      let conditional =
            request
              { requestHeaders = (hIfNoneMatch, etag) : requestHeaders request
              }
      second <- httpLbs conditional manager
      statusCode (responseStatus second) `shouldBe` 304
      responseBody second `shouldBe` ""

  it "answers 405 to a POST of the card path" $
    withTestServer $ \manager base -> do
      request <- parseRequest (base <> "/.well-known/agent-card.json")
      let posted = request {method = methodPost}
      response <- httpLbs posted manager
      statusCode (responseStatus response) `shouldBe` 405
      responseBody response `shouldBe` ""

  it "answers 405 to a GET of the JSON-RPC path" $
    withTestServer $ \manager base -> do
      request <- parseRequest (base <> "/rpc")
      let gotten = request {method = methodGet}
      response <- httpLbs gotten manager
      statusCode (responseStatus response) `shouldBe` 405

  it "answers 404 to a GET of an unknown path" $
    withTestServer $ \manager base -> do
      response <- get manager (base <> "/unknown")
      statusCode (responseStatus response) `shouldBe` 404

  it "answers -32601 to Frobnicate" $
    withTestServer $ \manager base -> do
      response <- post manager (base <> "/rpc") (bytes "{\"jsonrpc\": \"2.0\", \"id\": 4, \"method\": \"Frobnicate\"}")
      statusCode (responseStatus response) `shouldBe` 200
      headerValue hContentType response `shouldBe` Just "application/json"
      case decode (responseBody response) :: Maybe RpcResponse of
        Just (RpcFailure identifier failure) -> do
          identifier `shouldBe` Number 4
          rpcErrorCode failure `shouldBe` -32601
          rpcErrorMessage failure `shouldBe` "Method not found"
          rpcErrorData failure `shouldBe` Nothing
        _ -> expectationFailure "the answer is not a JSON-RPC failure"

  it "answers -32700 with a null identifier to not json" $
    withTestServer $ \manager base -> do
      response <- post manager (base <> "/rpc") (bytes "not json")
      statusCode (responseStatus response) `shouldBe` 200
      case decode (responseBody response) :: Maybe RpcResponse of
        Just (RpcFailure identifier failure) -> do
          identifier `shouldBe` Null
          rpcErrorCode failure `shouldBe` -32700
          rpcErrorMessage failure `shouldBe` "Invalid JSON payload"
        _ -> expectationFailure "the answer is not a JSON-RPC failure"

  it "answers -32600 and echoes id 5 for jsonrpc 1.0" $
    withTestServer $ \manager base -> do
      response <-
        post
          manager
          (base <> "/rpc")
          (bytes "{\"jsonrpc\": \"1.0\", \"id\": 5, \"method\": \"GetTask\", \"params\": {\"id\": \"t1\"}}")
      statusCode (responseStatus response) `shouldBe` 200
      case decode (responseBody response) :: Maybe RpcResponse of
        Just (RpcFailure identifier failure) -> do
          identifier `shouldBe` Number 5
          rpcErrorCode failure `shouldBe` -32600
          rpcErrorMessage failure `shouldBe` "Request payload validation error"
        _ -> expectationFailure "the answer is not a JSON-RPC failure"

  it "answers -32602 and names id for a GetTask without id" $
    withTestServer $ \manager base -> do
      response <-
        post
          manager
          (base <> "/rpc")
          (bytes "{\"jsonrpc\": \"2.0\", \"id\": \"g1\", \"method\": \"GetTask\", \"params\": {\"historyLength\": 3}}")
      statusCode (responseStatus response) `shouldBe` 200
      case decode (responseBody response) :: Maybe RpcResponse of
        Just (RpcFailure identifier failure) -> do
          identifier `shouldBe` String "g1"
          rpcErrorCode failure `shouldBe` -32602
          rpcErrorData failure
            `shouldBe` Just
              ( toJSON
                  [ object
                      [ "@type" .= ("type.googleapis.com/google.rpc.BadRequest" :: Text)
                      , "fieldViolations"
                          .= [ object
                                [ "field" .= ("id" :: Text)
                                , "description" .= ("the parameter is missing or invalid" :: Text)
                                ]
                             ]
                      ]
                  ]
              )
        _ -> expectationFailure "the answer is not a JSON-RPC failure"

  it "answers 413 above 1048577 bytes without creating a task" $
    withTestServerStore $ \store manager base -> do
      let document =
            "{\"jsonrpc\": \"2.0\", \"id\": 1, \"method\": \"SendMessage\", \"params\": {\"message\": {\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"hi\"}]}}}"
          body = BC.pack document <> BC.replicate (1048577 - length document) ' '
      response <- post manager (base <> "/rpc") (LBS.fromStrict body)
      statusCode (responseStatus response) `shouldBe` 413
      responseBody response `shouldBe` ""
      listing <- taskStoreList store (TaskFilter Nothing Nothing Nothing) 1 Nothing
      case listing of
        Left problem -> expectationFailure ("the store cannot be listed: " <> show problem)
        Right page -> pageTotalSize page `shouldBe` 0

  describe "the version gate" $ do
    it "accepts 1.0 and 1.0.1 and refuses 0.3, 1.1, abc and absent" $
      withTestServer $ \manager base -> do
        mapM_
          ( \version -> do
              response <- postWithHeaders manager (base <> "/rpc") [(versionHeader, BC.pack version)] getTaskBody
              _ <- expectRpcFailure (-32001) response
              pure ()
          )
          ["1.0", "1.0.1"]
        mapM_
          ( \version -> do
              response <- postWithHeaders manager (base <> "/rpc") [(versionHeader, BC.pack version)] getTaskBody
              failure <- expectRpcFailure (-32009) response
              rpcErrorData failure `shouldBe` Just (errorInfo "VERSION_NOT_SUPPORTED")
          )
          ["0.3", "1.1", "abc"]
        response <- postWithHeaders manager (base <> "/rpc") [] getTaskBody
        failure <- expectRpcFailure (-32009) response
        rpcErrorData failure `shouldBe` Just (errorInfo "VERSION_NOT_SUPPORTED")

    it "lets the A2A-Version header win over the query parameter" $
      withTestServer $ \manager base -> do
        fromParameter <- postWithHeaders manager (base <> "/rpc?A2A-Version=1.0") [] getTaskBody
        _ <- expectRpcFailure (-32001) fromParameter
        headerWins <- postWithHeaders manager (base <> "/rpc?A2A-Version=1.0") [(versionHeader, "0.3")] getTaskBody
        failure <- expectRpcFailure (-32009) headerWins
        rpcErrorData failure `shouldBe` Just (errorInfo "VERSION_NOT_SUPPORTED")
        headerAccepted <- postWithHeaders manager (base <> "/rpc?A2A-Version=0.3") [(versionHeader, "1.0")] getTaskBody
        _ <- expectRpcFailure (-32001) headerAccepted
        pure ()

  describe "the capability gates" $ do
    it "refuses streaming with -32004 and leaves the store empty" $
      withTestServerCard cardWithoutCapabilities $ \store manager base -> do
        mapM_
          ( \method -> do
              response <- post manager (base <> "/rpc") (callBody method)
              _ <- expectRpcFailure (-32004) response
              pure ()
          )
          ["SendStreamingMessage", "SubscribeToTask"]
        listing <- taskStoreList store (TaskFilter Nothing Nothing Nothing) 1 Nothing
        case listing of
          Left problem -> expectationFailure ("the store cannot be listed: " <> show problem)
          Right page -> pageTotalSize page `shouldBe` 0

    it "refuses the four push methods with -32003" $
      withTestServerCard cardWithoutCapabilities $ \_ manager base ->
        mapM_
          ( \method -> do
              response <- post manager (base <> "/rpc") (callBody method)
              _ <- expectRpcFailure (-32003) response
              pure ()
          )
          [ "CreateTaskPushNotificationConfig"
          , "GetTaskPushNotificationConfig"
          , "ListTaskPushNotificationConfigs"
          , "DeleteTaskPushNotificationConfig"
          ]

    it "refuses the extended card with -32004 and -32007" $ do
      withTestServerCard cardWithoutCapabilities $ \_ manager base -> do
        response <- post manager (base <> "/rpc") (callBody "GetExtendedAgentCard")
        _ <- expectRpcFailure (-32004) response
        pure ()
      withTestServerCard cardWithExtendedCard $ \_ manager base -> do
        response <- post manager (base <> "/rpc") (callBody "GetExtendedAgentCard")
        failure <- expectRpcFailure (-32007) response
        rpcErrorData failure `shouldBe` Just (errorInfo "EXTENDED_AGENT_CARD_NOT_CONFIGURED")

    it "requires the geolocation extension header with -32008" $ do
      let uri = "https://example.com/extensions/geolocation/v1"
      withTestServerCard (cardWithExtension True) $ \store manager base -> do
        missing <- post manager (base <> "/rpc") getTaskBody
        _ <- expectRpcFailure (-32008) missing
        announced <- postWithHeaders manager (base <> "/rpc") [(versionHeader, "1.0"), (extensionsHeader, BC.pack uri)] getTaskBody
        _ <- expectRpcFailure (-32001) announced
        spaced <- postWithHeaders manager (base <> "/rpc") [(versionHeader, "1.0"), (extensionsHeader, BC.pack ("  " <> uri <> " "))] getTaskBody
        _ <- expectRpcFailure (-32001) spaced
        listed <-
          postWithHeaders
            manager
            (base <> "/rpc")
            [(versionHeader, "1.0"), (extensionsHeader, BC.pack ("https://other.example/v1, " <> uri))]
            getTaskBody
        _ <- expectRpcFailure (-32001) listed
        refused <- post manager (base <> "/rpc") sendStreamingBody
        _ <- expectRpcFailure (-32008) refused
        listing <- taskStoreList store (TaskFilter Nothing Nothing Nothing) 1 Nothing
        case listing of
          Left problem -> expectationFailure ("the store cannot be listed: " <> show problem)
          Right page -> pageTotalSize page `shouldBe` 0
      withTestServerCard (cardWithExtension False) $ \_ manager base -> do
        response <- post manager (base <> "/rpc") getTaskBody
        _ <- expectRpcFailure (-32001) response
        pure ()

  describe "the task lifecycle" $ do
    it "opens a task, publishes an artifact and completes with the incoming then done messages" $
      withTestServerHandler newTaskHandler $ \store manager base -> do
        response <- post manager (base <> "/rpc") sendMessageBody
        task <- expectSendTask response
        taskContextId task `shouldBe` Just "c1"
        statusState (taskStatus task) `shouldBe` TaskCompleted
        fmap artifactId (fromMaybe [] (taskArtifacts task)) `shouldBe` ["a1"]
        case taskHistory task of
          Nothing -> expectationFailure "the task holds no history"
          Just history -> map messageId history `shouldBe` ["m1", "done"]
        stored <- taskStoreGet store (taskId task)
        fmap (statusState . taskStatus) stored `shouldBe` Just TaskCompleted

    it "resumes an input-required task with a second message" $
      withTestServerHandler inputRequiredHandler $ \store manager base -> do
        first <- post manager (base <> "/rpc") sendMessageBody
        waiting <- expectSendTask first
        statusState (taskStatus waiting) `shouldBe` TaskInputRequired
        storedWaiting <- taskStoreGet store (taskId waiting)
        fmap (map messageId . fromMaybe [] . taskHistory) storedWaiting `shouldBe` Just ["m1", "q1"]
        second <- post manager (base <> "/rpc") (sendMessageToTaskBody (taskId waiting) "m2")
        completed <- expectSendTask second
        statusState (taskStatus completed) `shouldBe` TaskCompleted
        case taskHistory completed of
          Nothing -> expectationFailure "the task holds no history"
          Just history -> map messageId history `shouldBe` ["m1", "q1", "m2"]
        stored <- taskStoreGet store (taskId waiting)
        fmap (map messageId . fromMaybe [] . taskHistory) stored `shouldBe` Just ["m1", "q1", "m2"]

    it "refuses a message to a terminal task with -32004" $
      withTestServerHandler newTaskHandler $ \store manager base -> do
        response <- post manager (base <> "/rpc") sendMessageBody
        task <- expectSendTask response
        statusState (taskStatus task) `shouldBe` TaskCompleted
        refused <- post manager (base <> "/rpc") (sendMessageToTaskBody (taskId task) "m2")
        failure <- expectRpcFailure (-32004) refused
        errorOf failure `shouldBe` Just UnsupportedOperationError
        stored <- taskStoreGet store (taskId task)
        fmap (map messageId . fromMaybe [] . taskHistory) stored `shouldBe` Just ["m1", "done"]

    it "answers -32001 and -32602 for an unknown task and a mismatched context" $
      withTestServerHandler newTaskHandler $ \store manager base -> do
        unknown <- post manager (base <> "/rpc") (sendMessageToTaskBody "nonexistent-task-id" "m1")
        notFound <- expectRpcFailure (-32001) unknown
        errorOf notFound `shouldBe` Just TaskNotFoundError
        taskIdValue <- newId
        let existing =
              Task
                { taskId = taskIdValue
                , taskContextId = Just "c1"
                , taskStatus = TaskStatus TaskWorking Nothing Nothing
                , taskArtifacts = Nothing
                , taskHistory = Just []
                , taskMetadata = Nothing
                }
        taskStorePut store existing
        mismatched <- post manager (base <> "/rpc") (sendMessageToTaskContextBody taskIdValue "c2" "m2")
        invalid <- expectRpcFailure (-32602) mismatched
        errorOf invalid `shouldBe` Just InvalidParamsError
        stored <- taskStoreGet store taskIdValue
        fmap (map messageId . fromMaybe [] . taskHistory) stored `shouldBe` Just []

    it "fails a task with boom when the handler throws" $
      withTestServerHandler failingHandler $ \store manager base -> do
        response <- post manager (base <> "/rpc") sendMessageBody
        task <- expectSendTask response
        statusState (taskStatus task) `shouldBe` TaskFailed
        fmap messageText (statusMessage (taskStatus task)) `shouldSatisfy` maybe False (T.isInfixOf "boom")
        stored <- taskStoreGet store (taskId task)
        fmap (statusState . taskStatus) stored `shouldBe` Just TaskFailed

    it "waits for a second run of one task before it starts" $ do
      firstStarted <- newEmptyMVar
      releaseFirst <- newEmptyMVar
      secondStarted <- newEmptyMVar
      let handler = AgentHandler $ \job ->
            if messageId (jobMessage job) == "m1"
              then do
                putMVar firstStarted ()
                takeMVar releaseFirst
                pure (OutcomeCompleted Nothing)
              else do
                putMVar secondStarted ()
                pure (OutcomeCompleted Nothing)
      withTestServerHandler handler $ \store manager base -> do
        taskIdValue <- newId
        let existing =
              Task
                { taskId = taskIdValue
                , taskContextId = Just "c1"
                , taskStatus = TaskStatus TaskWorking Nothing Nothing
                , taskArtifacts = Nothing
                , taskHistory = Just []
                , taskMetadata = Nothing
                }
        taskStorePut store existing
        first <- async (post manager (base <> "/rpc") (sendMessageToTaskBody taskIdValue "m1"))
        takeMVar firstStarted
        second <- async (post manager (base <> "/rpc") (sendMessageToTaskBody taskIdValue "m2"))
        tooEarly <- timeout 100000 (takeMVar secondStarted)
        tooEarly `shouldBe` Nothing
        putMVar releaseFirst ()
        _ <- wait first
        _ <- wait second
        takeMVar secondStarted
        stored <- taskStoreGet store taskIdValue
        fmap (map messageId . fromMaybe [] . taskHistory) stored `shouldBe` Just ["m1", "m2"]

  describe "the send modes" $ do
    it "waits 50 milliseconds and returns the completed task" $
      withTestServerHandler slowHandler $ \_ manager base -> do
        response <- post manager (base <> "/rpc") sendMessageBody
        task <- expectSendTask response
        statusState (taskStatus task) `shouldBe` TaskCompleted

    it "returns submitted or working and a later get is completed" $
      withTestServerHandler slowHandler $ \_ manager base -> do
        response <- post manager (base <> "/rpc") sendMessageImmediatelyBody
        task <- expectSendTask response
        statusState (taskStatus task) `shouldSatisfy` (`elem` [TaskSubmitted, TaskWorking])
        completed <- timeout 2000000 (awaitCompleted manager base (taskId task))
        case completed of
          Nothing -> expectationFailure "the task did not complete"
          Just final -> statusState (taskStatus final) `shouldBe` TaskCompleted

    it "answers a direct message and creates no task" $
      withTestServerHandler directHandler $ \store manager base -> do
        response <- post manager (base <> "/rpc") sendMessageBody
        message <- expectSendMessage response
        messageText message `shouldBe` "direct answer"
        listing <- taskStoreList store (TaskFilter Nothing Nothing Nothing) 1 Nothing
        case listing of
          Left problem -> expectationFailure ("the store cannot be listed: " <> show problem)
          Right page -> pageTotalSize page `shouldBe` 0

    it "answers a direct message even when the send returns immediately" $
      withTestServerHandler directHandler $ \store manager base -> do
        response <- post manager (base <> "/rpc") sendMessageImmediatelyBody
        message <- expectSendMessage response
        messageText message `shouldBe` "direct answer"
        listing <- taskStoreList store (TaskFilter Nothing Nothing Nothing) 1 Nothing
        case listing of
          Left problem -> expectationFailure ("the store cannot be listed: " <> show problem)
          Right page -> pageTotalSize page `shouldBe` 0

-- | Poll a task until it reaches 'TaskCompleted'.
awaitCompleted :: Manager -> String -> Text -> IO Task
awaitCompleted manager base identifier = do
  response <- post manager (base <> "/rpc") (getTaskBodyFor identifier)
  task <- expectGetTask response
  if statusState (taskStatus task) == TaskCompleted
    then pure task
    else threadDelay 20000 >> awaitCompleted manager base identifier

-- | A strict body as a lazy one.
bytes :: String -> LBS.ByteString
bytes = LBS.fromStrict . BC.pack
