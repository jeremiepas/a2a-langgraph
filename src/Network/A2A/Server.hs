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

import Data.Aeson (FromJSON, Result (..), Value (..), eitherDecodeStrict', encode, fromJSON, toJSON)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (UTCTime)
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
import Network.A2A.TaskStore (TaskStore, taskStoreGet)
import Network.A2A.Types
  ( AgentCard (..)
  , AgentCapabilities (..)
  , AgentExtension (..)
  , CancelTaskRequest
  , GetTaskRequest (..)
  , ListTasksRequest
  , Message
  , SendMessageConfiguration
  , SendMessageRequest
  , StreamResponse
  , SubscribeToTaskRequest
  , Task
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
  )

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

-- | A server ready to answer requests.
data Server = Server
  { serverConfig :: ServerConfig
  -- ^ The configuration the server was built from.
  }

-- | Build a server from its configuration.
newServer :: ServerConfig -> IO Server
newServer config = pure (Server {serverConfig = config})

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

-- | The JSON-RPC route: read a body no larger than the configured bound and answer it with one
-- JSON-RPC object. A body above the bound is refused with 413 before it is read.
rpcRoute :: Server -> Request -> IO Response
rpcRoute server request = do
  body <- readRequestBytes (serverMaxRequestBytes (serverConfig server)) request
  case body of
    Nothing -> pure (responseLBS status413 [] "")
    Just bytes -> do
      answer <- answerBody server (requestGates request) bytes
      pure (responseLBS status200 [(hContentType, "application/json")] (encode answer))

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
answerBody :: Server -> RequestGates -> ByteString -> IO RpcResponse
answerBody server gates bytes =
  case eitherDecodeStrict' bytes :: Either String Value of
    Left _ -> pure (failureResponse Null JsonParseError)
    Right value -> answerValue server gates value

-- | Answer one decoded JSON value: the version and the extensions are checked before the JSON-RPC
-- envelope and the method, and an object that is not a JSON-RPC 2.0 request is refused.
answerValue :: Server -> RequestGates -> Value -> IO RpcResponse
answerValue server gates = \case
  Object object -> do
    let identifier = fromMaybe Null (KM.lookup "id" object)
    case negotiate (gatesVersionHeader gates) (gatesVersionParameter gates) of
      Left failure -> pure (failureResponse identifier failure)
      Right _ -> answerCall server gates identifier object
  _ -> pure (failureResponse Null InvalidRequestError)

-- | Answer a JSON-RPC 2.0 object: the required extensions are checked, then the method must be a
-- text, and dispatch decides the rest.
answerCall :: Server -> RequestGates -> Value -> KM.KeyMap Value -> IO RpcResponse
answerCall server gates identifier object =
  case KM.lookup "jsonrpc" object of
    Just (String "2.0") ->
      case missingRequiredExtension (serverCard (serverConfig server)) (gatesExtensions gates) of
        Just _ -> pure (failureResponse identifier ExtensionSupportRequiredError)
        Nothing -> case KM.lookup "method" object of
          Just (String method) -> dispatch server identifier method (KM.lookup "params" object)
          _ -> pure (failureResponse identifier InvalidRequestError)
    _ -> pure (failureResponse identifier InvalidRequestError)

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
dispatch :: Server -> Value -> Text -> Maybe Value -> IO RpcResponse
dispatch server identifier method params = case method of
  "CreateTaskPushNotificationConfig" -> pushNotification
  "GetTaskPushNotificationConfig" -> pushNotification
  "ListTaskPushNotificationConfigs" -> pushNotification
  "DeleteTaskPushNotificationConfig" -> pushNotification
  "GetExtendedAgentCard" -> extendedAgentCard
  "GetTask" -> handleGetTask server identifier params
  "SendMessage" -> notImplemented (validateParams @SendMessageRequest "message" params)
  "SendStreamingMessage" -> streaming (notImplemented (validateParams @SendMessageRequest "message" params))
  "ListTasks" -> notImplemented (validateParams @ListTasksRequest "params" params)
  "CancelTask" -> notImplemented (validateParams @CancelTaskRequest "id" params)
  "SubscribeToTask" -> streaming (notImplemented (validateParams @SubscribeToTaskRequest "id" params))
  _ -> pure (failureResponse identifier MethodNotFoundError)
  where
    capabilities = cardCapabilities (serverCard (serverConfig server))

    pushNotification = pure (failureResponse identifier PushNotificationNotSupportedError)

    streaming action
      | capabilityStreaming capabilities == Just True = action
      | otherwise = pure (failureResponse identifier UnsupportedOperationError)

    extendedAgentCard
      | capabilityExtendedAgentCard capabilities == Just True =
          pure (failureResponse identifier ExtendedAgentCardNotConfiguredError)
      | otherwise = pure (failureResponse identifier UnsupportedOperationError)

    notImplemented checked = case checked of
      Left failure -> pure (RpcFailure identifier failure)
      Right _ -> pure (failureResponse identifier InternalError)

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
