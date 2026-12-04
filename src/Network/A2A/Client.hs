-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | The client of the Agent2Agent (A2A) protocol over @http-client@.
module Network.A2A.Client
  ( -- * The client
    Client

    -- * The selected interface
  , Endpoint (..)

    -- * Failures
  , ClientError (..)

    -- * Discovery
  , fetchAgentCard
  , clientFromCard
  , newClient
  , withClientHeaders

    -- * Sending messages
  , sendMessage
  , sendStreamingMessage

    -- * Getting, listing, subscribing and canceling tasks
  , getTask
  , listTasks
  , cancelTask
  , subscribeToTask
  ) where

import Control.Exception (try)
import Data.Aeson
  ( FromJSON
  , Result (..)
  , Value (..)
  , eitherDecode
  , eitherDecodeStrict'
  , encode
  , fromJSON
  , toJSON
  )
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Network.A2A.Internal.Sse (feed)
import Network.A2A.JsonRpc
  ( A2AError (..)
  , ProtocolVersion (..)
  , RpcError
  , RpcRequest (..)
  , RpcResponse (..)
  , parseVersion
  , protocolBinding
  , protocolVersion
  )
import Network.A2A.Types hiding (listTasks, sendMessage)
import Network.HTTP.Client
  ( BodyReader
  , HttpException
  , Manager
  , Request (..)
  , RequestBody (..)
  , Response
  , brRead
  , httpLbs
  , parseRequest
  , responseBody
  , responseHeaders
  , responseStatus
  , withResponse
  )
import Network.HTTP.Types.Header (HeaderName, hAccept, hContentType)
import Network.HTTP.Types.Method (methodPost)
import Network.HTTP.Types.Status (Status, statusIsSuccessful)

-- | The request header that names the protocol version the client speaks.
versionHeader :: HeaderName
versionHeader = "A2A-Version"

-- | The client of an agent: the manager it asks through, the card it discovered, the interface it
-- selected and the identifiers it gives its calls.
data Client = Client
  { clientManager :: Manager
  -- ^ The @http-client@ manager every call goes through.
  , clientCard :: AgentCard
  -- ^ The card the client discovered and keeps.
  , clientEndpoint :: Endpoint
  -- ^ The interface selected from the card.
  , clientHeaders :: [(HeaderName, ByteString)]
  -- ^ The headers the caller adds to every request.
  , clientIdSource :: IO Value
  -- ^ Where the identifier of a call comes from; two calls never share one.
  }

-- | One way to reach an agent: the address of the selected interface and the tenant it serves.
data Endpoint = Endpoint
  { endpointUrl :: Text
  -- ^ The absolute URL of the selected interface.
  , endpointTenant :: Maybe Text
  -- ^ The tenant of the interface, or 'Nothing' when it serves none.
  }
  deriving stock (Eq, Show)

-- | Why a call failed. The five failures a caller can tell apart are a transport fault, an HTTP
-- status other than a success, an answer it cannot decode, a JSON-RPC error and a truncated event
-- stream. Two more name a capability the card does not declare and a card without a usable interface.
data ClientError
  = -- | The request did not reach the server, or the connection failed.
    ClientTransportError HttpException
  | -- | The server answered an HTTP status other than a success.
    ClientStatusError Status (Maybe ByteString)
  | -- | The answer is not the JSON the protocol asks for.
    ClientDecodeError Text
  | -- | The server answered a JSON-RPC error.
    ClientRpcError RpcError
  | -- | The event stream ended in the middle of an event.
    ClientStreamError Text
  | -- | The card does not declare the capability the call needs.
    ClientCapabilityError A2AError
  | -- | The card holds no interface the client can speak.
    ClientNoInterface [AgentInterface]
  deriving stock (Show)

-- | Fetch the agent card at @\<base URL\>\/.well-known\/agent-card.json@. A failure to reach the
-- server, an HTTP status other than a success and a card that cannot be decoded are distinct errors.
fetchAgentCard :: Manager -> Text -> IO (Either ClientError AgentCard)
fetchAgentCard manager base = do
  let url = T.dropWhileEnd (== '/') base <> "/.well-known/agent-card.json"
      headers =
        [ (hAccept, "application/json")
        , (versionHeader, encodeUtf8 protocolVersion)
        ]
  outcome <-
    try (do
      request <- parseRequest (T.unpack url)
      httpLbs request {requestHeaders = headers <> requestHeaders request} manager
    ) :: IO (Either HttpException (Response LBS.ByteString))
  pure $ case outcome of
    Left exception -> Left (ClientTransportError exception)
    Right response
      | not (statusIsSuccessful (responseStatus response)) ->
          Left (ClientStatusError (responseStatus response) (Just (LBS.toStrict (responseBody response))))
      | otherwise ->
          case eitherDecode (responseBody response) of
            Left problem -> Left (ClientDecodeError (T.pack problem))
            Right card -> Right card

-- | Build a client from a card the caller already holds, selecting the first interface whose binding
-- is @JSONRPC@, compared case-insensitively, and whose major and minor version are @1.0@. A card
-- without such an interface is 'ClientNoInterface'.
clientFromCard :: Manager -> AgentCard -> Either ClientError Client
clientFromCard manager card =
  case selectedEndpoint card of
    Nothing -> Left (ClientNoInterface (cardSupportedInterfaces card))
    Just endpoint ->
      Right
        Client
          { clientManager = manager
          , clientCard = card
          , clientEndpoint = endpoint
          , clientHeaders = []
          , clientIdSource = String <$> newId
          }

-- | Fetch the card of a server and select its interface.
newClient :: Manager -> Text -> IO (Either ClientError Client)
newClient manager base = do
  fetched <- fetchAgentCard manager base
  pure (fetched >>= clientFromCard manager)

-- | Add headers the caller needs, such as @Authorization@, to every request the client makes. When
-- the client already has a header of the same name, the one added here wins.
withClientHeaders :: [(HeaderName, ByteString)] -> Client -> Client
withClientHeaders headers client =
  client {clientHeaders = headers <> clientHeaders client}

-- | The first interface of the card the client can speak, or 'Nothing' when there is none.
selectedEndpoint :: AgentCard -> Maybe Endpoint
selectedEndpoint card =
  listToMaybe
    [ Endpoint {endpointUrl = interfaceUrl interface, endpointTenant = interfaceTenant interface}
    | interface <- cardSupportedInterfaces card
    , T.toCaseFold (interfaceProtocolBinding interface) == T.toCaseFold protocolBinding
    , parseVersion (interfaceProtocolVersion interface) == Right (ProtocolVersion 1 0)
    ]

-- | Send a message through @SendMessage@ and answer with the task the agent created or the direct
-- message it answered with. The tenant of the selected interface is copied into the parameters.
sendMessage :: Client -> SendMessageRequest -> IO (Either ClientError SendMessageResponse)
sendMessage client request =
  rpcResult client "SendMessage" (toJSON (request {sendTenant = endpointTenant (clientEndpoint client)}))

-- | Send a message through @SendStreamingMessage@ and hand every event to the callback, in order,
-- until the stream closes. A card that does not declare streaming is refused before any request.
sendStreamingMessage :: Client -> SendMessageRequest -> (StreamResponse -> IO ()) -> IO (Either ClientError ())
sendStreamingMessage client request callback
  | streamingSupported client =
      streamResult
        client
        "SendStreamingMessage"
        (toJSON (request {sendTenant = endpointTenant (clientEndpoint client)}))
        callback
  | otherwise = pure (Left (ClientCapabilityError UnsupportedOperationError))

-- | Subscribe to the events of a task through @SubscribeToTask@, handing every event to the callback
-- in order until the stream closes. A card that does not declare streaming is refused before any
-- request.
subscribeToTask :: Client -> Text -> (StreamResponse -> IO ()) -> IO (Either ClientError ())
subscribeToTask client identifier callback
  | streamingSupported client =
      streamResult
        client
        "SubscribeToTask"
        (toJSON (SubscribeToTaskRequest {subscribeTenant = endpointTenant (clientEndpoint client), subscribeTaskId = identifier}))
        callback
  | otherwise = pure (Left (ClientCapabilityError UnsupportedOperationError))

-- | Get a task through @GetTask@, keeping at most the last that many history messages. The tenant of
-- the selected interface is copied into the parameters.
getTask :: Client -> Text -> Maybe Int -> IO (Either ClientError Task)
getTask client identifier historyLength =
  rpcResult
    client
    "GetTask"
    ( toJSON
        GetTaskRequest
          { getTaskTenant = endpointTenant (clientEndpoint client)
          , getTaskId = identifier
          , getTaskHistoryLength = historyLength
          }
    )

-- | List tasks through @ListTasks@, with the filter and the page of the request. The tenant of the
-- selected interface is copied into the parameters.
listTasks :: Client -> ListTasksRequest -> IO (Either ClientError ListTasksResponse)
listTasks client request =
  rpcResult
    client
    "ListTasks"
    (toJSON (request {listTenant = endpointTenant (clientEndpoint client)}))

-- | Cancel a task through @CancelTask@ and answer with the task the server answers with. The tenant
-- of the selected interface is copied into the parameters.
cancelTask :: Client -> Text -> IO (Either ClientError Task)
cancelTask client identifier =
  rpcResult
    client
    "CancelTask"
    ( toJSON
        CancelTaskRequest
          { cancelTaskTenant = endpointTenant (clientEndpoint client)
          , cancelTaskId = identifier
          , cancelTaskMetadata = Nothing
          }
    )

-- | Whether the card of the client declares streaming.
streamingSupported :: Client -> Bool
streamingSupported client =
  capabilityStreaming (cardCapabilities (clientCard client)) == Just True

-- | Make one JSON-RPC call and decode its result.
rpcResult :: (FromJSON a) => Client -> Text -> Value -> IO (Either ClientError a)
rpcResult client method params = do
  answer <- rpcCall client method params
  pure (answer >>= decodeResult)

-- | Make one JSON-RPC call and answer with the result member of a successful answer.
rpcCall :: Client -> Text -> Value -> IO (Either ClientError Value)
rpcCall client method params = do
  identifier <- clientIdSource client
  let call = RpcRequest identifier method (Just params)
      headers =
        [ (hContentType, "application/json")
        , (hAccept, "application/json")
        , (versionHeader, encodeUtf8 protocolVersion)
        ]
          <> clientHeaders client
  outcome <-
    try (do
      request <- parseRequest (T.unpack (endpointUrl (clientEndpoint client)))
      httpLbs
        request
          { method = methodPost
          , requestHeaders = headers <> requestHeaders request
          , requestBody = RequestBodyLBS (encode call)
          }
        (clientManager client)
    ) :: IO (Either HttpException (Response LBS.ByteString))
  pure $ case outcome of
    Left exception -> Left (ClientTransportError exception)
    Right response
      | not (statusIsSuccessful (responseStatus response)) ->
          Left (ClientStatusError (responseStatus response) (Just (LBS.toStrict (responseBody response))))
      | otherwise ->
          case eitherDecode (responseBody response) of
            Left problem -> Left (ClientDecodeError (T.pack problem))
            Right (RpcFailure _ failure) -> Left (ClientRpcError failure)
            Right (RpcResult _ result) -> Right result

-- | Make one streaming JSON-RPC call and hand every event of the answer to the callback, in the order
-- the server sent it, until the stream closes.
streamResult :: Client -> Text -> Value -> (StreamResponse -> IO ()) -> IO (Either ClientError ())
streamResult client method params callback = do
  identifier <- clientIdSource client
  let call = RpcRequest identifier method (Just params)
      headers =
        [ (hContentType, "application/json")
        , (hAccept, "text/event-stream")
        , (versionHeader, encodeUtf8 protocolVersion)
        ]
          <> clientHeaders client
  outcome <-
    try (do
      request <- parseRequest (T.unpack (endpointUrl (clientEndpoint client)))
      withResponse
        request
          { method = methodPost
          , requestHeaders = headers <> requestHeaders request
          , requestBody = RequestBodyLBS (encode call)
          }
        (clientManager client)
        (readStream callback)
    ) :: IO (Either HttpException (Either ClientError ()))
  pure $ case outcome of
    Left exception -> Left (ClientTransportError exception)
    Right result -> result

-- | Read the event stream of one answer and hand each event to the callback until the body ends. An
-- answer that is a single JSON document instead of an event stream, as a subscription to a finished
-- task gets, is read as the JSON-RPC error it carries.
readStream :: (StreamResponse -> IO ()) -> Response BodyReader -> IO (Either ClientError ())
readStream callback response
  | not (statusIsSuccessful (responseStatus response)) =
      pure (Left (ClientStatusError (responseStatus response) Nothing))
  | isEventStream = readChunks callback (responseBody response) BS.empty
  | otherwise = readJsonAnswer (responseBody response)
  where
    isEventStream =
      maybe False (BS.isPrefixOf "text/event-stream") (lookup hContentType (responseHeaders response))

    readChunks readEvent body pending = do
      chunk <- brRead body
      if BS.null chunk
        then
          if BS.null pending
            then pure (Right ())
            else pure (Left (ClientStreamError "the event stream ended in the middle of an event"))
        else do
          let (events, rest) = feed pending chunk
          outcome <- deliver readEvent events
          case outcome of
            Left failure -> pure (Left failure)
            Right () -> readChunks readEvent body rest

    readJsonAnswer body = do
      chunks <- readAll body
      pure $ case eitherDecode (LBS.fromChunks chunks) of
        Left problem -> Left (ClientDecodeError (T.pack problem))
        Right (RpcFailure _ failure) -> Left (ClientRpcError failure)
        Right (RpcResult _ _) ->
          Left (ClientDecodeError "the server answered with JSON instead of an event stream")

    readAll body = go []
      where
        go chunks = do
          chunk <- brRead body
          if BS.null chunk
            then pure (reverse chunks)
            else go (chunk : chunks)

-- | Hand a list of event payloads to the callback, in order, stopping at the first failure.
deliver :: (StreamResponse -> IO ()) -> [ByteString] -> IO (Either ClientError ())
deliver callback = \case
  [] -> pure (Right ())
  event : rest ->
    case eitherDecodeStrict' event :: Either String RpcResponse of
      Left problem -> pure (Left (ClientDecodeError (T.pack problem)))
      Right (RpcFailure _ failure) -> pure (Left (ClientRpcError failure))
      Right (RpcResult _ result) ->
        case fromJSON result of
          Error problem -> pure (Left (ClientDecodeError (T.pack problem)))
          Success decoded -> callback decoded >> deliver callback rest

-- | Decode the result member of a successful answer.
decodeResult :: (FromJSON a) => Value -> Either ClientError a
decodeResult result = case fromJSON result of
  Success decoded -> Right decoded
  Error problem -> Left (ClientDecodeError (T.pack problem))

