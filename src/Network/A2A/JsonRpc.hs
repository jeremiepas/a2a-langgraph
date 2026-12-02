-- | The JSON-RPC 2.0 envelope of the protocol and its errors.
--
-- A request names one of the methods of the protocol (@SendMessage@, @GetTask@ and so on) and
-- carries its parameters; an answer carries a result or an error. The errors of the protocol have
-- codes of their own, from @-32001@ to @-32009@, next to the standard codes of JSON-RPC.
module Network.A2A.JsonRpc
  ( -- * Protocol version
    protocolVersion
  , protocolBinding

    -- * Envelope
  , RpcRequest (..)
  , RpcResponse (..)
  , RpcError (..)

    -- * Errors
  , A2AError (..)
  , errorCode
  , errorFromCode
  , errorReason
  , standardMessage
  , rpcError
  , errorOf
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Network.A2A.Internal.Json

-- | The version of the protocol this library speaks, as sent in the @A2A-Version@ header: @1.0@.
protocolVersion :: Text
protocolVersion = "1.0"

-- | The name of the binding this library speaks, as an agent card writes it: @JSONRPC@.
protocolBinding :: Text
protocolBinding = "JSONRPC"

-- | A call of a method.
data RpcRequest = RpcRequest
  { requestId :: Value
  -- ^ A text, a number or null; the answer carries it back.
  , requestMethod :: Text
  , requestParams :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON RpcRequest where
  toJSON request =
    objectOf
      [ "jsonrpc" .=! ("2.0" :: Text)
      , "id" .=! requestId request
      , "method" .=! requestMethod request
      , "params" .=? requestParams request
      ]

instance FromJSON RpcRequest where
  parseJSON = withObject "RpcRequest" $ \o -> do
    version <- o .: "jsonrpc"
    if version /= ("2.0" :: Text)
      then fail "jsonrpc must be \"2.0\""
      else RpcRequest (fromMaybe Null (KM.lookup "id" o)) <$> o .: "method" <*> o .:? "params"

-- | Why a call failed.
data RpcError = RpcError
  { rpcErrorCode :: Int
  , rpcErrorMessage :: Text
  , rpcErrorData :: Maybe Value
  -- ^ Details: a list of objects that each say their type under @\@type@.
  }
  deriving stock (Eq, Show)

instance ToJSON RpcError where
  toJSON failure =
    objectOf
      [ "code" .=! rpcErrorCode failure
      , "message" .=! rpcErrorMessage failure
      , "data" .=? rpcErrorData failure
      ]

instance FromJSON RpcError where
  parseJSON = withObject "RpcError" $ \o ->
    RpcError <$> o .: "code" <*> textField o "message" <*> o .:? "data"

-- | The answer to a call, with the identifier of the call.
data RpcResponse
  = RpcResult Value Value
  | RpcFailure Value RpcError
  deriving stock (Eq, Show)

instance ToJSON RpcResponse where
  toJSON = \case
    RpcResult identifier result -> object ["jsonrpc" .= ("2.0" :: Text), "id" .= identifier, "result" .= result]
    RpcFailure identifier failure -> object ["jsonrpc" .= ("2.0" :: Text), "id" .= identifier, "error" .= failure]

instance FromJSON RpcResponse where
  parseJSON = withObject "RpcResponse" $ \o -> do
    let identifier = fromMaybe Null (KM.lookup "id" o)
    case (KM.lookup "error" o, KM.lookup "result" o) of
      (Just failure, _) | failure /= Null -> RpcFailure identifier <$> parseJSON failure
      (_, Just result) -> pure (RpcResult identifier result)
      _ -> fail "a JSON-RPC response holds neither result nor error"

-- | The errors of JSON-RPC and of the protocol.
data A2AError
  = -- | @-32700@: the request is not JSON.
    JsonParseError
  | -- | @-32600@: the JSON is not a request.
    InvalidRequestError
  | -- | @-32601@
    MethodNotFoundError
  | -- | @-32602@
    InvalidParamsError
  | -- | @-32603@
    InternalError
  | -- | @-32001@: no task has this identifier.
    TaskNotFoundError
  | -- | @-32002@: the task already ended.
    TaskNotCancelableError
  | -- | @-32003@
    PushNotificationNotSupportedError
  | -- | @-32004@: the agent does not do this, or not on a task in this state.
    UnsupportedOperationError
  | -- | @-32005@
    ContentTypeNotSupportedError
  | -- | @-32006@
    InvalidAgentResponseError
  | -- | @-32007@
    ExtendedAgentCardNotConfiguredError
  | -- | @-32008@: the agent requires an extension the client did not name.
    ExtensionSupportRequiredError
  | -- | @-32009@: the agent does not speak the version the client asked for.
    VersionNotSupportedError
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The JSON-RPC code of an error.
errorCode :: A2AError -> Int
errorCode = \case
  JsonParseError -> -32700
  InvalidRequestError -> -32600
  MethodNotFoundError -> -32601
  InvalidParamsError -> -32602
  InternalError -> -32603
  TaskNotFoundError -> -32001
  TaskNotCancelableError -> -32002
  PushNotificationNotSupportedError -> -32003
  UnsupportedOperationError -> -32004
  ContentTypeNotSupportedError -> -32005
  InvalidAgentResponseError -> -32006
  ExtendedAgentCardNotConfiguredError -> -32007
  ExtensionSupportRequiredError -> -32008
  VersionNotSupportedError -> -32009

-- | The error a code stands for, when it is one this library knows.
errorFromCode :: Int -> Maybe A2AError
errorFromCode code = case [e | e <- [minBound .. maxBound], errorCode e == code] of
  found : _ -> Just found
  [] -> Nothing

-- | The reason an error of the protocol gives in its details, for example @TASK_NOT_FOUND@.
-- Nothing for the errors of JSON-RPC itself.
errorReason :: A2AError -> Maybe Text
errorReason = \case
  TaskNotFoundError -> Just "TASK_NOT_FOUND"
  TaskNotCancelableError -> Just "TASK_NOT_CANCELABLE"
  PushNotificationNotSupportedError -> Just "PUSH_NOTIFICATION_NOT_SUPPORTED"
  UnsupportedOperationError -> Just "UNSUPPORTED_OPERATION"
  ContentTypeNotSupportedError -> Just "CONTENT_TYPE_NOT_SUPPORTED"
  InvalidAgentResponseError -> Just "INVALID_AGENT_RESPONSE"
  ExtendedAgentCardNotConfiguredError -> Just "EXTENDED_AGENT_CARD_NOT_CONFIGURED"
  ExtensionSupportRequiredError -> Just "EXTENSION_SUPPORT_REQUIRED"
  VersionNotSupportedError -> Just "VERSION_NOT_SUPPORTED"
  _ -> Nothing

-- | The message of an error when nothing more precise is known.
standardMessage :: A2AError -> Text
standardMessage = \case
  JsonParseError -> "Invalid JSON payload"
  InvalidRequestError -> "Request payload validation error"
  MethodNotFoundError -> "Method not found"
  InvalidParamsError -> "Invalid parameters"
  InternalError -> "Internal error"
  TaskNotFoundError -> "Task not found"
  TaskNotCancelableError -> "Task cannot be canceled"
  PushNotificationNotSupportedError -> "Push notifications are not supported"
  UnsupportedOperationError -> "This operation is not supported"
  ContentTypeNotSupportedError -> "Incompatible content types"
  InvalidAgentResponseError -> "Invalid agent response"
  ExtendedAgentCardNotConfiguredError -> "Extended agent card is not configured"
  ExtensionSupportRequiredError -> "A required extension is not supported by the client"
  VersionNotSupportedError -> "Protocol version is not supported"

-- | The error object of an error, with a message. An error of the protocol gets the detail the
-- protocol asks for: its reason, in the domain @a2a-protocol.org@.
rpcError :: A2AError -> Text -> RpcError
rpcError failure message = RpcError (errorCode failure) message (details <$> errorReason failure)
  where
    details reason =
      toJSON
        [ object
            [ "@type" .= ("type.googleapis.com/google.rpc.ErrorInfo" :: Text)
            , "reason" .= reason
            , "domain" .= ("a2a-protocol.org" :: Text)
            ]
        ]

-- | The error an error object stands for, when its code is one this library knows.
errorOf :: RpcError -> Maybe A2AError
errorOf = errorFromCode . rpcErrorCode
