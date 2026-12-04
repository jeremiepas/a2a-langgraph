-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | The JSON-RPC 2.0 envelope of the Agent2Agent (A2A) protocol and its errors.
module Network.A2A.JsonRpc
  ( -- * Calls
    RpcRequest (..)

    -- * Answers
  , RpcResponse (..)
  , RpcError (..)

    -- * Errors
  , A2AError (..)
  , errorCode
  , errorFromCode
  , errorReason
  , standardMessage
  , rpcError
  , rpcErrorWith
  , invalidParams
  , errorOf

    -- * The protocol version
  , protocolVersion
  , protocolBinding
  , ProtocolVersion (..)
  , parseVersion
  , negotiate
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), withObject, (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (fromMaybe)
import Data.Text (Text, splitOn)
import Data.Text qualified as T
import Network.A2A.Internal.Json (objectOf, (.=!), (.=?))
import Text.Read (readMaybe)

-- | The version every call and every answer of JSON-RPC 2.0 names.
jsonRpcVersion :: Text
jsonRpcVersion = "2.0"

-- | A call of a method: the version @2.0@, an identifier, the name of the method and its optional
-- parameters. The identifier is a text, a number or null, and an answer carries it back unchanged.
data RpcRequest = RpcRequest
  { requestId :: Value
  -- ^ The identifier the answer carries back; a text, a number or null.
  , requestMethod :: Text
  -- ^ The name of the method, for example @SendMessage@.
  , requestParams :: Maybe Value
  -- ^ The parameters of the call, or 'Nothing' when it takes none.
  }
  deriving stock (Eq, Show)

instance ToJSON RpcRequest where
  toJSON request =
    objectOf
      [ "jsonrpc" .=! jsonRpcVersion
      , "id" .=! requestId request
      , "method" .=! requestMethod request
      , "params" .=? requestParams request
      ]

instance FromJSON RpcRequest where
  parseJSON = withObject "RpcRequest" $ \o -> do
    version <- o .: "jsonrpc"
    if version == jsonRpcVersion
      then RpcRequest (fromMaybe Null (KM.lookup "id" o)) <$> o .: "method" <*> o .:? "params"
      else fail "jsonrpc must be \"2.0\""

-- | Why a call failed: the number of the error, the message that explains it and its optional
-- details.
data RpcError = RpcError
  { rpcErrorCode :: Int
  -- ^ The error number, such as @-32601@ for an unknown method.
  , rpcErrorMessage :: Text
  -- ^ The message that explains the failure.
  , rpcErrorData :: Maybe Value
  -- ^ The details of the error, or 'Nothing' when it has none.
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
    RpcError <$> o .: "code" <*> o .: "message" <*> o .:? "data"

-- | The answer to a call: the version @2.0@, the identifier of the call it answers and exactly one
-- of a result and an error.
data RpcResponse
  = -- | A successful answer: the identifier of the call and its result.
    RpcResult Value Value
  | -- | A failed answer: the identifier of the call and the error.
    RpcFailure Value RpcError
  deriving stock (Eq, Show)

instance ToJSON RpcResponse where
  toJSON = \case
    RpcResult identifier result ->
      objectOf
        [ "jsonrpc" .=! jsonRpcVersion
        , "id" .=! identifier
        , "result" .=! result
        ]
    RpcFailure identifier failure ->
      objectOf
        [ "jsonrpc" .=! jsonRpcVersion
        , "id" .=! identifier
        , "error" .=! failure
        ]

instance FromJSON RpcResponse where
  parseJSON = withObject "RpcResponse" $ \o -> do
    version <- o .: "jsonrpc"
    if version /= jsonRpcVersion
      then fail "jsonrpc must be \"2.0\""
      else do
        let identifier = fromMaybe Null (KM.lookup "id" o)
        case (KM.lookup "result" o, KM.lookup "error" o) of
          (Just result, Nothing) -> pure (RpcResult identifier result)
          (Nothing, Just failure) -> RpcFailure identifier <$> parseJSON failure
          _ -> fail "a JSON-RPC response holds exactly one of result and error"

-- | The errors of JSON-RPC and of the protocol. The first five are the standard errors of
-- JSON-RPC, and the other nine are the protocol errors, from @-32001@ to @-32009@.
data A2AError
  = -- | @-32700@: the request is not JSON.
    JsonParseError
  | -- | @-32600@: the JSON is not a request.
    InvalidRequestError
  | -- | @-32601@: the method is not one the server knows.
    MethodNotFoundError
  | -- | @-32602@: the parameters cannot be decoded.
    InvalidParamsError
  | -- | @-32603@: the server failed while answering.
    InternalError
  | -- | @-32001@: no task has this identifier.
    TaskNotFoundError
  | -- | @-32002@: the task already ended.
    TaskNotCancelableError
  | -- | @-32003@: the agent does not send push notifications.
    PushNotificationNotSupportedError
  | -- | @-32004@: the agent does not do this, or not on a task in this state.
    UnsupportedOperationError
  | -- | @-32005@: the agent cannot produce the content type the client asked for.
    ContentTypeNotSupportedError
  | -- | @-32006@: the agent answered with something the protocol does not allow.
    InvalidAgentResponseError
  | -- | @-32007@: the extended agent card is declared but not configured.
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
errorFromCode code = case [failure | failure <- [minBound .. maxBound], errorCode failure == code] of
  found : _ -> Just found
  [] -> Nothing

-- | The reason a protocol error gives in its details, for example @TASK_NOT_FOUND@. 'Nothing' for
-- the errors of JSON-RPC itself.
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
rpcError failure message = rpcErrorWith failure message []

-- | The error object of an error, with a message and the metadata the server knows, such as the
-- identifier of the task. An error of the protocol gets the detail the protocol asks for: its
-- reason and its domain, with the metadata when there is any.
rpcErrorWith :: A2AError -> Text -> [(Text, Value)] -> RpcError
rpcErrorWith failure message metadata =
  RpcError (errorCode failure) message (details <$> errorReason failure)
  where
    details reason =
      toJSON
        [ objectOf
            [ "@type" .=! ("type.googleapis.com/google.rpc.ErrorInfo" :: Text)
            , "reason" .=! reason
            , "domain" .=! ("a2a-protocol.org" :: Text)
            , "metadata" .=? if null metadata then Nothing else Just metadataObject
            ]
        ]
    metadataObject = KM.fromList [(Key.fromText key, value) | (key, value) <- metadata]

-- | The error object of an invalid-parameters error: the standard message, and a @BadRequest@
-- detail whose field violations name the field that failed and why.
invalidParams :: Text -> Text -> RpcError
invalidParams field description =
  RpcError
    (errorCode InvalidParamsError)
    (standardMessage InvalidParamsError)
    ( Just
        ( toJSON
            [ objectOf
                [ "@type" .=! ("type.googleapis.com/google.rpc.BadRequest" :: Text)
                , "fieldViolations"
                    .=! [objectOf ["field" .=! field, "description" .=! description]]
                ]
            ]
        )
    )

-- | The error an error object stands for, when its code is one this library knows.
errorOf :: RpcError -> Maybe A2AError
errorOf = errorFromCode . rpcErrorCode

-- | The version the library speaks of the protocol.
protocolVersion :: Text
protocolVersion = "1.0"

-- | The binding the library answers over.
protocolBinding :: Text
protocolBinding = "JSONRPC"

-- | A protocol version, by its major and minor numbers. The rule compares only these two, so a patch
-- such as @1.0.1@ is the version @1.0@.
data ProtocolVersion = ProtocolVersion
  { protocolMajor :: Int
  -- ^ The major number.
  , protocolMinor :: Int
  -- ^ The minor number.
  }
  deriving stock (Eq, Ord, Show)

-- | Parse a version written @major.minor@, ignoring any further numbers, and keep it only when it is
-- the version the library speaks. The result is 'VersionNotSupportedError' for every other value, so
-- @1.0@ and @1.0.1@ are accepted and @0.3@, @1.1@, @abc@ and an empty value are refused.
parseVersion :: Text -> Either A2AError ProtocolVersion
parseVersion text =
  case splitOn "." text of
    (major : minor : _) ->
      case (readMaybe (T.unpack major) :: Maybe Int, readMaybe (T.unpack minor) :: Maybe Int) of
        (Just majorNumber, Just minorNumber)
          | majorNumber == 1 && minorNumber == 0 -> Right (ProtocolVersion majorNumber minorNumber)
          | otherwise -> Left VersionNotSupportedError
        _ -> Left VersionNotSupportedError
    _ -> Left VersionNotSupportedError

-- | Read the version a request asks for, from its @A2A-Version@ header and its request parameter of
-- the same name, the header winning when both are present. A header or a parameter that is absent or
-- empty is ignored, so both being so reads the version as @0.3@: the version the library does not
-- speak, and answered 'VersionNotSupportedError'.
negotiate :: Maybe Text -> Maybe Text -> Either A2AError ProtocolVersion
negotiate header parameter = parseVersion (fromMaybe "0.3" value)
  where
    value = case (header, parameter) of
      (Just text, _) | not (T.null text) -> Just text
      (_, Just text) | not (T.null text) -> Just text
      _ -> Nothing
