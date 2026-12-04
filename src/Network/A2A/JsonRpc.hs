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
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), withObject, (.:), (.:?))
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Network.A2A.Internal.Json (objectOf, (.=!), (.=?))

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
