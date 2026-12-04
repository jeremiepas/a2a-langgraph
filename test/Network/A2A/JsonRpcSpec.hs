-- | The tests of the JSON-RPC 2.0 envelope of the Agent2Agent (A2A) protocol.
module Network.A2A.JsonRpcSpec (spec) where

import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Network.A2A.JsonRpc (
      A2AError (..)
    , errorFromCode
    , errorOf
    , errorCode
    , errorReason
    , invalidParams
    , rpcError
    , rpcErrorWith
    , RpcError (..)
    , standardMessage
    , RpcRequest (..)
    , RpcResponse (..)
    , negotiate
    , parseVersion
    , protocolBinding
    , protocolVersion
    , ProtocolVersion (..)
    )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the JSON-RPC envelope.
spec :: Spec
spec = describe "Network.A2A.JsonRpc" $ do
  it "A call round-trips: round-trips a SendMessage call" $ do
    let document =
          "{\"jsonrpc\": \"2.0\", \"id\": 1, \"method\": \"SendMessage\", \"params\": {\"message\": {\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"Hello\"}]}}}"
        params =
          Just
            ( object
                [ "message"
                    .= object
                      [ "messageId" .= ("m1" :: Text)
                      , "role" .= ("ROLE_USER" :: Text)
                      , "parts" .= [object ["text" .= ("Hello" :: Text)]]
                      ]
                ]
            )
        call = RpcRequest (Number 1) "SendMessage" params
    decode document `shouldBe` Just call
    (decode document :: Maybe Value) `shouldBe` Just (toJSON call)
    decode (encode call) `shouldBe` Just call
    (decode (encode call) :: Maybe Value) `shouldBe` (decode document :: Maybe Value)
    requestMethod call `shouldBe` "SendMessage"
    requestId call `shouldBe` Number 1
    requestParams call `shouldBe` params

  it "A document that is not JSON-RPC 2.0 is refused: refuses a document whose jsonrpc is not 2.0" $ do
    (decode "{\"jsonrpc\": \"1.0\", \"id\": 1, \"method\": \"GetTask\", \"params\": {\"id\": \"t1\"}}" :: Maybe RpcRequest)
      `shouldBe` Nothing
    (decode "{\"jsonrpc\": \"1.0\", \"id\": 1, \"result\": null}" :: Maybe RpcResponse)
      `shouldBe` Nothing
    (decode "{\"id\": 1, \"method\": \"GetTask\"}" :: Maybe RpcRequest)
      `shouldBe` Nothing

  it "The identifier is echoed as it was sent: echoes a text identifier and a null identifier" $ do
    let textCall = RpcRequest (String "req-7") "GetTask" (Just (object ["id" .= ("t1" :: Text)]))
        nullCall = RpcRequest Null "GetTask" (Just (object ["id" .= ("t1" :: Text)]))
        result = object ["id" .= ("t1" :: Text)]
        textAnswer = RpcResult (requestId textCall) result
        nullAnswer = RpcResult (requestId nullCall) result
        textDocument =
          "{\"jsonrpc\": \"2.0\", \"id\": \"req-7\", \"method\": \"GetTask\", \"params\": {\"id\": \"t1\"}}"
        nullDocument =
          "{\"jsonrpc\": \"2.0\", \"id\": null, \"method\": \"GetTask\", \"params\": {\"id\": \"t1\"}}"
    decode textDocument `shouldBe` Just textCall
    decode nullDocument `shouldBe` Just nullCall
    requestId textCall `shouldBe` String "req-7"
    requestId nullCall `shouldBe` Null
    KeyMap.lookup "id" (valueFields (toJSON textAnswer)) `shouldBe` Just (String "req-7")
    KeyMap.lookup "id" (valueFields (toJSON nullAnswer)) `shouldBe` Just Null
    decode (encode textAnswer) `shouldBe` Just textAnswer
    decode (encode nullAnswer) `shouldBe` Just nullAnswer

  it "An answer holds a result or an error: reads an answer as a result and as an error" $ do
    let resultDocument =
          "{\"jsonrpc\": \"2.0\", \"id\": 2, \"result\": {\"task\": {\"id\": \"t1\", \"status\": {\"state\": \"TASK_STATE_WORKING\"}}}}"
        errorDocument =
          "{\"jsonrpc\": \"2.0\", \"id\": 2, \"error\": {\"code\": -32601, \"message\": \"Method not found\"}}"
        result =
          object
            [ "task"
                .= object
                  [ "id" .= ("t1" :: Text)
                  , "status" .= object ["state" .= ("TASK_STATE_WORKING" :: Text)]
                  ]
            ]
        success = RpcResult (Number 2) result
        failure = RpcFailure (Number 2) (RpcError (-32601) "Method not found" Nothing)
    decode resultDocument `shouldBe` Just success
    decode errorDocument `shouldBe` Just failure
    decode (encode success) `shouldBe` Just success
    decode (encode failure) `shouldBe` Just failure
    (decode "{\"jsonrpc\": \"2.0\", \"id\": 2}" :: Maybe RpcResponse) `shouldBe` Nothing
    (decode "{\"jsonrpc\": \"2.0\", \"id\": 2, \"result\": null, \"error\": {\"code\": -32601, \"message\": \"Method not found\"}}" :: Maybe RpcResponse)
      `shouldBe` Nothing

  it "The table maps every error to its code: maps the five standard and nine protocol errors to their codes, and reads every code back" $ do
    let errors = enumFromTo (minBound :: A2AError) (maxBound :: A2AError)
    map errorCode [JsonParseError, InvalidRequestError, MethodNotFoundError, InvalidParamsError, InternalError]
      `shouldBe` [-32700, -32600, -32601, -32602, -32603]
    map errorCode
      [ TaskNotFoundError, TaskNotCancelableError, PushNotificationNotSupportedError
      , UnsupportedOperationError, ContentTypeNotSupportedError, InvalidAgentResponseError
      , ExtendedAgentCardNotConfiguredError, ExtensionSupportRequiredError, VersionNotSupportedError ]
      `shouldBe` [-32001, -32002, -32003, -32004, -32005, -32006, -32007, -32008, -32009]
    map (errorFromCode . errorCode) errors `shouldBe` map Just errors

  it "reads back -32001 as TaskNotFoundError and -32000 as nothing" $ do
    errorFromCode (-32001) `shouldBe` Just TaskNotFoundError
    errorFromCode (-32000) `shouldBe` Nothing
    errorFromCode (-32010) `shouldBe` Nothing

  it "A protocol error carries its reason and its domain: carries the ErrorInfo reason and domain with the task metadata" $ do
    let failure = rpcErrorWith TaskNotFoundError "Task not found" [("taskId", String "nonexistent-task-id")]
    rpcErrorCode failure `shouldBe` -32001
    rpcErrorMessage failure `shouldBe` "Task not found"
    rpcErrorData failure `shouldBe` Just (toJSON [ object [
        "@type" .= ("type.googleapis.com/google.rpc.ErrorInfo" :: Text)
      , "reason" .= ("TASK_NOT_FOUND" :: Text)
      , "domain" .= ("a2a-protocol.org" :: Text)
      , "metadata" .= object ["taskId" .= ("nonexistent-task-id" :: Text)]
      ]])
    errorOf failure `shouldBe` Just TaskNotFoundError
    errorReason TaskNotFoundError `shouldBe` Just "TASK_NOT_FOUND"
    errorReason MethodNotFoundError `shouldBe` Nothing

  it "A standard error carries the standard message: carries the standard message and no data for a standard error" $ do
    map standardMessage [JsonParseError, InvalidRequestError, MethodNotFoundError, InvalidParamsError, InternalError]
      `shouldBe` [ "Invalid JSON payload", "Request payload validation error", "Method not found", "Invalid parameters", "Internal error" ]
    let failure = rpcError MethodNotFoundError (standardMessage MethodNotFoundError)
    rpcErrorCode failure `shouldBe` -32601
    rpcErrorMessage failure `shouldBe` "Method not found"
    rpcErrorData failure `shouldBe` Nothing

  it "An invalid-parameters error names its field: names message.parts in a BadRequest field violation" $ do
    let failure = invalidParams "message.parts" "At least one part is required"
    rpcErrorCode failure `shouldBe` -32602
    rpcErrorMessage failure `shouldBe` "Invalid parameters"
    rpcErrorData failure `shouldBe` Just (toJSON [ object [
        "@type" .= ("type.googleapis.com/google.rpc.BadRequest" :: Text)
      , "fieldViolations"
          .= [object ["field" .= ("message.parts" :: Text), "description" .= ("At least one part is required" :: Text)]]
      ]])
    errorOf failure `shouldBe` Just InvalidParamsError

  it "The client names the version it speaks: names the version the library speaks and the binding it answers over" $ do
    protocolVersion `shouldBe` "1.0"
    protocolBinding `shouldBe` "JSONRPC"

  it "A supported version is accepted and any other is refused: accepts 1.0 and 1.0.1 and refuses 0.3, 1.1, abc and absent" $ do
    parseVersion "1.0" `shouldBe` Right (ProtocolVersion 1 0)
    parseVersion "1.0.1" `shouldBe` Right (ProtocolVersion 1 0)
    parseVersion "0.3" `shouldBe` Left VersionNotSupportedError
    parseVersion "1.1" `shouldBe` Left VersionNotSupportedError
    parseVersion "abc" `shouldBe` Left VersionNotSupportedError
    parseVersion "" `shouldBe` Left VersionNotSupportedError
    negotiate Nothing Nothing `shouldBe` Left VersionNotSupportedError
    negotiate (Just "") Nothing `shouldBe` Left VersionNotSupportedError

  it "An absent version is 0.3: reads an absent version as 0.3" $ do
    negotiate Nothing Nothing `shouldBe` negotiate (Just "0.3") Nothing
    negotiate (Just "") Nothing `shouldBe` negotiate (Just "0.3") Nothing

  it "The header wins over the parameter: lets the A2A-Version header win over the query parameter" $ do
    negotiate Nothing (Just "1.0") `shouldBe` Right (ProtocolVersion 1 0)
    negotiate (Just "1.0") (Just "0.3") `shouldBe` Right (ProtocolVersion 1 0)
    negotiate (Just "0.3") (Just "1.0") `shouldBe` Left VersionNotSupportedError
    negotiate (Just "abc") (Just "1.0") `shouldBe` Left VersionNotSupportedError

-- | The JSON object a value encodes to, when it encodes to an object.
valueFields :: Value -> KeyMap.KeyMap Value
valueFields (Object fields) = fields
valueFields _ = KeyMap.empty
