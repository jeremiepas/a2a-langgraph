-- | The tests of the JSON-RPC 2.0 envelope of the Agent2Agent (A2A) protocol.
module Network.A2A.JsonRpcSpec (spec) where

import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Network.A2A.JsonRpc (RpcError (..), RpcRequest (..), RpcResponse (..))
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the JSON-RPC envelope.
spec :: Spec
spec = describe "Network.A2A.JsonRpc" $ do
  it "round-trips a SendMessage call" $ do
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

  it "refuses a document whose jsonrpc is not 2.0" $ do
    (decode "{\"jsonrpc\": \"1.0\", \"id\": 1, \"method\": \"GetTask\", \"params\": {\"id\": \"t1\"}}" :: Maybe RpcRequest)
      `shouldBe` Nothing
    (decode "{\"jsonrpc\": \"1.0\", \"id\": 1, \"result\": null}" :: Maybe RpcResponse)
      `shouldBe` Nothing
    (decode "{\"id\": 1, \"method\": \"GetTask\"}" :: Maybe RpcRequest)
      `shouldBe` Nothing

  it "echoes a text identifier and a null identifier" $ do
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

  it "reads an answer as a result and as an error" $ do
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

-- | The JSON object a value encodes to, when it encodes to an object.
valueFields :: Value -> KeyMap.KeyMap Value
valueFields (Object fields) = fields
valueFields _ = KeyMap.empty
