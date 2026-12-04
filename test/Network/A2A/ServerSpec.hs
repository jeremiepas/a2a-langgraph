-- | The tests of the WAI server of the Agent2Agent (A2A) protocol.
module Network.A2A.ServerSpec (spec) where

import Data.Aeson (Value (..), decode, object, toJSON, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Network.A2A.JsonRpc (RpcError (..), RpcResponse (..))
import Network.A2A.Server
  ( AgentHandler (..)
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
  , AgentInterface (..)
  , newId
  , noCapabilities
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

-- | Run an action against a server on a port the operating system chose, and a client manager.
withTestServer :: (Manager -> String -> IO a) -> IO a
withTestServer action = withTestServerStore (\_ -> action)

-- | Run an action against a server and its store, on a port the operating system chose.
withTestServerStore :: (TaskStore -> Manager -> String -> IO a) -> IO a
withTestServerStore action = do
  store <- newMemoryTaskStore
  let config =
        ServerConfig
          { serverCard = testCard
          , serverHandler = AgentHandler (\_ -> pure (OutcomeCompleted Nothing))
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

-- | Get a URL with the manager.
get :: Manager -> String -> IO (Response LBS.ByteString)
get manager url = parseRequest url >>= \request -> httpLbs request manager

-- | Post a body to a URL with the manager.
post :: Manager -> String -> LBS.ByteString -> IO (Response LBS.ByteString)
post manager url body = do
  request <- parseRequest url
  let posted = request {method = methodPost, requestBody = RequestBodyLBS body}
  httpLbs posted manager

-- | The value of the first header of that name, when the response carries one.
headerValue :: HeaderName -> Response LBS.ByteString -> Maybe ByteString
headerValue name response = lookup name (responseHeaders response)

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

-- | A strict body as a lazy one.
bytes :: String -> LBS.ByteString
bytes = LBS.fromStrict . BC.pack
