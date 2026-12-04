-- | The tests of the WAI server of the Agent2Agent (A2A) protocol.
module Network.A2A.ServerSpec (spec) where

import Data.Aeson (decode)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (isJust)
import Data.Time (getCurrentTime)
import Network.A2A.Server
  ( AgentHandler (..)
  , AgentOutcome (..)
  , ServerConfig (..)
  , newServer
  , serverApplication
  )
import Network.A2A.TaskStore (newMemoryTaskStore)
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
withTestServer action = do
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
    action manager ("http://127.0.0.1:" <> show port)

-- | Get a URL with the manager.
get :: Manager -> String -> IO (Response LBS.ByteString)
get manager url = parseRequest url >>= \request -> httpLbs request manager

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
