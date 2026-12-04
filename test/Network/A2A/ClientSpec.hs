-- | The tests of the client of the Agent2Agent (A2A) protocol.
module Network.A2A.ClientSpec (spec) where

import Control.Concurrent.Async (async, cancel)
import Control.Exception (finally)
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Network.A2A.Client
  ( Client
  , ClientError (..)
  , clientFromCard
  , fetchAgentCard
  , getTask
  , newClient
  , sendMessage
  , sendStreamingMessage
  )
import Network.A2A.JsonRpc (A2AError (..), RpcError (..), rpcErrorCode)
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
  , Message
  , Role (..)
  , newId
  , newMessage
  , noCapabilities
  , sendRequest
  , textPart
  )
import Network.HTTP.Client (Manager, defaultManagerSettings, newManager)
import Network.Wai
  ( Application
  , Request (..)
  , RequestBodyLength (KnownLength)
  , setRequestBodyChunks
  , strictRequestBody
  )
import Network.Wai.Handler.Warp
  ( defaultSettings
  , openFreePort
  , runSettingsSocket
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | A card with the given interfaces, streaming supported and the rest of its fields filled in.
testCard :: [AgentInterface] -> AgentCard
testCard interfaces =
  AgentCard
    { cardName = "Recipe Agent"
    , cardDescription = "An agent that suggests recipes"
    , cardSupportedInterfaces = interfaces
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

-- | A card that declares no streaming.
cardWithoutStreaming :: [AgentInterface] -> AgentCard
cardWithoutStreaming interfaces =
  (testCard interfaces) {cardCapabilities = noCapabilities}

-- | An interface on the path @\/rpc@; the test server turns it into the URL of its own port.
rpcInterface :: Maybe Text -> AgentInterface
rpcInterface tenant = AgentInterface "/rpc" "JSONRPC" tenant "1.0"

-- | A GRPC interface, which the client cannot speak.
grpcInterface :: AgentInterface
grpcInterface = AgentInterface "https://example.test/grpc" "GRPC" Nothing "1.0"

-- | A JSONRPC interface at an absolute URL and a protocol version.
jsonRpcInterface :: Text -> AgentInterface
jsonRpcInterface version = AgentInterface "https://example.test/rpc" "JSONRPC" Nothing version

-- | Run an action against an application on a port the operating system chose, with a manager and
-- the base URL of the application.
withWarpApp :: (String -> IO Application) -> (Manager -> Text -> IO a) -> IO a
withWarpApp makeApp action = do
  (port, socket) <- openFreePort
  let baseString = "http://127.0.0.1:" <> show port
  app <- makeApp baseString
  running <- async (runSettingsSocket defaultSettings socket app)
  manager <- newManager defaultManagerSettings
  action manager (T.pack baseString) `finally` cancel running

-- | Run an action against the library's server, whose card names the loopback URL of its own port.
withServer :: AgentCard -> (Manager -> Text -> IO a) -> IO a
withServer card = withWarpApp (serverApp card)

-- | Run an action against the library's server, recording the body of every JSON-RPC request.
withCapturingServer :: IORef (Maybe LBS.ByteString) -> AgentCard -> (Manager -> Text -> IO a) -> IO a
withCapturingServer capture card =
  withWarpApp (\base -> captureBodies capture <$> serverApp card base)

-- | The application of the library's server, with the relative interface paths resolved against the
-- port the server listens on.
serverApp :: AgentCard -> String -> IO Application
serverApp card base = do
  store <- newMemoryTaskStore
  let served =
        card
          { cardSupportedInterfaces =
              map (resolveInterface base) (cardSupportedInterfaces card)
          }
      config =
        ServerConfig
          { serverCard = served
          , serverHandler = AgentHandler (\_ -> pure (OutcomeCompleted Nothing))
          , serverStore = store
          , serverRpcPath = "/rpc"
          , serverMaxRequestBytes = 1048576
          , serverClock = getCurrentTime
          , serverNewId = newId
          , serverCardMaxAge = 3600
          }
  server <- newServer config
  pure (serverApplication server)

-- | Resolve an interface URL that starts with a slash against the base URL of the server.
resolveInterface :: String -> AgentInterface -> AgentInterface
resolveInterface base interface
  | "/" `T.isPrefixOf` interfaceUrl interface =
      interface {interfaceUrl = T.pack base <> interfaceUrl interface}
  | otherwise = interface

-- | Wrap an application so that it records the body of every JSON-RPC request and then replays it
-- to the application.
captureBodies :: IORef (Maybe LBS.ByteString) -> Application -> Application
captureBodies capture application request respond
  | rawPathInfo request == "/rpc" = do
      body <- strictRequestBody request
      writeIORef capture (Just body)
      remaining <- newIORef [LBS.toStrict body]
      let nextChunk = atomicModifyIORef' remaining $ \case
            [] -> ([], BS.empty)
            chunk : rest -> (rest, chunk)
          replayed =
            setRequestBodyChunks
              nextChunk
              request {requestBodyLength = KnownLength (fromIntegral (LBS.length body))}
      application replayed respond
  | otherwise = application request respond

-- | The body of the last recorded JSON-RPC request.
expectCaptured :: IORef (Maybe LBS.ByteString) -> IO LBS.ByteString
expectCaptured capture = do
  recorded <- readIORef capture
  case recorded of
    Nothing -> expectationFailure "no request was recorded" >> pure ""
    Just body -> pure body

-- | The parameter object of a recorded JSON-RPC call.
expectParams :: LBS.ByteString -> IO (KeyMap.KeyMap Value)
expectParams body =
  case eitherDecode body :: Either String Value of
    Right (Object document) ->
      case KeyMap.lookup "params" document of
        Just (Object params) -> pure params
        _ -> expectationFailure "the call carries no parameter object" >> pure KeyMap.empty
    _ -> expectationFailure "the recorded body is not a JSON object" >> pure KeyMap.empty

-- | The client of an answer, or a failure.
expectClient :: Either ClientError Client -> IO Client
expectClient (Left problem) = expectationFailure ("could not build the client: " <> show problem) >> fail "no client"
expectClient (Right client) = pure client

-- | A completed task answer of a fake or real server.
expectSent :: Either ClientError a -> IO ()
expectSent (Left problem) = expectationFailure ("the send failed: " <> show problem)
expectSent (Right _) = pure ()

-- | A message from the caller.
callerMessage :: IO Message
callerMessage = newMessage RoleUser [textPart "hello"]

-- | The tests of discovery, interface selection and capability refusal.
spec :: Spec
spec = describe "Network.A2A.Client" $ do
  it "fetches the card from the well-known path and uses the interface URL" $ do
    withServer (testCard [rpcInterface Nothing]) $ \manager base -> do
      fetched <- fetchAgentCard manager base
      case fetched of
        Left problem -> expectationFailure ("the card was not fetched: " <> show problem)
        Right card ->
          map interfaceUrl (cardSupportedInterfaces card) `shouldBe` [base <> "/rpc"]
      client <- expectClient =<< newClient manager base
      result <- getTask client "t1" Nothing
      case result of
        Left (ClientRpcError failure) -> rpcErrorCode failure `shouldBe` -32001
        other -> expectationFailure ("the interface was not reached: " <> show other)

  it "selects the first JSONRPC 1.0 interface and refuses only GRPC or 1.1" $ do
    manager <- newManager defaultManagerSettings
    let grpcThenRpc = testCard [grpcInterface, jsonRpcInterface "1.0"]
        onlyGrpc = testCard [grpcInterface]
        onlyV11 = testCard [jsonRpcInterface "1.1"]
        lowerCaseBinding =
          testCard
            [ (jsonRpcInterface "1.0") {interfaceProtocolBinding = "jsonrpc"}
            ]
    _ <- expectClient (clientFromCard manager grpcThenRpc)
    case clientFromCard manager onlyGrpc of
      Left (ClientNoInterface interfaces) -> map interfaceUrl interfaces `shouldBe` [interfaceUrl grpcInterface]
      _ -> expectationFailure "a card of only GRPC was accepted"
    case clientFromCard manager onlyV11 of
      Left (ClientNoInterface interfaces) -> map interfaceUrl interfaces `shouldBe` [interfaceUrl (jsonRpcInterface "1.1")]
      _ -> expectationFailure "a card of only JSONRPC 1.1 was accepted"
    _ <- expectClient (clientFromCard manager lowerCaseBinding)
    pure ()

  it "copies an interface tenant into every request and omits an absent tenant" $ do
    capture <- newIORef Nothing
    withCapturingServer capture (testCard [rpcInterface (Just "acme")]) $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      expectSent =<< sendMessage client (sendRequest message)
      params <- expectParams =<< expectCaptured capture
      KeyMap.lookup "tenant" params `shouldBe` Just (String "acme")
      _ <- getTask client "t1" Nothing
      paramsAfterGet <- expectParams =<< expectCaptured capture
      KeyMap.lookup "tenant" paramsAfterGet `shouldBe` Just (String "acme")
    writeIORef capture Nothing
    withCapturingServer capture (testCard [rpcInterface Nothing]) $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      expectSent =<< sendMessage client (sendRequest message)
      params <- expectParams =<< expectCaptured capture
      KeyMap.lookup "tenant" params `shouldBe` Nothing
      _ <- getTask client "t1" Nothing
      paramsAfterGet <- expectParams =<< expectCaptured capture
      KeyMap.lookup "tenant" paramsAfterGet `shouldBe` Nothing

  it "refuses a streaming call on a card without streaming without a request" $ do
    capture <- newIORef Nothing
    withCapturingServer capture (cardWithoutStreaming [rpcInterface Nothing]) $ \manager base -> do
      client <- expectClient =<< newClient manager base
      message <- callerMessage
      result <- sendStreamingMessage client (sendRequest message) (\_ -> pure ())
      case result of
        Left (ClientCapabilityError problem) -> show problem `shouldBe` show UnsupportedOperationError
        other -> expectationFailure ("the streaming call was not refused locally: " <> show other)
      recorded <- readIORef capture
      recorded `shouldBe` Nothing
