module LangChain.Core.LanguageModels.Stream.GatewaySpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.LanguageModels.Stream.Gateway
  ( GatewayConfig (..)
  , GatewayContext (..)
  , GatewayOptions (..)
  , GatewayOverride (..)
  , applyGatewayHeaders
  , gatewayEnvironment
  , gatewayRunMetadata
  , mkGatewayOverride
  , parseGatewayMetadata
  , resolveGatewayConfig
  , sameOrigin
  , stripGatewayMetadata
  , withGatewayOverride
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Hspec (Spec, describe, it, shouldBe, shouldThrow)

-- | The tests of the gateway base URL resolution.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Stream.Gateway" $ do
  it "resolves true, 1, yes, TRUE and Yes to https://gateway.smith.langchain.com" $ do
    forM_ ["true", "1", "yes", "TRUE", "Yes"] $ \value -> do
      let config = resolve (withSwitch value) options
      gatewayBaseUrl config `shouldBe` Just "https://gateway.smith.langchain.com"
      gatewayBaseUrlFromGateway config `shouldBe` True

  it "resolves false, 0, no, FALSE, the empty string and unset to no gateway base URL" $ do
    forM_ ["false", "0", "no", "FALSE", ""] $ \value -> do
      let config = resolve (withSwitch value) options
      gatewayBaseUrl config `shouldBe` Nothing
      gatewayBaseUrlFromGateway config `shouldBe` False
    let unset = resolve Map.empty options
    gatewayBaseUrl unset `shouldBe` Nothing
    gatewayBaseUrlFromGateway unset `shouldBe` False

  it "strips the trailing slash from https://eu.gateway.example.com/ and appends openai/v1 with gatewayBaseUrlFromGateway true" $ do
    let config =
          resolve
            (withSwitch "https://eu.gateway.example.com/")
            options
    gatewayBaseUrl config
      `shouldBe` Just "https://eu.gateway.example.com/openai/v1"
    gatewayBaseUrlFromGateway config `shouldBe` True

  it "prefers the explicit base URL, then the provider environment variable, then the gateway, then the default" $ do
    let explicitOptions =
          options {gatewayExplicitBaseUrl = Just "https://explicit.example.com"}
    gatewayBaseUrl (resolve (withSwitch "true") explicitOptions)
      `shouldBe` Just "https://explicit.example.com"
    gatewayBaseUrlFromGateway (resolve (withSwitch "true") explicitOptions)
      `shouldBe` False

    let providerEnvironment =
          Map.fromList
            [ ("OPENAI_API_BASE", "https://provider.example.com")
            , ("LANGSMITH_GATEWAY", "true")
            ]
    gatewayBaseUrl (resolve providerEnvironment options)
      `shouldBe` Just "https://provider.example.com"
    gatewayBaseUrlFromGateway (resolve providerEnvironment options)
      `shouldBe` False

    let defaultOptions =
          options {gatewayDefaultBaseUrl = Just "https://default.example.com"}
    gatewayBaseUrl (resolve Map.empty defaultOptions)
      `shouldBe` Just "https://default.example.com"
    gatewayBaseUrlFromGateway (resolve Map.empty defaultOptions)
      `shouldBe` False

  describe "gatewayEnvironment" $ do
    it "snapshots the gateway and provider variables and resolves purely in a hand-written map" $ do
      let testOptions =
            options
              { gatewayBaseUrlEnv = "A2A_TEST_GATEWAY_BASE_URL"
              , gatewayApiKeyEnv = "A2A_TEST_GATEWAY_API_KEY"
              }
          environment =
            environmentFrom
              [ ("LANGSMITH_GATEWAY", "https://eu.gateway.example.com/")
              , ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
              , ("LANGSMITH_API_KEY", "langsmith-key")
              , ("A2A_TEST_GATEWAY_BASE_URL", "https://provider.example.com")
              , ("A2A_TEST_GATEWAY_API_KEY", "provider-key")
              ]
      withEnvironment (Map.toList environment) $ do
        snapshot <- gatewayEnvironment testOptions
        snapshot `shouldBe` environment
      let config = resolve environment testOptions
      gatewayBaseUrl config `shouldBe` Just "https://provider.example.com"
      gatewayApiKey config `shouldBe` Just "provider-key"
      gatewayBaseUrlFromGateway config `shouldBe` False

  it "keeps an explicit key unchanged" $ do
    let explicitOptions = options {gatewayExplicitApiKey = Just "explicit-key"}
        environment =
          environmentFrom
            [ ("LANGSMITH_GATEWAY", "true")
            , ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            , ("LANGSMITH_API_KEY", "langsmith-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
    gatewayApiKey (resolve environment explicitOptions)
      `shouldBe` Just "explicit-key"

  it "resolves gateway-key when the gateway, LangSmith and provider keys are all set and the gateway is on" $ do
    let environment =
          environmentFrom
            [ ("LANGSMITH_GATEWAY", "true")
            , ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            , ("LANGSMITH_API_KEY", "langsmith-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
    gatewayApiKey (resolve environment options)
      `shouldBe` Just "gateway-key"

  it "falls back to the LangSmith key and then the provider key on the gateway" $ do
    let withLangsmith =
          environmentFrom
            [ ("LANGSMITH_GATEWAY", "true")
            , ("LANGSMITH_API_KEY", "langsmith-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
        withProvider =
          environmentFrom
            [ ("LANGSMITH_GATEWAY", "true")
            , ("OPENAI_API_KEY", "provider-key")
            ]
    gatewayApiKey (resolve withLangsmith options)
      `shouldBe` Just "langsmith-key"
    gatewayApiKey (resolve withProvider options)
      `shouldBe` Just "provider-key"

  it "uses the gateway key for https://EU.gateway.example.com:443/openai/v1 against https://eu.gateway.example.com" $ do
    let explicitBaseUrl = "https://EU.gateway.example.com:443/openai/v1"
        explicitOptions = options {gatewayExplicitBaseUrl = Just explicitBaseUrl}
        environment =
          environmentFrom
            [ ("LANGSMITH_GATEWAY", "https://eu.gateway.example.com")
            , ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            ]
        config = resolve environment explicitOptions
    gatewayBaseUrl config `shouldBe` Just explicitBaseUrl
    gatewayBaseUrlFromGateway config `shouldBe` False
    gatewayApiKey config `shouldBe` Just "gateway-key"

  it "prefers the provider key over the gateway key on the same origin" $ do
    let explicitOptions =
          options
            { gatewayExplicitBaseUrl =
                Just "https://eu.gateway.example.com/openai/v1"
            }
        environment =
          environmentFrom
            [ ("LANGSMITH_GATEWAY", "https://eu.gateway.example.com")
            , ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
    gatewayApiKey (resolve environment explicitOptions)
      `shouldBe` Just "provider-key"

  it "keeps https://eu.gateway.example.com.attacker.example and https://eu.gateway.example.com@evil.com/v1 and uses no gateway key" $ do
    let environment =
          environmentFrom
            [ ("LANGSMITH_GATEWAY", "https://eu.gateway.example.com")
            , ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            ]
        lookalike = "https://eu.gateway.example.com.attacker.example"
        userInformation = "https://eu.gateway.example.com@evil.com/v1"
    forM_ [lookalike, userInformation] $ \explicitBaseUrl -> do
      let explicitOptions =
            options {gatewayExplicitBaseUrl = Just explicitBaseUrl}
          config = resolve environment explicitOptions
      gatewayBaseUrl config `shouldBe` Just explicitBaseUrl
      gatewayBaseUrlFromGateway config `shouldBe` False
      gatewayApiKey config `shouldBe` Nothing

  it "resolves provider-key when the gateway is unset and the gateway key is set" $ do
    let environment =
          environmentFrom
            [ ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
    gatewayApiKey (resolve environment options)
      `shouldBe` Just "provider-key"

  it "ignores the gateway key when the gateway is off" $ do
    let environment =
          environmentFrom
            [("LANGSMITH_GATEWAY_API_KEY", "gateway-key")]
        explicitOptions =
          options
            { gatewayExplicitBaseUrl =
                Just "https://eu.gateway.example.com/openai/v1"
            }
    gatewayApiKey (resolve environment explicitOptions)
      `shouldBe` Nothing

  describe "mkGatewayOverride" $ do
    it "rejects an empty key with A gateway API key is required." $ do
      mkGatewayOverride Nothing "" Map.empty
        `shouldBe` Left "A gateway API key is required."
      mkGatewayOverride (Just "https://eu.gateway.example.com") "" Map.empty
        `shouldBe` Left "A gateway API key is required."

    it "rejects gateway.example.com, ftp://gw.example.com, https:// and the empty string as a base URL" $ do
      forM_ ["gateway.example.com", "ftp://gw.example.com", "https://", ""] $ \baseUrl ->
        mkGatewayOverride (Just baseUrl) "ctx-key" Map.empty
          `shouldBe` Left ("Invalid gateway base URL: '" <> baseUrl <> "'")

    it "accepts a valid base URL, strips its trailing slash and keeps the headers" $ do
      mkGatewayOverride
        (Just "https://eu.gateway.example.com/")
        "ctx-key"
        (Map.singleton "X-Service-Key" "service-key")
        `shouldBe` Right
          ( GatewayOverride
              (Just "https://eu.gateway.example.com")
              "ctx-key"
              (Map.singleton "X-Service-Key" "service-key")
          )

    it "accepts a missing base URL with a non-empty key" $ do
      mkGatewayOverride Nothing "ctx-key" Map.empty
        `shouldBe` Right (GatewayOverride Nothing "ctx-key" Map.empty)

  describe "withGatewayOverride" $ do
    it "uses the override base URL and ctx-key inside the callback and restores the previous values outside" $ do
      let environment =
            environmentFrom
              [ ("LANGSMITH_GATEWAY", "https://eu.gateway.example.com")
              , ("LANGSMITH_GATEWAY_API_KEY", "env-gateway-key")
              , ("LANGSMITH_API_KEY", "env-langsmith-key")
              , ("OPENAI_API_KEY", "env-provider-key")
              ]
          modelOptions =
            options
              { gatewayExplicitBaseUrl = Just "https://model.example.com"
              , gatewayExplicitApiKey = Just "model-key"
              }
          outerContext = GatewayContext Nothing
      withGatewayOverride
        (override (Just "https://ctx.example.com/") "ctx-key")
        outerContext
        $ \context -> do
          let config = resolveGatewayConfig context environment modelOptions
          gatewayBaseUrl config `shouldBe` Just "https://ctx.example.com/openai/v1"
          gatewayApiKey config `shouldBe` Just "ctx-key"
          gatewayBaseUrlFromGateway config `shouldBe` True
      let restored = resolveGatewayConfig outerContext environment modelOptions
      gatewayBaseUrl restored `shouldBe` Just "https://model.example.com"
      gatewayApiKey restored `shouldBe` Just "model-key"

    it "keeps an explicit base URL that already lies under the override host" $ do
      let modelOptions =
            options {gatewayExplicitBaseUrl = Just "https://ctx.example.com/v1"}
      withGatewayOverride
        (override (Just "https://ctx.example.com") "ctx-key")
        (GatewayContext Nothing)
        $ \context -> do
          let config = resolveGatewayConfig context Map.empty modelOptions
          gatewayBaseUrl config `shouldBe` Just "https://ctx.example.com/v1"
          gatewayApiKey config `shouldBe` Just "ctx-key"

    it "restores the outer override when a nested callback returns" $ do
      let environment = Map.empty
          outerContext = GatewayContext Nothing
          outerOverride = override (Just "https://outer.example.com") "outer-key"
          innerOverride = override (Just "https://inner.example.com") "inner-key"
      withGatewayOverride outerOverride outerContext $ \outer -> do
        let outerConfig = resolveGatewayConfig outer environment options
        gatewayBaseUrl outerConfig `shouldBe` Just "https://outer.example.com/openai/v1"
        gatewayApiKey outerConfig `shouldBe` Just "outer-key"
        withGatewayOverride innerOverride outer $ \inner -> do
          let innerConfig = resolveGatewayConfig inner environment options
          gatewayBaseUrl innerConfig `shouldBe` Just "https://inner.example.com/openai/v1"
          gatewayApiKey innerConfig `shouldBe` Just "inner-key"
          gatewayBaseUrlFromGateway innerConfig `shouldBe` True
        let restoredOuter = resolveGatewayConfig outer environment options
        gatewayBaseUrl restoredOuter `shouldBe` Just "https://outer.example.com/openai/v1"
        gatewayApiKey restoredOuter `shouldBe` Just "outer-key"
      let restoredBase = resolveGatewayConfig outerContext environment options
      gatewayBaseUrl restoredBase `shouldBe` Nothing
      gatewayApiKey restoredBase `shouldBe` Nothing

    it "keeps the outer values after an error inside the callback" $ do
      let environment =
            environmentFrom
              [ ("LANGSMITH_GATEWAY", "https://eu.gateway.example.com")
              , ("LANGSMITH_GATEWAY_API_KEY", "env-gateway-key")
              , ("OPENAI_API_KEY", "env-provider-key")
              ]
          modelOptions =
            options
              { gatewayExplicitBaseUrl = Just "https://model.example.com"
              , gatewayExplicitApiKey = Just "model-key"
              }
          outerContext = GatewayContext Nothing
      ( withGatewayOverride
          (override (Just "https://ctx.example.com") "ctx-key")
          outerContext
          $ \context -> do
            gatewayApiKey
              (resolveGatewayConfig context environment modelOptions)
              `shouldBe` Just "ctx-key"
            ioError (userError "gateway callback failed")
        )
        `shouldThrow` (== userError "gateway callback failed")
      let restored = resolveGatewayConfig outerContext environment modelOptions
      gatewayBaseUrl restored `shouldBe` Just "https://model.example.com"
      gatewayApiKey restored `shouldBe` Just "model-key"

  describe "sameOrigin" $ do
    it "compares the scheme, host and effective port" $ do
      sameOrigin
        "https://EU.gateway.example.com:443/openai/v1"
        "https://eu.gateway.example.com"
        `shouldBe` True
      sameOrigin
        "http://gateway.example.com:80/v1"
        "http://gateway.example.com"
        `shouldBe` True
      sameOrigin
        "https://eu.gateway.example.com:8443/openai/v1"
        "https://eu.gateway.example.com"
        `shouldBe` False
      sameOrigin
        "http://eu.gateway.example.com/openai/v1"
        "https://eu.gateway.example.com"
        `shouldBe` False

    it "rejects lookalike hosts, user information and other schemes" $ do
      sameOrigin
        "https://eu.gateway.example.com.attacker.example"
        "https://eu.gateway.example.com"
        `shouldBe` False
      sameOrigin
        "https://eu.gateway.example.com@evil.com/v1"
        "https://eu.gateway.example.com"
        `shouldBe` False
      sameOrigin
        "ftp://gw.example.com"
        "https://gw.example.com"
        `shouldBe` False
      sameOrigin
        "gateway.example.com"
        "https://gateway.example.com"
        `shouldBe` False

  describe "applyGatewayHeaders" $ do
    it "replaces a model header of the same name in another case" $ do
      let modelHeaders =
            Map.fromList
              [ ("Authorization", "Bearer model")
              , ("X-Trace", "yes")
              ]
          gatewayHeaders = Map.singleton "authorization" "Bearer gateway"
      applyGatewayHeaders modelHeaders gatewayHeaders
        `shouldBe` Map.fromList
          [ ("authorization", "Bearer gateway")
          , ("X-Trace", "yes")
          ]

    it "returns the model map unchanged for an empty gateway map" $ do
      let modelHeaders =
            Map.fromList
              [ ("Authorization", "Bearer model")
              , ("X-Trace", "yes")
              ]
      applyGatewayHeaders modelHeaders Map.empty `shouldBe` modelHeaders

  describe "parseGatewayMetadata" $ do
    it "parses the X-LangSmith-Gateway-Metadata header as a JSON object" $ do
      parseGatewayMetadata
        (Map.singleton "X-LangSmith-Gateway-Metadata" "{\"provider\": \"openai\"}")
        `shouldBe` Just (object ["provider" .= ("openai" :: Text)])

    it "matches the header name case-insensitively" $ do
      parseGatewayMetadata
        (Map.singleton "x-langsmith-gateway-metadata" "{\"provider\": \"openai\"}")
        `shouldBe` Just (object ["provider" .= ("openai" :: Text)])

    it "returns Nothing for an absent header" $ do
      parseGatewayMetadata Map.empty `shouldBe` Nothing

    it "returns Nothing for a value that is not JSON" $ do
      parseGatewayMetadata
        (Map.singleton "X-LangSmith-Gateway-Metadata" "not-json")
        `shouldBe` Nothing

  describe "gatewayRunMetadata" $ do
    it "promotes the gateway metadata to ls_gateway_info, ls_model_name and ls_provider" $ do
      let metadata =
            object
              [ "provider" .= ("openai" :: Text)
              , "model" .= ("resolved" :: Text)
              ]
      gatewayRunMetadata metadata
        `shouldBe` Map.fromList
          [ ("ls_gateway_info", metadata)
          , ("ls_model_name", String "resolved")
          , ("ls_provider", String "openai")
          ]

  describe "stripGatewayMetadata" $ do
    it "removes lc_gateway_metadata from a metadata map" $ do
      let metadata =
            Map.fromList
              [ ( "lc_gateway_metadata"
                , object ["provider" .= ("openai" :: Text)]
                )
              , ("finish_reason", String "stop")
              ]
      stripGatewayMetadata metadata
        `shouldBe` Map.singleton "finish_reason" (String "stop")

    it "leaves a map without gateway metadata unchanged" $ do
      let metadata =
            Map.fromList
              [ ("finish_reason", String "stop")
              , ("model_provider", String "openai")
              ]
      stripGatewayMetadata metadata `shouldBe` metadata

-- | Resolve a gateway configuration with no request-scoped override.
resolve :: Map Text Text -> GatewayOptions -> GatewayConfig
resolve environment gatewayOptions =
  resolveGatewayConfig (GatewayContext Nothing) environment gatewayOptions

-- | An environment snapshot in which @LANGSMITH_GATEWAY@ has the given value.
withSwitch :: Text -> Map Text Text
withSwitch value = Map.singleton "LANGSMITH_GATEWAY" value

-- | An environment snapshot assembled from the given variables.
environmentFrom :: [(Text, Text)] -> Map Text Text
environmentFrom = Map.fromList

-- | Run an action with the given variables set, restoring their previous values
-- afterwards so a test never leaks into the process environment.
withEnvironment :: [(Text, Text)] -> IO a -> IO a
withEnvironment variables action =
  bracket (traverse save variables) (mapM_ restore) $ \_ -> do
    forM_ variables $ \(name, value) ->
      setEnv (Text.unpack name) (Text.unpack value)
    action
  where
    save (name, _) = do
      previous <- lookupEnv (Text.unpack name)
      pure (name, Text.pack <$> previous)
    restore (name, previous) =
      case previous of
        Just value -> setEnv (Text.unpack name) (Text.unpack value)
        Nothing -> unsetEnv (Text.unpack name)

-- | Build a valid gateway override, failing the test on a validation error.
override :: Maybe Text -> Text -> GatewayOverride
override maybeBaseUrl apiKey =
  case mkGatewayOverride maybeBaseUrl apiKey Map.empty of
    Right gatewayOverride -> gatewayOverride
    Left message -> error (Text.unpack message)

-- | The provider options shared by the scenarios, with no explicit values and
-- no provider default, so only the gateway can supply a base URL.
options :: GatewayOptions
options =
  GatewayOptions
    { gatewayProviderPath = "openai/v1"
    , gatewayBaseUrlEnv = "OPENAI_API_BASE"
    , gatewayApiKeyEnv = "OPENAI_API_KEY"
    , gatewayExplicitBaseUrl = Nothing
    , gatewayExplicitApiKey = Nothing
    , gatewayDefaultBaseUrl = Nothing
    }
