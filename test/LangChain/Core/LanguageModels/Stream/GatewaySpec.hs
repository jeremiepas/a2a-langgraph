module LangChain.Core.LanguageModels.Stream.GatewaySpec (spec) where

import Control.Monad (forM_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.LanguageModels.Stream.Gateway
  ( GatewayConfig (..)
  , GatewayContext (..)
  , GatewayOptions (..)
  , resolveGatewayConfig
  , sameOrigin
  )
import Test.Hspec (Spec, describe, it, shouldBe)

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

  it "keeps an explicit key unchanged" $ do
    let explicitOptions = options {gatewayExplicitApiKey = Just "explicit-key"}
        environment =
          gatewayEnvironment
            [ ("LANGSMITH_GATEWAY", "true")
            , ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            , ("LANGSMITH_API_KEY", "langsmith-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
    gatewayApiKey (resolve environment explicitOptions)
      `shouldBe` Just "explicit-key"

  it "resolves gateway-key when the gateway, LangSmith and provider keys are all set and the gateway is on" $ do
    let environment =
          gatewayEnvironment
            [ ("LANGSMITH_GATEWAY", "true")
            , ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            , ("LANGSMITH_API_KEY", "langsmith-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
    gatewayApiKey (resolve environment options)
      `shouldBe` Just "gateway-key"

  it "falls back to the LangSmith key and then the provider key on the gateway" $ do
    let withLangsmith =
          gatewayEnvironment
            [ ("LANGSMITH_GATEWAY", "true")
            , ("LANGSMITH_API_KEY", "langsmith-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
        withProvider =
          gatewayEnvironment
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
          gatewayEnvironment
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
          gatewayEnvironment
            [ ("LANGSMITH_GATEWAY", "https://eu.gateway.example.com")
            , ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
    gatewayApiKey (resolve environment explicitOptions)
      `shouldBe` Just "provider-key"

  it "keeps https://eu.gateway.example.com.attacker.example and https://eu.gateway.example.com@evil.com/v1 and uses no gateway key" $ do
    let environment =
          gatewayEnvironment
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
          gatewayEnvironment
            [ ("LANGSMITH_GATEWAY_API_KEY", "gateway-key")
            , ("OPENAI_API_KEY", "provider-key")
            ]
    gatewayApiKey (resolve environment options)
      `shouldBe` Just "provider-key"

  it "ignores the gateway key when the gateway is off" $ do
    let environment =
          gatewayEnvironment
            [("LANGSMITH_GATEWAY_API_KEY", "gateway-key")]
        explicitOptions =
          options
            { gatewayExplicitBaseUrl =
                Just "https://eu.gateway.example.com/openai/v1"
            }
    gatewayApiKey (resolve environment explicitOptions)
      `shouldBe` Nothing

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

-- | Resolve a gateway configuration with no request-scoped override.
resolve :: Map Text Text -> GatewayOptions -> GatewayConfig
resolve environment gatewayOptions =
  resolveGatewayConfig (GatewayContext Nothing) environment gatewayOptions

-- | An environment snapshot in which @LANGSMITH_GATEWAY@ has the given value.
withSwitch :: Text -> Map Text Text
withSwitch value = Map.singleton "LANGSMITH_GATEWAY" value

-- | An environment snapshot assembled from the given variables.
gatewayEnvironment :: [(Text, Text)] -> Map Text Text
gatewayEnvironment = Map.fromList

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
