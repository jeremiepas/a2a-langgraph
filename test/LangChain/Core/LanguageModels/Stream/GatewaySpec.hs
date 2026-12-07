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

-- | Resolve a gateway configuration with no request-scoped override.
resolve :: Map Text Text -> GatewayOptions -> GatewayConfig
resolve environment gatewayOptions =
  resolveGatewayConfig (GatewayContext Nothing) environment gatewayOptions

-- | An environment snapshot in which @LANGSMITH_GATEWAY@ has the given value.
withSwitch :: Text -> Map Text Text
withSwitch value = Map.singleton "LANGSMITH_GATEWAY" value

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
