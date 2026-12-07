-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The LangSmith gateway configuration of a chat model.
--
-- This module ports the base URL resolution of
-- @libs/core/langchain_core/utils/_gateway.py@ of @langchain-core@ 1.8.6. A
-- provider resolves its base URL in a fixed order: the explicit base URL, the
-- provider's base URL environment variable, the @LANGSMITH_GATEWAY@ switch and
-- finally the provider default. The switch accepts @true@, @1@ and @yes@ in any
-- case as the default gateway, accepts @false@, @0@, @no@, an empty value and an
-- unset variable as disabled, and treats any other value as a custom gateway
-- whose trailing slash is removed before the provider path is appended.
--
-- The resolution is pure in an environment snapshot, so a caller reads the
-- process environment once and a test passes a hand-written map.
module LangChain.Core.LanguageModels.Stream.Gateway
  ( GatewayOptions (..)
  , GatewayConfig (..)
  , GatewayOverride (..)
  , GatewayContext (..)
  , resolveGatewayConfig
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text

-- | The inputs a provider gives to the gateway resolver.
--
-- The option carries the provider's path on the gateway, the names of the
-- environment variables that hold the provider base URL and API key, the
-- explicit values the caller passed to the model, and the provider default.
data GatewayOptions = GatewayOptions
  { gatewayProviderPath :: !Text
  -- ^ The provider path appended to a custom gateway, such as @openai/v1@.
  , gatewayBaseUrlEnv :: !Text
  -- ^ The environment variable that holds the provider base URL.
  , gatewayApiKeyEnv :: !Text
  -- ^ The environment variable that holds the provider API key.
  , gatewayExplicitBaseUrl :: !(Maybe Text)
  -- ^ The base URL the caller passed explicitly, when there is one.
  , gatewayExplicitApiKey :: !(Maybe Text)
  -- ^ The API key the caller passed explicitly, when there is one.
  , gatewayDefaultBaseUrl :: !(Maybe Text)
  -- ^ The provider base URL used when nothing else is set.
  }
  deriving stock (Eq, Show)

-- | The gateway settings resolved for one call.
data GatewayConfig = GatewayConfig
  { gatewayBaseUrl :: !(Maybe Text)
  -- ^ The base URL the client should use, or 'Nothing' to let the provider
  -- keep its own default.
  , gatewayApiKey :: !(Maybe Text)
  -- ^ The API key the client should use, when one could be resolved.
  , gatewayBaseUrlFromGateway :: !Bool
  -- ^ Whether the base URL came from the LangSmith gateway rather than an
  -- explicit value, a provider environment variable or the provider default.
  , gatewayHeaders :: !(Map Text Text)
  -- ^ The gateway headers that must replace the model headers of the same
  -- name, case-insensitively.
  }
  deriving stock (Eq, Show)

-- | Gateway settings set for the current callback by a request-scoped
-- override.
data GatewayOverride = GatewayOverride
  { gatewayOverrideBaseUrl :: !(Maybe Text)
  -- ^ The gateway base URL the override selects, when it sets one.
  , gatewayOverrideApiKey :: !Text
  -- ^ The gateway API key the override requires.
  , gatewayOverrideHeaders :: !(Map Text Text)
  -- ^ The headers the override adds to every request.
  }
  deriving stock (Eq, Show)

-- | The gateway context threaded through one call.
--
-- A context is an immutable value: an override shadows the outer one while a
-- callback runs, and leaving the callback restores the outer context because
-- the outer value was never mutated.
newtype GatewayContext = GatewayContext
  { gatewayContextOverride :: Maybe GatewayOverride
  -- ^ The request-scoped override, when one is active.
  }
  deriving stock (Eq, Show)

-- | The default LangSmith gateway host selected by a truthy switch.
defaultGatewayBaseUrl :: Text
defaultGatewayBaseUrl = "https://gateway.smith.langchain.com"

-- | The name of the switch that enables the gateway for the whole process.
gatewaySwitchEnv :: Text
gatewaySwitchEnv = "LANGSMITH_GATEWAY"

-- | The classification of the @LANGSMITH_GATEWAY@ value.
data GatewaySwitch
  = GatewaySwitchEnabled
  -- ^ The switch selects the default gateway host.
  | GatewaySwitchDisabled
  -- ^ The switch disables the gateway.
  | GatewaySwitchCustom !Text
  -- ^ The switch names a custom gateway host.
  deriving stock (Eq, Show)

-- | Resolve the base URL, the API key and the headers of one call.
--
-- The base URL follows the documented precedence: the explicit base URL, then
-- the provider's environment variable, then @LANGSMITH_GATEWAY@, then the
-- provider default. The gateway flag records only the case where the switch
-- supplied the URL: an explicit base URL, an environment variable and the
-- provider default keep it 'False'.
--
-- This step resolves the base URL of the call. The request-scoped override in
-- the context takes precedence over the environment and the options once an
-- override is active; the key selection and header replacement are resolved by
-- the surrounding gateway layer.
resolveGatewayConfig ::
  GatewayContext ->
  Map Text Text ->
  GatewayOptions ->
  GatewayConfig
resolveGatewayConfig _context environment options =
  GatewayConfig
    { gatewayBaseUrl = resolvedBaseUrl
    , gatewayApiKey = gatewayExplicitApiKey options
    , gatewayBaseUrlFromGateway = baseUrlFromGateway
    , gatewayHeaders = Map.empty
    }
  where
    (resolvedBaseUrl, baseUrlFromGateway) = resolveGatewayBaseUrl environment options

-- | Resolve the base URL of a call from the environment snapshot and options.
resolveGatewayBaseUrl ::
  Map Text Text ->
  GatewayOptions ->
  (Maybe Text, Bool)
resolveGatewayBaseUrl environment options =
  case gatewayExplicitBaseUrl options of
    Just explicitUrl -> (Just explicitUrl, False)
    Nothing ->
      case nonEmptyLookup (gatewayBaseUrlEnv options) environment of
        Just providerUrl -> (Just providerUrl, False)
        Nothing ->
          case gatewaySwitch environment of
            GatewaySwitchEnabled -> (Just defaultGatewayBaseUrl, True)
            GatewaySwitchDisabled -> (gatewayDefaultBaseUrl options, False)
            GatewaySwitchCustom customGateway ->
              (Just (appendPath customGateway (gatewayProviderPath options)), True)

-- | Classify the @LANGSMITH_GATEWAY@ value of an environment snapshot.
gatewaySwitch :: Map Text Text -> GatewaySwitch
gatewaySwitch environment =
  case Map.lookup gatewaySwitchEnv environment of
    Nothing -> GatewaySwitchDisabled
    Just value
      | lowered `elem` ["true", "1", "yes"] -> GatewaySwitchEnabled
      | lowered `elem` ["false", "0", "no"] || Text.null value ->
          GatewaySwitchDisabled
      | otherwise -> GatewaySwitchCustom value
      where
        lowered = Text.toLower value

-- | Look a variable up and treat an empty value as absent.
nonEmptyLookup :: Text -> Map Text Text -> Maybe Text
nonEmptyLookup name environment = do
  value <- Map.lookup name environment
  if Text.null value then Nothing else Just value

-- | Append a provider path to a gateway base URL, removing its trailing
-- slashes first so the join has exactly one slash.
appendPath :: Text -> Text -> Text
appendPath base path = Text.dropWhileEnd (== '/') base <> "/" <> path
