-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The LangSmith gateway configuration of a chat model.
--
-- Ported from @libs/core/langchain_core/utils/_gateway.py@ of @langchain-core@
-- 1.8.6. This module provides the base URL and API key resolution. A
-- provider resolves its base URL in a fixed order: the explicit base URL, the
-- provider's base URL environment variable, the @LANGSMITH_GATEWAY@ switch and
-- finally the provider default. The switch accepts @true@, @1@ and @yes@ in any
-- case as the default gateway, accepts @false@, @0@, @no@, an empty value and an
-- unset variable as disabled, and treats any other value as a custom gateway
-- whose trailing slash is removed before the provider path is appended.
--
-- The API key follows the origin of the resolved base URL: an explicit key is
-- kept, the gateway supplies its own key, the LangSmith key or the provider key,
-- and off the gateway only a provider key or, on the gateway's origin, a
-- fallback to the gateway key is used. The resolution is pure in an environment
-- snapshot, so a caller reads the process environment once and a test passes a
-- hand-written map.
module LangChain.Core.LanguageModels.Stream.Gateway
  ( GatewayOptions (..)
  , GatewayConfig (..)
  , GatewayOverride (..)
  , GatewayContext (..)
  , mkGatewayOverride
  , withGatewayOverride
  , resolveGatewayConfig
  , gatewayEnvironment
  , sameOrigin
  , gatewayMetadataHeader
  , gatewayMetadataResponseKey
  , applyGatewayHeaders
  , parseGatewayMetadata
  , gatewayRunMetadata
  , stripGatewayMetadata
  ) where

import Control.Monad (forM, guard)
import Data.Aeson (Value (..), decodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isDigit)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import System.Environment (lookupEnv)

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

-- | Build a request-scoped gateway override from a base URL, a key and its
-- headers.
--
-- An empty key fails before the base URL is examined with
-- @A gateway API key is required.@. A base URL that is not an absolute @http@
-- or @https@ URL fails with @Invalid gateway base URL: '<url>'@. A valid base
-- URL keeps its path and loses a trailing slash. A 'Nothing' base URL leaves
-- the base URL to the surrounding resolution while the key and the headers
-- still apply.
mkGatewayOverride ::
  Maybe Text ->
  Text ->
  Map Text Text ->
  Either Text GatewayOverride
mkGatewayOverride maybeBaseUrl apiKey headers
  | Text.null apiKey = Left "A gateway API key is required."
  | otherwise =
      case maybeBaseUrl of
        Nothing -> Right (GatewayOverride Nothing apiKey headers)
        Just baseUrl ->
          case parseOrigin baseUrl of
            Nothing ->
              Left ("Invalid gateway base URL: '" <> baseUrl <> "'")
            Just _ ->
              Right
                ( GatewayOverride
                    (Just (Text.dropWhileEnd (== '/') baseUrl))
                    apiKey
                    headers
                )

-- | Run a callback with a request-scoped gateway override in force.
--
-- The callback receives a context whose override extends the outer one. The
-- outer context is an immutable value, so it is visible again when the callback
-- returns or throws, and a nested call restores the enclosing override rather
-- than the process default.
withGatewayOverride ::
  GatewayOverride ->
  GatewayContext ->
  (GatewayContext -> IO a) ->
  IO a
withGatewayOverride override outerContext action =
  action (outerContext {gatewayContextOverride = Just override})

-- | The default LangSmith gateway host selected by a truthy switch.
defaultGatewayBaseUrl :: Text
defaultGatewayBaseUrl = "https://gateway.smith.langchain.com"

-- | The name of the switch that enables the gateway for the whole process.
gatewaySwitchEnv :: Text
gatewaySwitchEnv = "LANGSMITH_GATEWAY"

-- | The environment variable that holds the gateway's own API key.
gatewayApiKeyEnvName :: Text
gatewayApiKeyEnvName = "LANGSMITH_GATEWAY_API_KEY"

-- | The environment variable that holds the LangSmith API key.
langsmithApiKeyEnvName :: Text
langsmithApiKeyEnvName = "LANGSMITH_API_KEY"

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
-- The key follows the origin of the resolved base URL. An explicit key is kept
-- unchanged. When the gateway supplied the base URL, its key wins, then the
-- LangSmith key, then the provider key. Otherwise the provider key wins, and a
-- base URL on the gateway's origin falls back to the gateway key only after the
-- provider key. The gateway key is never read when the gateway is off.
--
-- When a request-scoped override is active, its base URL, key and headers take
-- precedence over the environment and the options. An explicit base URL that
-- already lies under the override's host keeps its own path.
resolveGatewayConfig ::
  GatewayContext ->
  Map Text Text ->
  GatewayOptions ->
  GatewayConfig
resolveGatewayConfig context environment options =
  case gatewayContextOverride context of
    Nothing -> resolveGatewayConfigWithoutOverride environment options
    Just override ->
      let GatewayBaseResolution resolvedBaseUrl baseUrlFromGateway _ =
            resolveOverrideBaseUrl override environment options
       in GatewayConfig
            { gatewayBaseUrl = resolvedBaseUrl
            , gatewayApiKey = Just (gatewayOverrideApiKey override)
            , gatewayBaseUrlFromGateway = baseUrlFromGateway
            , gatewayHeaders = gatewayOverrideHeaders override
            }

-- | Read the process environment snapshot a gateway resolution needs.
--
-- The snapshot holds the @LANGSMITH_GATEWAY@ switch, the gateway key, the
-- LangSmith key and the provider base-URL and API-key variables named by the
-- options. An unset variable is omitted and an empty value is kept, so the
-- resolver can treat it as absent. This is the only function of the module that
-- reads the process environment; 'resolveGatewayConfig' stays pure in the
-- returned map, which lets a caller read the environment once and lets a test
-- pass a hand-written snapshot.
gatewayEnvironment :: GatewayOptions -> IO (Map Text Text)
gatewayEnvironment options = do
  values <- forM names $ \name -> (,) name <$> lookupEnv (Text.unpack name)
  pure (Map.fromList [(name, Text.pack value) | (name, Just value) <- values])
  where
    names =
      [ gatewaySwitchEnv
      , gatewayApiKeyEnvName
      , langsmithApiKeyEnvName
      , gatewayBaseUrlEnv options
      , gatewayApiKeyEnv options
      ]

-- | Resolve a call when no request-scoped override is in force.
resolveGatewayConfigWithoutOverride ::
  Map Text Text ->
  GatewayOptions ->
  GatewayConfig
resolveGatewayConfigWithoutOverride environment options =
  GatewayConfig
    { gatewayBaseUrl = resolvedBaseUrl
    , gatewayApiKey =
        resolveGatewayApiKey
          environment
          options
          resolvedBaseUrl
          baseUrlFromGateway
          gatewayOrigin
    , gatewayBaseUrlFromGateway = baseUrlFromGateway
    , gatewayHeaders = Map.empty
    }
  where
    GatewayBaseResolution resolvedBaseUrl baseUrlFromGateway gatewayOrigin =
      resolveGatewayBaseUrl environment options

-- | Resolve the base URL of a call while a request-scoped override is active.
--
-- A 'Just' base URL on the override beats the explicit base URL and the
-- environment. An explicit base URL that already lies under the override's
-- host keeps its own path, so a provider-specific gateway path is not lost; any
-- other URL is replaced by the provider path on the override's host. A
-- 'Nothing' base URL leaves the normal resolution in place while the override
-- still supplies the key and the headers.
resolveOverrideBaseUrl ::
  GatewayOverride ->
  Map Text Text ->
  GatewayOptions ->
  GatewayBaseResolution
resolveOverrideBaseUrl override environment options =
  case gatewayOverrideBaseUrl override of
    Nothing -> resolveGatewayBaseUrl environment options
    Just gatewayBase ->
      let resolvedBaseUrl =
            case gatewayExplicitBaseUrl options of
              Just explicitBaseUrl
                | underGatewayBase gatewayBase explicitBaseUrl -> explicitBaseUrl
              _ -> appendPath gatewayBase (gatewayProviderPath options)
       in GatewayBaseResolution (Just resolvedBaseUrl) True (Just gatewayBase)

-- | Whether an explicit base URL already lies under a gateway base URL.
underGatewayBase :: Text -> Text -> Bool
underGatewayBase gatewayBase explicitBaseUrl =
  (gatewayBase <> "/") `Text.isPrefixOf` explicitBaseUrl

-- | The result of resolving the base URL of a call: the resolved base URL,
-- whether the gateway switch supplied it, and the gateway's own base URL when
-- the switch enables it.
data GatewayBaseResolution = GatewayBaseResolution
  !(Maybe Text)
  !Bool
  !(Maybe Text)
  deriving stock (Eq, Show)

-- | Resolve the base URL of a call from the environment snapshot and options.
resolveGatewayBaseUrl ::
  Map Text Text ->
  GatewayOptions ->
  GatewayBaseResolution
resolveGatewayBaseUrl environment options =
  case gatewayExplicitBaseUrl options of
    Just explicitUrl ->
      GatewayBaseResolution (Just explicitUrl) False gatewayOrigin
    Nothing ->
      case nonEmptyLookup (gatewayBaseUrlEnv options) environment of
        Just providerUrl ->
          GatewayBaseResolution (Just providerUrl) False gatewayOrigin
        Nothing ->
          case gatewaySwitch environment of
            GatewaySwitchEnabled ->
              GatewayBaseResolution
                (Just defaultGatewayBaseUrl)
                True
                (Just defaultGatewayBaseUrl)
            GatewaySwitchDisabled ->
              GatewayBaseResolution
                (gatewayDefaultBaseUrl options)
                False
                Nothing
            GatewaySwitchCustom customGateway ->
              let customBaseUrl = appendPath customGateway (gatewayProviderPath options)
               in GatewayBaseResolution
                    (Just customBaseUrl)
                    True
                    (Just customBaseUrl)
  where
    gatewayOrigin =
      case gatewaySwitch environment of
        GatewaySwitchEnabled -> Just defaultGatewayBaseUrl
        GatewaySwitchDisabled -> Nothing
        GatewaySwitchCustom customGateway ->
          Just (appendPath customGateway (gatewayProviderPath options))

-- | Choose the API key of a call from the resolved base URL and the origin of
-- the gateway.
--
-- An explicit key is kept unchanged. On the gateway the gateway key wins, then
-- the LangSmith key, then the provider key. Off the gateway the provider key
-- wins, and an explicit or provider base URL on the gateway's origin may fall
-- back to the gateway key after the provider key. A missing gateway origin
-- means the gateway is off, so its key is never read.
resolveGatewayApiKey ::
  Map Text Text ->
  GatewayOptions ->
  Maybe Text ->
  Bool ->
  Maybe Text ->
  Maybe Text
resolveGatewayApiKey environment options resolvedBaseUrl baseUrlFromGateway gatewayOrigin =
  case gatewayExplicitApiKey options of
    Just explicitKey -> Just explicitKey
    Nothing
      | baseUrlFromGateway ->
          firstPresent [gatewayKey, langsmithKey, providerKey]
      | otherwise ->
          case providerKey of
            Just key -> Just key
            Nothing -> do
              origin <- gatewayOrigin
              baseUrl <- resolvedBaseUrl
              guard (sameOrigin baseUrl origin)
              gatewayKey
  where
    providerKey = nonEmptyLookup (gatewayApiKeyEnv options) environment
    gatewayKey = nonEmptyLookup gatewayApiKeyEnvName environment
    langsmithKey = nonEmptyLookup langsmithApiKeyEnvName environment

-- | The first present value of a preference list.
firstPresent :: [Maybe Text] -> Maybe Text
firstPresent [] = Nothing
firstPresent (Just value : _) = Just value
firstPresent (Nothing : rest) = firstPresent rest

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

-- | Whether two URLs share an origin: the same scheme, host and effective port.
--
-- The scheme and host are compared case-insensitively, and an omitted port is
-- the default of its scheme (@443@ for https and @80@ for http). Only @http@
-- and @https@ URLs have an origin; a relative URL, another scheme or a URL with
-- user information never shares the origin of a gateway.
sameOrigin :: Text -> Text -> Bool
sameOrigin left right =
  case (parseOrigin left, parseOrigin right) of
    (Just leftOrigin, Just rightOrigin) -> leftOrigin == rightOrigin
    _ -> False

-- | The origin of an absolute URL.
data Origin = Origin
  { originScheme :: !Text
  , originHost :: !Text
  , originPort :: !Int
  }
  deriving stock (Eq, Show)

-- | Parse the scheme, host and effective port of a URL.
parseOrigin :: Text -> Maybe Origin
parseOrigin url = do
  let (scheme, rest) = Text.breakOn "://" url
  guard (not (Text.null rest))
  let loweredScheme = Text.toLower scheme
  guard (loweredScheme == "http" || loweredScheme == "https")
  let authority =
        Text.takeWhile
          (\character -> character /= '/' && character /= '?' && character /= '#')
          (Text.drop 3 rest)
  guard (not (Text.null authority))
  guard (not (Text.any (== '@') authority))
  let (host, maybePort) = splitAuthority authority
  guard (not (Text.null host))
  port <- case maybePort of
    Nothing -> Just (defaultPort loweredScheme)
    Just portText -> parsePort portText
  pure
    Origin
      { originScheme = loweredScheme
      , originHost = Text.toLower host
      , originPort = port
      }

-- | Split an authority into its host and optional port, keeping an IPv6
-- literal's brackets so the host stays unambiguous.
splitAuthority :: Text -> (Text, Maybe Text)
splitAuthority authority
  | Text.isPrefixOf "[" authority =
      let (host, afterHost) = Text.breakOn "]" authority
          portText = Text.drop 1 (Text.drop 1 afterHost)
       in ( host <> "]"
          , if Text.null portText then Nothing else Just portText
          )
  | otherwise =
      case Text.breakOn ":" authority of
        (host, portText)
          | Text.null portText -> (host, Nothing)
          | otherwise -> (host, Just (Text.drop 1 portText))

-- | The default port of a scheme.
defaultPort :: Text -> Int
defaultPort scheme
  | scheme == "https" = 443
  | otherwise = 80

-- | Parse a decimal port number within the valid range.
parsePort :: Text -> Maybe Int
parsePort text = do
  guard (not (Text.null text))
  guard (Text.all isDigit text)
  case reads (Text.unpack text) of
    [(port, "")]
      | port >= 0 && port <= 65535 -> Just port
    _ -> Nothing

-- | The HTTP response header the LangSmith gateway uses to return the
-- per-request metadata of a call.
gatewayMetadataHeader :: Text
gatewayMetadataHeader = "X-LangSmith-Gateway-Metadata"

-- | The response metadata key under which a provider surfaces the parsed
-- gateway metadata.
--
-- The key is also the one the message and the events must not show, because
-- the metadata is traced on the run instead.
gatewayMetadataResponseKey :: Text
gatewayMetadataResponseKey = "lc_gateway_metadata"

-- | Apply the gateway headers to the model headers.
--
-- A gateway header replaces every model header of the same name, compared
-- case-insensitively, so a gateway @authorization@ replaces a model
-- @Authorization@. The gateway entry keeps its own spelling of the name. An
-- empty gateway map returns the model map unchanged.
applyGatewayHeaders :: Map Text Text -> Map Text Text -> Map Text Text
applyGatewayHeaders modelHeaders gatewayHeaders
  | Map.null gatewayHeaders = modelHeaders
  | otherwise =
      Map.union gatewayHeaders $
        Map.filterWithKey
          (\name _ -> Text.toLower name `Set.notMember` gatewayNames)
          modelHeaders
  where
    gatewayNames = Set.fromList (map Text.toLower (Map.keys gatewayHeaders))

-- | Parse the gateway metadata of a response header map.
--
-- The @X-LangSmith-Gateway-Metadata@ header is matched case-insensitively and
-- its value must be a JSON object. An absent header, a value that is not JSON
-- and a JSON value that is not an object all yield 'Nothing'.
parseGatewayMetadata :: Map Text Text -> Maybe Value
parseGatewayMetadata headers = do
  raw <- lookupHeaderCaseInsensitive gatewayMetadataHeader headers
  case decodeStrict' (encodeUtf8 raw) of
    Just value@Object {} -> Just value
    _ -> Nothing

-- | The run metadata a gateway response contributes to a call.
--
-- The whole gateway metadata object is kept under @ls_gateway_info@. Its
-- @model@ and @provider@ strings are also promoted to @ls_model_name@ and
-- @ls_provider@ when they are non-empty after trimming, so the resolved gateway
-- identity takes precedence over the request-time metadata. A value that is not
-- a JSON object yields only @ls_gateway_info@.
gatewayRunMetadata :: Value -> Map Text Value
gatewayRunMetadata gatewayMetadata =
  Map.fromList $
    [("ls_gateway_info", gatewayMetadata)]
      <> maybe [] (\model -> [("ls_model_name", String model)]) (textField "model")
      <> maybe
        []
        (\provider -> [("ls_provider", String provider)])
        (textField "provider")
  where
    textField key =
      case gatewayMetadata of
        Object object ->
          case KeyMap.lookup (Key.fromText key) object of
            Just (String value)
              | not (Text.null (Text.strip value)) -> Just (Text.strip value)
            _ -> Nothing
        _ -> Nothing

-- | Remove the gateway metadata from a response metadata map.
--
-- The @lc_gateway_metadata@ key is tracing-only, so it must be absent from the
-- message response metadata and from the events.
stripGatewayMetadata :: Map Text Value -> Map Text Value
stripGatewayMetadata = Map.delete gatewayMetadataResponseKey

-- | Look a header up by name, ignoring the case of the name.
lookupHeaderCaseInsensitive :: Text -> Map Text Text -> Maybe Text
lookupHeaderCaseInsensitive name headers =
  case
      [ value
      | (header, value) <- Map.toList headers
      , Text.toLower header == loweredName
      ] of
    [] -> Nothing
    value : _ -> Just value
  where
    loweredName = Text.toLower name
