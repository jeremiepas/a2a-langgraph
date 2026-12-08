-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangChain <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}

-- | The allowlisted reader: a JSON value back into a typed Haskell value, with
-- the registry, the mapping table, the depth limit and the validator.
module LangChain.Core.Load.Load
  ( Registry (..)
  , RegistryEntry (..)
  , emptyRegistry
  , registryFromTypes
  , withType
  , registryLookup
  , messagesRegistry
  , coreRegistry
  , LoadPolicy (..)
  , defaultPolicy
  , messagesPolicy
  , corePolicy
  , withSecrets
  , withMaxDepth
  , withIgnoreUnserializableFields
  , withValidator
  , defaultInitValidator
  , load
  , loads
  , loadAs
  , loadsAs
  , loadData
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..), eitherDecode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as ByteStringLazy
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import LangChain.Core.Agents
  ( AgentAction
  , AgentActionMessageLog
  , AgentFinish
  )
import LangChain.Core.Load.Mapping (IdMap, allMappings, resolveId)
import LangChain.Core.Load.Serializable
  ( LCId
  , LCSerializable (..)
  , LoadError (..)
  , Loaded (..)
  , fromLoaded
  )
import LangChain.Core.Load.Validation
  ( isBlockedTemplateFormat
  , jinja2ErrorMessage
  , lcEscapedKey
  , unescapeValue
  )
import LangChain.Core.Messages.AI (AIMessage, AIMessageChunk)
import LangChain.Core.Messages.Base (BaseMessage)
import LangChain.Core.Messages.Chat (ChatMessage, ChatMessageChunk)
import LangChain.Core.Messages.Function (FunctionMessage, FunctionMessageChunk)
import LangChain.Core.Messages.Human (HumanMessage, HumanMessageChunk)
import LangChain.Core.Messages.Modifier (RemoveMessage)
import LangChain.Core.Messages.System (SystemMessage, SystemMessageChunk)
import LangChain.Core.Messages.Tool (ToolMessage, ToolMessageChunk)
import LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration
  , ChatGenerationChunk
  )
import LangChain.Core.Outputs.Generation (Generation, GenerationChunk)
import LangChain.Core.Runnables.Passthrough (RunnablePick)

-- | The allowed list the reader builds from: the identifiers a caller permits
-- and, for each, the decoder that constructs its value.
--
-- An identifier the registry does not declare is never built. A registry is
-- built from declarations with 'registryFromTypes' or 'withType', or one of the
-- named sets 'messagesRegistry' and 'coreRegistry'.
data Registry = Registry
  { -- | The identifiers the caller permits.
    registryIds :: !(Set LCId)
  , -- | The decoder of each permitted identifier.
    registryDecoders :: !(Map.Map LCId (Map.Map Text Loaded -> Either LoadError Loaded))
  }

-- | One type the caller declares to a registry, hidden behind its declaration.
data RegistryEntry where
  -- | Wrap a type's proxy so its identifier and decoder can be read from its
  -- 'LCSerializable' declaration.
  RegistryEntry :: forall a. LCSerializable a => Proxy a -> RegistryEntry

-- | A registry that permits no identifier, so every object is refused.
emptyRegistry :: Registry
emptyRegistry = Registry {registryIds = Set.empty, registryDecoders = Map.empty}

-- | Build a registry from an explicit list of types.
--
-- Each type contributes its declared identifier and its 'lcFromKwargs' decoder,
-- so only the listed types can be built.
registryFromTypes :: [RegistryEntry] -> Registry
registryFromTypes entries =
  Registry
    { registryIds = Set.fromList (map registryEntryId entries)
    , registryDecoders =
        Map.fromList
          [ (registryEntryId entry, registryEntryDecoder entry)
          | entry <- entries
          ]
    }

-- | Add one type to a registry.
--
-- The type's declared identifier and decoder are inserted, so a later lookup
-- builds it and a registry that started empty can be extended one type at a
-- time.
withType :: forall a. LCSerializable a => Proxy a -> Registry -> Registry
withType proxy registry =
  let entry = RegistryEntry proxy
      identifier = registryEntryId entry
   in registry
        { registryIds = Set.insert identifier (registryIds registry)
        , registryDecoders =
            Map.insert identifier (registryEntryDecoder entry) (registryDecoders registry)
        }

-- | Look up the decoder of an identifier the registry declares.
--
-- This is the allowlist boundary: an identifier the registry does not declare
-- is refused with 'LCIdentifierNotAllowed' naming it, and is never built.
registryLookup
  :: Registry
  -> LCId
  -> Either LoadError (Map.Map Text Loaded -> Either LoadError Loaded)
registryLookup registry identifier =
  maybe
    (Left (LCIdentifierNotAllowed identifier))
    Right
    (Map.lookup identifier (registryDecoders registry))

-- | The named set of the modern message types.
--
-- It holds the nine types of the Python @_MESSAGES_ALLOWED_CLASS_NAMES@:
-- 'AIMessage', 'AIMessageChunk', 'HumanMessage', 'HumanMessageChunk',
-- 'SystemMessage', 'SystemMessageChunk', 'ToolMessage', 'ToolMessageChunk' and
-- 'RemoveMessage'. The base, chat and function types are kept out, exactly as
-- the Python @messages@ mode keeps them out.
messagesRegistry :: Registry
messagesRegistry =
  registryFromTypes
    [ RegistryEntry (Proxy @AIMessage)
    , RegistryEntry (Proxy @AIMessageChunk)
    , RegistryEntry (Proxy @HumanMessage)
    , RegistryEntry (Proxy @HumanMessageChunk)
    , RegistryEntry (Proxy @SystemMessage)
    , RegistryEntry (Proxy @SystemMessageChunk)
    , RegistryEntry (Proxy @ToolMessage)
    , RegistryEntry (Proxy @ToolMessageChunk)
    , RegistryEntry (Proxy @RemoveMessage)
    ]

-- | The named set of the ported core types.
--
-- It holds every ported message type, including the base, chat and function
-- types the @messages@ mode excludes, the ported generation and agent action
-- types: 'Generation', 'GenerationChunk', 'ChatGeneration',
-- 'ChatGenerationChunk', 'AgentAction', 'AgentActionMessageLog' and
-- 'AgentFinish', and the serializable runnable types this library ports,
-- currently 'RunnablePick'.
coreRegistry :: Registry
coreRegistry =
  registryFromTypes
    [ RegistryEntry (Proxy @AIMessage)
    , RegistryEntry (Proxy @AIMessageChunk)
    , RegistryEntry (Proxy @BaseMessage)
    , RegistryEntry (Proxy @HumanMessage)
    , RegistryEntry (Proxy @HumanMessageChunk)
    , RegistryEntry (Proxy @SystemMessage)
    , RegistryEntry (Proxy @SystemMessageChunk)
    , RegistryEntry (Proxy @ChatMessage)
    , RegistryEntry (Proxy @ChatMessageChunk)
    , RegistryEntry (Proxy @FunctionMessage)
    , RegistryEntry (Proxy @FunctionMessageChunk)
    , RegistryEntry (Proxy @ToolMessage)
    , RegistryEntry (Proxy @ToolMessageChunk)
    , RegistryEntry (Proxy @RemoveMessage)
    , RegistryEntry (Proxy @Generation)
    , RegistryEntry (Proxy @GenerationChunk)
    , RegistryEntry (Proxy @ChatGeneration)
    , RegistryEntry (Proxy @ChatGenerationChunk)
    , RegistryEntry (Proxy @AgentAction)
    , RegistryEntry (Proxy @AgentActionMessageLog)
    , RegistryEntry (Proxy @AgentFinish)
    , RegistryEntry (Proxy @RunnablePick)
    ]

-- | The options that govern one read: the allowed registry, the accepted root
-- namespaces, the caller's secret map, the nesting limit, the
-- @not_implemented@ flag and the constructor-argument validator.
data LoadPolicy = LoadPolicy
  { -- | The identifiers the caller permits and their decoders.
    loadRegistry :: !Registry
  , -- | The old-to-current identifier mappings the reader applies before the
    -- registry lookup.
    loadMappings :: !IdMap
  , -- | The first identifier segments the reader accepts as a namespace.
    loadNamespaces :: !(Set Text)
  , -- | The secret values the caller supplies, keyed by secret id.
    loadSecrets :: !(Map.Map Text Text)
  , -- | The maximum nesting depth of dictionaries and lists.
    loadMaxDepth :: !Int
  , -- | Whether a @not_implemented@ value becomes @null@ instead of an error.
    loadIgnoreUnserializableFields :: !Bool
  , -- | The validator called with the identifier and constructor arguments
    -- before an object is built.
    loadInitValidator :: LCId -> Map.Map Text Loaded -> Either LoadError ()
  }

-- | The default policy for a caller-supplied registry.
--
-- It accepts the @langchain@ and @langchain_core@ root namespaces, supplies no
-- secrets, limits nesting to 200 levels, refuses @not_implemented@ values and
-- validates constructor arguments with 'defaultInitValidator', which refuses
-- Jinja2 templates.
defaultPolicy :: Registry -> LoadPolicy
defaultPolicy registry =
  LoadPolicy
    { loadRegistry = registry
    , loadMappings = allMappings
    , loadNamespaces = defaultNamespaces
    , loadSecrets = Map.empty
    , loadMaxDepth = 200
    , loadIgnoreUnserializableFields = False
    , loadInitValidator = defaultInitValidator
    }

-- | The policy of the @messages@ named set: the modern message types.
messagesPolicy :: LoadPolicy
messagesPolicy = defaultPolicy messagesRegistry

-- | The policy of the @core@ named set: the ported core types.
corePolicy :: LoadPolicy
corePolicy = defaultPolicy coreRegistry

-- | The root namespaces the reader accepts by default.
--
-- Only the two namespaces this library can build from are kept; the partner
-- package namespaces of the Python @DEFAULT_NAMESPACES@ are not ported, because
-- the reader cannot import a name by path.
defaultNamespaces :: Set Text
defaultNamespaces = Set.fromList ["langchain", "langchain_core"]

-- | Supply the caller's secret map, replacing any secret map already set.
--
-- This is the reader's only source of secret values; it never reads the
-- environment or the payload.
withSecrets :: Map.Map Text Text -> LoadPolicy -> LoadPolicy
withSecrets secrets policy = policy {loadSecrets = secrets}

-- | Set the maximum nesting depth of dictionaries and lists.
withMaxDepth :: Int -> LoadPolicy -> LoadPolicy
withMaxDepth depth policy = policy {loadMaxDepth = depth}

-- | Set whether a @not_implemented@ value becomes @null@ instead of an error.
withIgnoreUnserializableFields :: Bool -> LoadPolicy -> LoadPolicy
withIgnoreUnserializableFields ignore policy =
  policy {loadIgnoreUnserializableFields = ignore}

-- | Set the validator called with the identifier and constructor arguments
-- before an object is built.
withValidator
  :: (LCId -> Map.Map Text Loaded -> Either LoadError ())
  -> LoadPolicy
  -> LoadPolicy
withValidator validator policy = policy {loadInitValidator = validator}

-- | The default constructor-argument validator: refuse Jinja2 templates.
--
-- The validator ignores the identifier, as the Python
-- @_block_jinja2_templates@ does, and reads only @template_format@ from the
-- constructor arguments. A @jinja2@ format is refused with
-- 'LCValidationFailed' carrying the exact Python message; @f-string@ and every
-- other format are allowed.
defaultInitValidator :: LCId -> Map.Map Text Loaded -> Either LoadError ()
defaultInitValidator identifier kwargs
  | isBlockedTemplateFormat (templateFormat kwargs) =
      Left (LCValidationFailed identifier jinja2ErrorMessage)
  | otherwise = Right ()
  where
    templateFormat fields = case Map.lookup "template_format" fields of
      Just (LoadedString format) -> Just format
      _ -> Nothing

-- | The identifier of a registry entry, read from its declaration.
registryEntryId :: RegistryEntry -> LCId
registryEntryId (RegistryEntry proxy) = lcId proxy

-- | The decoder of a registry entry, lifted into a 'Loaded' value.
registryEntryDecoder :: RegistryEntry -> Map.Map Text Loaded -> Either LoadError Loaded
registryEntryDecoder (RegistryEntry (_ :: Proxy a)) kwargs =
  LoadedSerializable <$> (lcFromKwargs kwargs :: Either LoadError a)

-- | Read a JSON value into a 'Loaded' tree, building only the serializable
-- objects the policy's registry declares.
--
-- The walk is depth-first: the children of an ordinary dictionary and the
-- elements of a list are loaded before the dictionary itself is revived, so a
-- constructor's @kwargs@ arrive already loaded. An escaped user dictionary is
-- unwrapped first and its contents are returned as plain data, never as an
-- object, even when its identifier is allowed.
--
-- The walk counts the depth of dictionaries and lists, incrementing the counter
-- on every child, and refuses a value nested more than the policy's
-- 'loadMaxDepth' levels (200 by default) with 'LCTooDeep' before descending into
-- it. A value nested exactly at the limit is read normally.
--
-- At a dictionary the three @lc=1@ kinds are handled in turn: a @secret@ marker
-- resolves its id from the policy's secret map (a miss is @null@), a
-- @not_implemented@ object is refused unless the policy ignores unserializable
-- fields (then it is @null@), and a @constructor@ is built only when its
-- identifier is in the registry and its first segment is an allowed namespace.
-- Any other dictionary is returned as a 'LoadedObject'.
load :: LoadPolicy -> Value -> Either LoadError Loaded
load policy = go 0
  where
    maxDepth = loadMaxDepth policy
    go depth value
      | depth > maxDepth = Left (LCTooDeep maxDepth)
      | otherwise = case value of
          Null -> Right LoadedNull
          Bool boolean -> Right (LoadedBool boolean)
          Number number -> Right (LoadedNumber number)
          String text -> Right (LoadedString text)
          Array values -> LoadedArray <$> traverse (go (depth + 1)) (toList values)
          Object object
            | isEscapedObject object ->
                Right (plainToLoaded (unescapeValue (Object object)))
            | otherwise -> do
                pairs <-
                  traverse
                    (\(key, nested) -> (Key.toText key,) <$> go (depth + 1) nested)
                    (KeyMap.toList object)
                reviveObject policy (Map.fromList pairs)

-- | Read JSON text into a 'Loaded' tree, building only the serializable objects
-- the policy's registry declares.
--
-- The text is parsed with the @aeson@ parser and the parsed value is read by
-- 'load'. A parse error is refused as 'LCJsonError' carrying the parser's
-- message; it is never mistaken for a value the reader could build.
loads :: LoadPolicy -> Text -> Either LoadError Loaded
loads policy text = parseJsonValue text >>= load policy

-- | Read a JSON value at the type the caller names.
--
-- The root object's identifier is translated through the policy's mappings and
-- must equal the identifier the requested type declares, and the policy's
-- registry must declare it; otherwise the read is refused with
-- 'LCIdentifierNotAllowed' naming the payload identifier. A matching identifier
-- is read by 'load' and recovered at the declared type by 'fromLoaded'.
loadAs :: forall a. LCSerializable a => LoadPolicy -> Value -> Either LoadError a
loadAs policy value =
  case rootIdentifier value of
    Nothing -> Left (LCIdentifierNotAllowed [])
    Just identifier
      | resolveId (loadMappings policy) identifier /= expected ->
          Left (LCIdentifierNotAllowed identifier)
      | otherwise -> load policy value >>= fromLoaded
  where
    expected = lcId (Proxy @a)

-- | Read JSON text at the type the caller names.
--
-- The text is parsed by the same parser as 'loads' and the parsed value is read
-- by 'loadAs', so a parse error is refused as 'LCJsonError' and every other
-- refusal is the one 'loadAs' returns.
loadsAs :: forall a. LCSerializable a => LoadPolicy -> Text -> Either LoadError a
loadsAs policy text = parseJsonValue text >>= loadAs policy

-- | Parse JSON text, refusing malformed text as 'LCJsonError'.
parseJsonValue :: Text -> Either LoadError Value
parseJsonValue text =
  case eitherDecode (ByteStringLazy.fromStrict (TextEncoding.encodeUtf8 text)) of
    Left parseError -> Left (LCJsonError (Text.pack parseError))
    Right value -> Right value

-- | The identifier at the root of a JSON object, when its @id@ field is a list
-- of text segments.
rootIdentifier :: Value -> Maybe LCId
rootIdentifier = \case
  Object object -> case KeyMap.lookup "id" object of
    Just (Array segments) -> traverse segmentText (toList segments)
    _ -> Nothing
  _ -> Nothing
  where
    segmentText = \case
      String segment -> Just segment
      _ -> Nothing

-- | Revive a dictionary whose children have already been loaded, applying the
-- three @lc=1@ kinds and otherwise returning plain data.
reviveObject :: LoadPolicy -> Map.Map Text Loaded -> Either LoadError Loaded
reviveObject policy fields
  | isLcOne lc
  , isKind "secret" typ
  , Just identifierValue <- Map.lookup "id" fields = do
      identifier <- decodeIdentifier identifierValue
      case identifier of
        [key] -> Right (maybe LoadedNull LoadedString (Map.lookup key (loadSecrets policy)))
        _ -> Left (LCInvalidShape "id")
  | isLcOne lc
  , isKind "not_implemented" typ
  , Just identifierValue <- Map.lookup "id" fields = do
      identifier <- decodeIdentifier identifierValue
      if loadIgnoreUnserializableFields policy
        then Right LoadedNull
        else Left (LCNotImplemented identifier (loadedRepr fields))
  | isLcOne lc
  , isKind "constructor" typ
  , Just identifierValue <- Map.lookup "id" fields = do
      identifier <- decodeIdentifier identifierValue
      loadConstructor policy identifier fields
  | otherwise = Right (LoadedObject fields)
  where
    lc = Map.lookup "lc" fields
    typ = Map.lookup "type" fields

-- | Build a constructor after the mapping, allowlist and namespace checks.
--
-- The payload identifier is first translated through the policy's mappings, so
-- a JavaScript or old message identifier is built with its current identifier's
-- decoder. An identifier whose translated form (or the payload form itself) the
-- registry does not declare is refused with 'LCIdentifierNotAllowed' naming the
-- payload identifier and is never built. The first identifier segment must then
-- be an allowed namespace, and the bare root @["langchain"]@ is refused. The
-- validator receives the identifier exactly as it appears in the payload (the
-- mapping key, not the resolved identifier) and the already-loaded constructor
-- arguments, and runs before the registry's decoder; a validator that returns
-- an error prevents construction.
loadConstructor
  :: LoadPolicy
  -> LCId
  -> Map.Map Text Loaded
  -> Either LoadError Loaded
loadConstructor policy identifier fields = do
  let decoders = registryDecoders (loadRegistry policy)
      resolved = resolveId (loadMappings policy) identifier
  decoder <- case Map.lookup resolved decoders <|> Map.lookup identifier decoders of
    Just decoder -> Right decoder
    Nothing -> Left (LCIdentifierNotAllowed identifier)
  checkNamespace policy identifier
  kwargs <- case Map.lookup "kwargs" fields of
    Nothing -> Right Map.empty
    Just (LoadedObject values) -> Right values
    Just _ -> Left (LCInvalidShape "kwargs")
  loadInitValidator policy identifier kwargs
  decoder kwargs

-- | Refuse an identifier whose first segment is not an allowed namespace, and
-- the bare root identifier @["langchain"]@.
checkNamespace :: LoadPolicy -> LCId -> Either LoadError ()
checkNamespace policy identifier = case identifier of
  [] -> Left (LCInvalidNamespace identifier)
  first : _
    | first `Set.notMember` loadNamespaces policy ->
        Left (LCInvalidNamespace identifier)
  _
    | identifier == ["langchain"] -> Left (LCInvalidNamespace identifier)
    | otherwise -> Right ()

-- | Whether the @lc@ marker is the number one.
isLcOne :: Maybe Loaded -> Bool
isLcOne (Just (LoadedNumber value)) = value == 1
isLcOne _ = False

-- | Whether the @type@ marker equals the expected kind.
isKind :: Text -> Maybe Loaded -> Bool
isKind expected (Just (LoadedString actual)) = actual == expected
isKind _ _ = False

-- | Read an identifier from its loaded list of text segments.
decodeIdentifier :: Loaded -> Either LoadError LCId
decodeIdentifier = \case
  LoadedArray values -> traverse decodeSegment values
  _ -> Left (LCInvalidShape "id")
  where
    decodeSegment = \case
      LoadedString segment -> Right segment
      _ -> Left (LCInvalidShape "id")

-- | The best-effort representation a @not_implemented@ object carries.
loadedRepr :: Map.Map Text Loaded -> Maybe Text
loadedRepr fields = case Map.lookup "repr" fields of
  Just (LoadedString text) -> Just text
  _ -> Nothing

-- | Whether an object is an escaped user dictionary: its only key is
-- 'lcEscapedKey'. Such an object is unwrapped as data and never revived.
isEscapedObject :: KeyMap.KeyMap Value -> Bool
isEscapedObject object =
  KeyMap.size object == 1
    && KeyMap.member (Key.fromText lcEscapedKey) object

-- | Read a JSON value as plain data, unwrapping the escaped user dictionaries
-- the writer produced.
--
-- The escape rule is applied before any object is considered for construction,
-- so the contents of an escaped dictionary are returned as data and a nested
-- @lc@ key is never treated as a constructor. An ordinary dictionary and a
-- list recurse into their values, so a nested escaped dictionary is unwrapped
-- too. This is the reader's data path: it never consults a registry and never
-- builds a serializable value.
loadData :: Value -> Loaded
loadData = plainToLoaded . unescapeValue

-- | Convert already-unescaped JSON data to 'Loaded' without constructing any
-- serializable object.
plainToLoaded :: Value -> Loaded
plainToLoaded = \case
  Null -> LoadedNull
  Bool value -> LoadedBool value
  Number value -> LoadedNumber value
  String value -> LoadedString value
  Array values -> LoadedArray (map plainToLoaded (toList values))
  Object value ->
    LoadedObject
      ( Map.fromList
          [ (Key.toText key, plainToLoaded nested)
          | (key, nested) <- KeyMap.toList value
          ]
      )
