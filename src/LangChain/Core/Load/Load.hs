-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeApplications #-}
-- | The allowlisted reader of the LangChain serialization format.
--
-- A registry is the allowed list: only a type registered by the caller can be
-- built, and the reader never imports a name from the payload. The reader
-- revives the children of a constructor before it runs the type decoder, keeps
-- plain dictionaries as plain nodes, resolves secrets only from the policy and
-- bounds the nesting depth.
module LangChain.Core.Load.Load
  ( Registry
  , RegistryEntry (..)
  , emptyRegistry
  , registryFromTypes
  , withType
  , LoadPolicy (..)
  , defaultPolicy
  , withSecrets
  , withMaxDepth
  , withIgnoreUnserializableFields
  , withValidator
  , defaultInitValidator
  , messagesRegistry
  , coreRegistry
  , messagesPolicy
  , corePolicy
  , load
  , loads
  , loadAs
  , loadsAs
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import LangChain.Core.Load.Serializable
  ( LCId
  , LCSerializable (..)
  , LoadError (..)
  , Loaded (..)
  , fromLoaded
  , valueToLoaded
  )
import LangChain.Core.Messages.AI (AIMessage, AIMessageChunk)
import LangChain.Core.Messages.Base (BaseMessage)
import LangChain.Core.Messages.Chat (ChatMessage, ChatMessageChunk)
import LangChain.Core.Messages.Function (FunctionMessage, FunctionMessageChunk)
import LangChain.Core.Messages.Human (HumanMessage, HumanMessageChunk)
import LangChain.Core.Messages.Modifier (RemoveMessage)
import LangChain.Core.Messages.System (SystemMessage, SystemMessageChunk)
import LangChain.Core.Messages.Tool (ToolMessage, ToolMessageChunk)

-- | The allowed list of the reader.
--
-- The identifiers are the current and legacy keys the registry admits, and
-- every identifier maps to the decoder that builds its type from the revived
-- arguments.
data Registry = Registry
  { registryIds :: !(Set LCId)
  , registryDecoders :: !(Map LCId (Map Text Loaded -> Either LoadError Loaded))
  }

-- | One type offered to the registry.
data RegistryEntry where
  RegistryEntry :: LCSerializable a => Proxy a -> RegistryEntry

-- | The registry that admits no type.
emptyRegistry :: Registry
emptyRegistry = Registry Set.empty Map.empty

-- | Build a registry from the given types.
registryFromTypes :: [RegistryEntry] -> Registry
registryFromTypes = foldr addType emptyRegistry

-- | Add one type to a registry.
withType :: forall a. LCSerializable a => Proxy a -> Registry -> Registry
withType proxy = addEntry (RegistryEntry proxy)

-- | Add one registry entry to a registry.
addEntry :: RegistryEntry -> Registry -> Registry
addEntry entry registry = case entry of
  RegistryEntry proxy ->
    let identifier = lcId proxy
     in Registry
          (Set.insert identifier (registryIds registry))
          (Map.insert identifier (decodeWith proxy) (registryDecoders registry))

-- | Add one type to a registry.
addType :: RegistryEntry -> Registry -> Registry
addType = addEntry

-- | The decoder of a registered type.
decodeWith :: forall a. LCSerializable a => Proxy a -> Map Text Loaded -> Either LoadError Loaded
decodeWith _ = fmap LoadedSerializable . lcFromKwargs @a

-- | The policy of the reader.
data LoadPolicy = LoadPolicy
  { loadRegistry :: !Registry
  -- ^ The allowed list of types.
  , loadNamespaces :: !(Set Text)
  -- ^ The top-level namespaces the reader accepts.
  , loadSecrets :: !(Map Text Text)
  -- ^ The secret values available to the payload.
  , loadMaxDepth :: !Int
  -- ^ The greatest nesting depth the reader accepts.
  , loadIgnoreUnserializableFields :: !Bool
  -- ^ Whether a @not_implemented@ marker becomes null.
  , loadInitValidator :: LCId -> Map Text Loaded -> Either LoadError ()
  -- ^ The validator that runs before a type is built.
  }

-- | The default policy for a registry.
defaultPolicy :: Registry -> LoadPolicy
defaultPolicy registry =
  LoadPolicy
    { loadRegistry = registry
    , loadNamespaces = Set.fromList ["langchain_core", "langchain"]
    , loadSecrets = Map.empty
    , loadMaxDepth = 200
    , loadIgnoreUnserializableFields = False
    , loadInitValidator = defaultInitValidator
    }

-- | Replace the secret values of a policy.
withSecrets :: Map Text Text -> LoadPolicy -> LoadPolicy
withSecrets secrets policy = policy {loadSecrets = secrets}

-- | Replace the depth limit of a policy.
withMaxDepth :: Int -> LoadPolicy -> LoadPolicy
withMaxDepth depth policy = policy {loadMaxDepth = depth}

-- | Replace the not-implemented behaviour of a policy.
withIgnoreUnserializableFields :: Bool -> LoadPolicy -> LoadPolicy
withIgnoreUnserializableFields ignore policy =
  policy {loadIgnoreUnserializableFields = ignore}

-- | Replace the pre-construction validator of a policy.
withValidator ::
  (LCId -> Map Text Loaded -> Either LoadError ()) ->
  LoadPolicy ->
  LoadPolicy
withValidator validator policy = policy {loadInitValidator = validator}

-- | Refuse a Jinja2 template before the type is built.
defaultInitValidator :: LCId -> Map Text Loaded -> Either LoadError ()
defaultInitValidator identifier fields =
  case Map.lookup "template_format" fields of
    Just (LoadedString "jinja2") ->
      Left
        ( LCValidationFailed
            identifier
            "template_format jinja2 is not allowed"
        )
    _ -> Right ()

-- | The nine modern message types the Python message registry admits.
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

-- | The registry that admits every ported message type.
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
    ]

-- | The default policy over the message registry.
messagesPolicy :: LoadPolicy
messagesPolicy = defaultPolicy messagesRegistry

-- | The default policy over the core registry.
corePolicy :: LoadPolicy
corePolicy = defaultPolicy coreRegistry

-- | Read a JSON value into a revived tree.
load :: LoadPolicy -> Value -> Either LoadError Loaded
load policy = go policy 0

-- | The recursive read walk.
go :: LoadPolicy -> Int -> Value -> Either LoadError Loaded
go policy depth value = case value of
  Object objectValue
    | Just escaped <- escapedContents objectValue -> do
        checkDepth policy depth
        Right (valueToLoaded escaped)
    | otherwise -> loadObject policy depth objectValue
  Array values -> do
    checkDepth policy depth
    LoadedArray . toList <$> traverse (go policy (depth + 1)) values
  Null -> Right LoadedNull
  Bool boolValue -> Right (LoadedBool boolValue)
  Number numberValue -> Right (LoadedNumber numberValue)
  String textValue -> Right (LoadedString textValue)

-- | The contents of an escaped dictionary, when the value is one.
escapedContents :: KeyMap.KeyMap Value -> Maybe Value
escapedContents objectValue
  | KeyMap.size objectValue == 1 = KeyMap.lookup "__lc_escaped__" objectValue
  | otherwise = Nothing

-- | The kind of serialized object a dictionary carries.
data ObjectKind
  = KindConstructor
  | KindSecret
  | KindNotImplemented

-- | Read the kind of a serialized dictionary, if it is one.
objectKind :: KeyMap.KeyMap Value -> Maybe ObjectKind
objectKind objectValue =
  case KeyMap.lookup "type" objectValue of
    Just (String "constructor") | KeyMap.member "lc" objectValue -> Just KindConstructor
    Just (String "secret") | KeyMap.member "lc" objectValue -> Just KindSecret
    Just (String "not_implemented") | KeyMap.member "lc" objectValue -> Just KindNotImplemented
    _ -> Nothing

-- | Read a plain dictionary or dispatch on its serialized kind.
loadObject :: LoadPolicy -> Int -> KeyMap.KeyMap Value -> Either LoadError Loaded
loadObject policy depth objectValue = do
  checkDepth policy depth
  case objectKind objectValue of
    Just KindSecret -> loadSecret policy objectValue
    Just KindNotImplemented -> loadNotImplemented policy objectValue
    Just KindConstructor -> loadConstructor policy depth objectValue
    Nothing ->
      LoadedObject
        <$> traverse
          (go policy (depth + 1))
          ( Map.fromList
              [(Key.toText key, child) | (key, child) <- KeyMap.toList objectValue]
          )

-- | Resolve a secret marker from the policy map.
loadSecret :: LoadPolicy -> KeyMap.KeyMap Value -> Either LoadError Loaded
loadSecret policy objectValue = do
  identifier <- readIdentifier objectValue
  case identifier of
    [key] ->
      Right
        ( maybe
            LoadedNull
            LoadedString
            (Map.lookup key (loadSecrets policy))
        )
    _ -> Right LoadedNull

-- | Refuse or ignore a not-implemented marker.
loadNotImplemented :: LoadPolicy -> KeyMap.KeyMap Value -> Either LoadError Loaded
loadNotImplemented policy objectValue = do
  identifier <- readIdentifier objectValue
  let reprText = case KeyMap.lookup "repr" objectValue of
        Just (String text) -> Just text
        _ -> Nothing
  if loadIgnoreUnserializableFields policy
    then Right LoadedNull
    else Left (LCNotImplemented identifier reprText)

-- | Revive a constructor and let the registry build its type.
loadConstructor :: LoadPolicy -> Int -> KeyMap.KeyMap Value -> Either LoadError Loaded
loadConstructor policy depth objectValue = do
  identifier <- readIdentifier objectValue
  checkNamespace policy identifier
  if identifier `Set.notMember` registryIds (loadRegistry policy)
    then Left (LCIdentifierNotAllowed identifier)
    else Right ()
  kwargs <- readKwargs objectValue
  loadedFields <- traverse (go policy (depth + 1)) kwargs
  loadInitValidator policy identifier loadedFields
  case Map.lookup identifier (registryDecoders (loadRegistry policy)) of
    Just decoder -> decoder loadedFields
    Nothing -> Left (LCIdentifierNotAllowed identifier)

-- | Read the identifier of a serialized object.
readIdentifier :: KeyMap.KeyMap Value -> Either LoadError LCId
readIdentifier objectValue =
  case KeyMap.lookup "id" objectValue of
    Just (Array values) -> traverse readSegment (toList values)
    _ -> Left (LCInvalidShape "the serialized id is not an array of texts")
  where
    readSegment (String segment) = Right segment
    readSegment _ =
      Left (LCInvalidShape "the serialized id is not an array of texts")

-- | Read the constructor arguments of a serialized object.
readKwargs :: KeyMap.KeyMap Value -> Either LoadError (Map Text Value)
readKwargs objectValue =
  case KeyMap.lookup "kwargs" objectValue of
    Nothing -> Right Map.empty
    Just (Object kwargs) ->
      Right
        ( Map.fromList
            [(Key.toText key, child) | (key, child) <- KeyMap.toList kwargs]
        )
    Just _ -> Left (LCInvalidShape "the serialized kwargs is not an object")

-- | Check the top-level namespace of an identifier.
checkNamespace :: LoadPolicy -> LCId -> Either LoadError ()
checkNamespace policy identifier = case identifier of
  [] -> Left (LCInvalidShape "the serialized id is empty")
  first : _
    | first `Set.notMember` loadNamespaces policy ->
        Left (LCInvalidNamespace identifier)
    | identifier == ["langchain"] -> Left (LCInvalidNamespace identifier)
    | otherwise -> Right ()

-- | Refuse a value deeper than the policy limit.
checkDepth :: LoadPolicy -> Int -> Either LoadError ()
checkDepth policy depth
  | depth > loadMaxDepth policy = Left (LCTooDeep (loadMaxDepth policy))
  | otherwise = Right ()

-- | Read JSON text into a revived tree.
loads :: LoadPolicy -> Text -> Either LoadError Loaded
loads policy text =
  case eitherDecodeStrict' (encodeUtf8 text) of
    Left err -> Left (LCJsonError (Text.pack err))
    Right value -> load policy value

-- | Read a JSON value as the expected serializable type.
loadAs ::
  forall a. LCSerializable a => LoadPolicy -> Value -> Either LoadError a
loadAs policy value = load policy value >>= fromLoaded

-- | Read JSON text as the expected serializable type.
loadsAs ::
  forall a. LCSerializable a => LoadPolicy -> Text -> Either LoadError a
loadsAs policy text = loads policy text >>= fromLoaded
