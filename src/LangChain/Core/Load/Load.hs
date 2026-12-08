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
  , loadData
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import LangChain.Core.Load.Serializable
  ( LCId
  , LCSerializable (..)
  , LoadError (..)
  , Loaded (..)
  )
import LangChain.Core.Load.Validation (unescapeValue)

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
-- The ported message types are added once their declarations exist; the set is
-- kept as a named registry so a caller selects the same @messages@ mode as the
-- Python reader.
messagesRegistry :: Registry
messagesRegistry = emptyRegistry

-- | The named set of the ported core types.
--
-- The generation, agent and runnable types are added once their declarations
-- exist; the set is kept as a named registry so a caller selects the same
-- @core@ mode as the Python reader.
coreRegistry :: Registry
coreRegistry = emptyRegistry

-- | The identifier of a registry entry, read from its declaration.
registryEntryId :: RegistryEntry -> LCId
registryEntryId (RegistryEntry proxy) = lcId proxy

-- | The decoder of a registry entry, lifted into a 'Loaded' value.
registryEntryDecoder :: RegistryEntry -> Map.Map Text Loaded -> Either LoadError Loaded
registryEntryDecoder (RegistryEntry (_ :: Proxy a)) kwargs =
  LoadedSerializable <$> (lcFromKwargs kwargs :: Either LoadError a)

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
