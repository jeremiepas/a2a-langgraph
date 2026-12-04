-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | The default serializer: built-in value tags, per-type encoders and the
-- allowlist hook of the MessagePack wire format.
--
-- This module supplies the CBOR encoders and decoders for the built-in
-- container types. A list, a map and a tuple each carry their own stable tag
-- and encode their elements as CBOR terms, so a map key can itself be a tuple.
module LangGraph.Checkpoint.Serde.JsonPlus () where

import Codec.CBOR.Decoding (decodeListLen, decodeListLenOf, decodeMapLen)
import Codec.CBOR.Encoding (encodeListLen, encodeMapLen)
import Control.Monad (replicateM)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (..)
  , TypeTag (..)
  )

-- | The stable serializer tag of a list.
listTag :: TypeTag
listTag = TypeTag "list"

-- | The stable serializer tag of a map.
mapTag :: TypeTag
mapTag = TypeTag "map"

-- | The stable serializer tag of a tuple.
tupleTag :: TypeTag
tupleTag = TypeTag "tuple"

-- | A list payload, encoded as a CBOR array of its elements.
instance SerdeType a => SerdeType [a] where
  serdeTag _ = listTag
  serdeTags _ = Set.insert listTag (serdeTags (Proxy @a))
  serdePut values =
    encodeListLen (fromIntegral (length values))
      <> foldMap serdePut values
  serdeGet = do
    count <- decodeListLen
    replicateM count serdeGet

-- | A map payload, encoded as a CBOR map from each key's term to its value's
-- term.
instance (Ord k, SerdeType k, SerdeType v) => SerdeType (Map k v) where
  serdeTag _ = mapTag
  serdeTags _ =
    Set.insert mapTag (Set.union (serdeTags (Proxy @k)) (serdeTags (Proxy @v)))
  serdePut values =
    encodeMapLen (fromIntegral (Map.size values))
      <> foldMap (\(key, value) -> serdePut key <> serdePut value) (Map.toList values)
  serdeGet = do
    count <- decodeMapLen
    pairs <- replicateM count ((,) <$> serdeGet <*> serdeGet)
    pure (Map.fromList pairs)

-- | A pair payload, encoded as a CBOR array of two elements.
instance (SerdeType a, SerdeType b) => SerdeType (a, b) where
  serdeTag _ = tupleTag
  serdeTags _ =
    Set.insert tupleTag (Set.union (serdeTags (Proxy @a)) (serdeTags (Proxy @b)))
  serdePut (first, second) =
    encodeListLen 2 <> serdePut first <> serdePut second
  serdeGet = do
    decodeListLenOf 2
    (,) <$> serdeGet <*> serdeGet

-- | A triple payload, encoded as a CBOR array of three elements.
instance (SerdeType a, SerdeType b, SerdeType c) => SerdeType (a, b, c) where
  serdeTag _ = tupleTag
  serdeTags _ =
    Set.insert
      tupleTag
      ( Set.unions
          [ serdeTags (Proxy @a)
          , serdeTags (Proxy @b)
          , serdeTags (Proxy @c)
          ]
      )
  serdePut (first, second, third) =
    encodeListLen 3 <> serdePut first <> serdePut second <> serdePut third
  serdeGet = do
    decodeListLenOf 3
    (,,) <$> serdeGet <*> serdeGet <*> serdeGet
