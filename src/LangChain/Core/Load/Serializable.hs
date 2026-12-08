-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The serializable declaration the output types implement.
--
-- This is the small part of @LangChain.Core.Load.Serializable@ that the output
-- types need: the class, its identifier and the namespace helper. The full
-- envelope writer and reader are ported by
-- @a2a-langgraph-core-serialization@; this module keeps the output types
-- compilable until that change is merged and matches the names that change
-- exposes.
module LangChain.Core.Load.Serializable
  ( LCId
  , LCSerializable (..)
  , lcNamespace
  ) where

import Data.Proxy (Proxy)
import Data.Text (Text)
import Data.Typeable (Typeable)

-- | The identifier of a serializable type, one text per namespace segment.
type LCId = [Text]

-- | A type that declares how it appears in the LangChain JSON envelope.
--
-- A type only has to give its identifier; serializability defaults to 'False',
-- so a type opts in by overriding 'lcIsSerializable', following the Python
-- @is_lc_serializable@ that @Generation@ overrides with @True@. The full class
-- of the serialization change adds the field list and the decoder.
class Typeable a => LCSerializable a where
  -- | The identifier of the type.
  lcId :: Proxy a -> LCId
  -- | Whether the type is written as a constructor.
  lcIsSerializable :: Proxy a -> Bool
  lcIsSerializable _ = False

-- | The namespace of a serializable type, its identifier without the type name.
lcNamespace :: LCSerializable a => Proxy a -> [Text]
lcNamespace proxy = init (lcId proxy)
