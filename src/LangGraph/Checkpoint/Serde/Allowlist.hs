-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | Collection of the type tags reachable from a state record and from the
-- value and update types of its channels.
--
-- A state record and each channel type declare the tags they reach through
-- 'serdeTags'. 'collectSerdeTags' exposes that declaration as the collector the
-- allowlist builder consumes: the built-in containers union the tags of their
-- element types, a record or an enum adds its own tag, and a type outside the
-- serializer, such as @Any@ or a literal, contributes nothing. The collected
-- sets seed 'buildSerdeAllowlist', which adds the built-in safe tags (the
-- reserved @null@ and @bytes@ tags and the primitive value tags) and returns
-- the configuration a graph's serializer uses. A tag that is not collected is
-- not admitted, so the allowlist is exactly the declared types plus that safe
-- set.
module LangGraph.Checkpoint.Serde.Allowlist
  ( SerdeTagCollection (..)
  , collectSerdeTags
  , buildSerdeAllowlist
  ) where

import Data.Proxy (Proxy)
import Data.Set (Set)
import qualified Data.Set as Set
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeType (serdeTags)
  , TypeTag
  , defaultSerdeConfig
  , withAllowedTags
  )
-- The built-in container instances live with the default serializer; importing
-- them here lets a module that imports only the collector reach the same tags.
import LangGraph.Checkpoint.Serde.JsonPlus ()

-- | Collect the type tags reachable from a state or channel type.
--
-- The result starts from the type's own 'serdeTags' declaration. A 'Maybe', a
-- list, a sequence, a set, a map and a tuple each union the tags of their
-- element types, and a record or an enum includes its own tag. The caller
-- unions the state's set with the value and update sets of its channels to
-- build the graph's allowlist.
collectSerdeTags :: forall a. SerdeType a => Proxy a -> Set TypeTag
collectSerdeTags = serdeTags

-- | The tag sets that seed an allowlist.
--
-- A graph collects one set from its state record and one set from each
-- channel; a caller may pass those sets as a list, or pass a single set when
-- it has already unioned them.
class SerdeTagCollection a where
  -- | Union the tag sets held by a collection.
  serdeTagCollection :: a -> Set TypeTag

-- | A single collected tag set seeds the allowlist directly.
instance SerdeTagCollection (Set TypeTag) where
  serdeTagCollection = id

-- | The sets collected from a state and its channels are unioned before the
-- allowlist is built.
instance SerdeTagCollection [Set TypeTag] where
  serdeTagCollection = Set.unions

-- | Build the serializer configuration for a graph from its collected tag
-- sets.
--
-- The built-in safe tags are always accepted; the collected tags are added to
-- them, and a tag outside the collected sets stays outside the allowlist.
buildSerdeAllowlist :: SerdeTagCollection a => a -> SerdeConfig
buildSerdeAllowlist collected =
  withAllowedTags (serdeTagCollection collected) defaultSerdeConfig
