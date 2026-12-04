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
-- serializer, such as @Any@ or a literal, contributes nothing.
module LangGraph.Checkpoint.Serde.Allowlist
  ( collectSerdeTags
  ) where

import Data.Proxy (Proxy)
import Data.Set (Set)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (serdeTags)
  , TypeTag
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
