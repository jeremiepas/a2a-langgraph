-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The values stored by the conformance checks.
module LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue (..)
  ) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | A value type that the conformance checks can build samples of.
--
-- A check stores text, integers, lists and records in the same channel, as the
-- Python suite does with arbitrary values. A saver is typed over one value, so
-- the suite asks the caller how to build each kind of sample for that type.
class (Eq v, Show v) => ConformanceValue v where
  -- | Build a sample value from text.
  valueText :: Text -> v

  -- | Build a sample value from an integer.
  valueInt :: Int -> v

  -- | Build a sample value from a list of integers.
  valueList :: [Int] -> v

  -- | Build a sample value from a record of text keys and integer values.
  valueRecord :: [(Text, Int)] -> v

-- | Text is its own text sample; the other samples use their textual
-- representation.
instance ConformanceValue Text where
  valueText = id
  valueInt = Text.pack . show
  valueList = Text.pack . show
  valueRecord = Text.pack . show

-- | An integer is its own integer sample; the other samples use distinct
-- encodings so the four constructors are not confused by a check.
instance ConformanceValue Int where
  valueText text = negate (Text.length text + 1)
  valueInt = id
  valueList values = 1000 + sum values + length values
  valueRecord fields = 2000 + sum (map snd fields) + length fields
