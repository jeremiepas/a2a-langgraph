{-# LANGUAGE GADTs #-}

module Scratch2 where

-- | Temporary experiment: the SomeField GADT patterns.

-- | The channel record of one field (minimal, for the experiment only).
data FieldB c s u = FieldB c s u

-- | Candidate B: the SomeField pattern without a where clause; the fresh
--   type variable 'c' does not appear in the result type.
data SomeFieldB s u = SomeFieldB (FieldB c s u)

data FieldC c s u = FieldC c s u

-- | Candidate C: the same pattern with an explicit where clause.
data SomeFieldC s u = SomeFieldC (FieldC c s u) where
  SomeFieldC :: FieldC c s u -> SomeFieldC s u
