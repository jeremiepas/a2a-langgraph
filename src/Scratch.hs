{-# LANGUAGE GADTs #-}

module Scratch where

-- | Temporary experiment: does the GADTs extension take effect in this build?
--
-- The standard HList GADT; if the extension is on, this compiles, otherwise
-- 'b' is not in scope.
data HList a = Nil | Cons a (HList b)
