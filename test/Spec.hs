module Main (main) where

import Test.Hspec (describe, hspec, it, pendingWith)

main :: IO ()
main = hspec $
  describe "a2a-langgraph" $
    it "has a test suite" $
      pendingWith "replace this placeholder with the tests of the library"
