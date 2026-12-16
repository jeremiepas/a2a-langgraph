module LangGraph.Cache.CacheKeySpec (spec) where

import Data.Aeson ((.=), object, toJSON)
import qualified Data.Aeson as Aeson
import LangGraph.Cache.Key (freezeValue)
import LangGraph.Types (Value)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | An object wrapped in n single-key objects, so the innermost object sits at
-- nesting level n + 1.
wrapped :: Int -> Value
wrapped 0 = object ["b" .= (2 :: Int), "a" .= (1 :: Int)]
wrapped n = object ["l" .= wrapped (n - 1)]

-- | The frozen form of 'wrapped' n when the walk reaches the innermost object.
frozenWrapped :: Int -> Value
frozenWrapped 0 = toJSON [toJSON ["a", toJSON (1 :: Int)], toJSON ["b", toJSON (2 :: Int)]]
frozenWrapped n = toJSON [toJSON ["l", frozenWrapped (n - 1)]]

spec :: Spec
spec = describe "LangGraph.Cache.Key" $ do
  describe "freezeValue" $ do
    it "freezes two objects whose keys are inserted in a different order to the same value" $ do
      let first = object ["a" .= (1 :: Int), "b" .= (2 :: Int)]
          second = object ["b" .= (2 :: Int), "a" .= (1 :: Int)]
      freezeValue first `shouldBe` freezeValue second
      freezeValue first `shouldBe` frozenWrapped 0

    it "keeps the order of arrays" $ do
      let first = object ["x" .= [1, 2 :: Int]]
          second = object ["x" .= [2, 1 :: Int]]
      freezeValue first `shouldBe` toJSON [toJSON ["x", toJSON [1, 2 :: Int]]]
      (freezeValue first == freezeValue second) `shouldBe` False

    it "walks nine wrappers deep and freezes the object at level ten" $
      freezeValue (wrapped 9) `shouldBe` frozenWrapped 9

    it "stops after a nesting depth of ten and keeps a value nested eleven levels deep as it is" $ do
      let frozen = freezeValue (wrapped 10)
          innermost = object ["b" .= (2 :: Int), "a" .= (1 :: Int)]
          unwrap :: Int -> Value -> Value
          unwrap 0 v = v
          unwrap n v = case v of
            Aeson.Array items | [Aeson.Array pair] <- foldr (:) [] items, [_, inner] <- foldr (:) [] pair -> unwrap (n - 1) inner
            _ -> v
      unwrap 10 frozen `shouldBe` innermost
