module LangChain.Core.Messages.MergeSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A null argument is replaced
-- * List elements merge only at the same index
-- * List elements with inconsistent identifiers stay apart


import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import LangChain.Core.Messages.Merge
  ( MergeError (..)
  , mergeDicts
  , mergeLists
  , mergeObj
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Merge" $ do
    describe "mergeDicts" $ do
      it "replaces a null function_call.arguments with the right text" $ do
        let left = Map.fromList [("function_call", object ["arguments" .= Null])]
            right =
              Map.fromList [("function_call", object ["arguments" .= String "{\n"])]
            expected =
              Map.fromList [("function_call", object ["arguments" .= String "{\n"])]
        mergeDicts left [right] `shouldBe` Right expected

      it "concatenates two texts" $ do
        let left = Map.fromList [("a", String "one")]
            right = Map.fromList [("a", String "two")]
        mergeDicts left [right]
          `shouldBe` Right (Map.fromList [("a", String "onetwo")])

      it "keeps an lc_ index" $ do
        let left = Map.fromList [("index", String "lc_1")]
            right = Map.fromList [("index", String "9")]
        mergeDicts left [right] `shouldBe` Right (Map.fromList [("index", String "lc_1")])

      it "takes the right created" $ do
        let left = Map.fromList [("created", Number 1700000000)]
            right = Map.fromList [("created", Number 1700000001)]
        mergeDicts left [right]
          `shouldBe` Right (Map.fromList [("created", Number 1700000001)])

      it "fails on two different booleans" $ do
        let left = Map.fromList [("a", Bool True)]
            right = Map.fromList [("a", Bool False)]
            expected =
              Left
                ( MergeTypeError
                    "Additional kwargs key a already exists in left dict and value has \
                    \unsupported type <class 'bool'>."
                )
        mergeDicts left [right] `shouldBe` expected

    describe "mergeLists" $ do
      it "merges two text elements at index 0 into ab" $ do
        let left = [object ["index" .= Number 0, "text" .= String "a"]]
            right = [object ["index" .= Number 0, "text" .= String "b"]]
            expected = [object ["index" .= Number 0, "text" .= String "ab"]]
        mergeLists (Just left) [Just right] `shouldBe` Right (Just expected)

      it "keeps two elements with different identifiers apart" $ do
        let left =
              [object ["index" .= Number 0, "id" .= String "x", "text" .= String "a"]]
            right =
              [object ["index" .= Number 0, "id" .= String "y", "text" .= String "b"]]
            expected =
              [ object ["index" .= Number 0, "id" .= String "x", "text" .= String "a"]
              , object ["index" .= Number 0, "id" .= String "y", "text" .= String "b"]
              ]
        mergeLists (Just left) [Just right] `shouldBe` Right (Just expected)

    describe "mergeObj" $ do
      it "keeps the present value when the other is null" $ do
        mergeObj (String "a") Null `shouldBe` Right (String "a")
        mergeObj Null (String "a") `shouldBe` Right (String "a")

      it "concatenates two texts" $ do
        mergeObj (String "a") (String "b") `shouldBe` Right (String "ab")

      it "merges two objects" $ do
        let left = object ["a" .= Number 1, "b" .= String "one"]
            right = object ["a" .= Number 2, "c" .= String "two"]
            expected =
              object ["a" .= Number 3, "b" .= String "one", "c" .= String "two"]
        mergeObj left right `shouldBe` Right expected

      it "merges two lists" $ do
        let left =
              toJSON
                ([object ["index" .= Number 0, "text" .= String "a"]] :: [Value])
            right =
              toJSON
                ([object ["index" .= Number 0, "text" .= String "b"]] :: [Value])
            expected =
              toJSON
                ([object ["index" .= Number 0, "text" .= String "ab"]] :: [Value])
        mergeObj left right `shouldBe` Right expected

      it "keeps two equal numbers" $ do
        mergeObj (Number 42) (Number 42) `shouldBe` Right (Number 42)

      it "keeps two equal booleans" $ do
        mergeObj (Bool True) (Bool True) `shouldBe` Right (Bool True)

      it "refuses two values of different types" $ do
        let left = String "a"
            right = object ["a" .= (1 :: Int)]
            expected =
              Left
                (MergeValueError
                  ("<class 'str'> and <class 'dict'> are not compatible!")
                )
        mergeObj left right `shouldBe` expected
