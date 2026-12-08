module LangChain.Core.Messages.MergeSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import LangChain.Core.Messages.Merge (MergeError (..), mergeDicts)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Merge" $
    describe "mergeDicts" $ do
      it "replaces a null function_call.arguments with the right text" $ do
        let left = Map.fromList [("function_call", object ["arguments" .= Null])]
            right = Map.fromList [("function_call", object ["arguments" .= String "{\n"])]
            expected = Map.fromList [("function_call", object ["arguments" .= String "{\n"])]
        mergeDicts left [right] `shouldBe` Right expected

      it "concatenates two texts" $ do
        let left = Map.fromList [("a", String "one")]
            right = Map.fromList [("a", String "two")]
        mergeDicts left [right] `shouldBe` Right (Map.fromList [("a", String "onetwo")])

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
