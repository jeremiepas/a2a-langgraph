module LangGraph.Pregel.WriteSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map qualified as Map
import LangGraph.Pregel.Write
import Test.Hspec (Spec, describe, it, shouldBe)

int :: Int -> Aeson.Value
int = Aeson.toJSON

inc :: WriteMapper
inc (Aeson.Number n) = Just (Aeson.Number (n + 1))
inc v = Just v

spec :: Spec
spec = describe "LangGraph.Pregel.Write" $ do
  it "fixed values and mapped values are written together" $ do
    let spec' =
          WriteSpec
            [ writeEntry "output" WritePassthrough
            , writeEntry "fixed" (WriteFixed (int 5))
            , (writeEntry "output_plus_one" WritePassthrough) {writeMapper = Just inc}
            ]
    Map.fromList (assembleWrites spec' (int 3))
      `shouldBe` Map.fromList [("output", int 3), ("fixed", int 5), ("output_plus_one", int 4)]

  it "a skipped entry writes nothing" $ do
    let spec' =
          WriteSpec
            [ (writeEntry "gone" WritePassthrough) {writeMapper = Just (const Nothing)}
            , writeEntry "kept" WritePassthrough
            ]
    assembleWrites spec' (int 1) `shouldBe` [("kept", int 1)]

  it "skip_none drops a null value only" $ do
    let spec' = WriteSpec [(writeEntry "out" WritePassthrough) {writeSkipNone = True}]
    assembleWrites spec' Aeson.Null `shouldBe` []
    assembleWrites spec' (int 0) `shouldBe` [("out", int 0)]

  it "an empty spec writes nothing" $
    assembleWrites (WriteSpec []) (int 1) `shouldBe` []
