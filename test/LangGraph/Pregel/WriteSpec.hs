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
            [ WriteSingle (writeEntry "output" WritePassthrough)
            , WriteSingle (writeEntry "fixed" (WriteFixed (int 5)))
            , WriteSingle ((writeEntry "output_plus_one" WritePassthrough) {writeMapper = Just inc})
            ]
    Map.fromList (assembleWrites spec' (int 3))
      `shouldBe` Map.fromList [("output", int 3), ("fixed", int 5), ("output_plus_one", int 4)]

  it "a skipped entry writes nothing" $ do
    let spec' =
          WriteSpec
            [ WriteSingle ((writeEntry "gone" WritePassthrough) {writeMapper = Just (const Nothing)})
            , WriteSingle (writeEntry "kept" WritePassthrough)
            ]
    assembleWrites spec' (int 1) `shouldBe` [("kept", int 1)]

  it "a spread mapper turns 2 into two writes assembled in order" $ do
    let spread v = case v of
          Aeson.Number n -> Just [("a", Aeson.Number n), ("b", Aeson.Number (n + 1))]
          _ -> Nothing
        spec' = WriteSpec [WriteSpread (spreadEntry spread)]
    assembleWrites spec' (int 2) `shouldBe` [("a", int 2), ("b", int 3)]

  it "a spread entry that returns nothing writes nothing" $
    assembleWrites (WriteSpec [WriteSpread (spreadEntry (const Nothing))]) (int 2) `shouldBe` []

  it "a spread entry keeps its place among single entries" $ do
    let spread v = Just [("s1", v), ("s2", v)]
        spec' =
          WriteSpec
            [ WriteSingle (writeEntry "first" WritePassthrough)
            , WriteSpread (spreadEntry spread)
            , WriteSingle (writeEntry "last" WritePassthrough)
            ]
    map fst (assembleWrites spec' (int 1)) `shouldBe` ["first", "s1", "s2", "last"]

  it "the static declaration lists the channels known before running" $ do
    let spread = (spreadEntry (const Nothing)) {spreadStatic = Just ["a", "b"]}
        spec' =
          WriteSpec
            [ WriteSingle (writeEntry "out" WritePassthrough)
            , WriteSpread spread
            , WriteSpread (spreadEntry (const Nothing))
            ]
    declaredChannels spec' `shouldBe` ["out", "a", "b"]

  it "skip_none drops a null value only" $ do
    let spec' = WriteSpec [WriteSingle ((writeEntry "out" WritePassthrough) {writeSkipNone = True})]
    assembleWrites spec' Aeson.Null `shouldBe` []
    assembleWrites spec' (int 0) `shouldBe` [("out", int 0)]

  it "an empty spec writes nothing" $
    assembleWrites (WriteSpec []) (int 1) `shouldBe` []
