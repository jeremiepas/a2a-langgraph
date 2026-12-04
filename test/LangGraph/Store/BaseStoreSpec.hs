module LangGraph.Store.BaseStoreSpec (spec) where

import LangGraph.Store.Base
  ( Namespace (..)
  , StoreError (..)
  , validateLabels
  , validatePutTarget
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  )

-- | The tests of the namespace rules of the store interface.
spec :: Spec
spec = do
  describe "LangGraph.Store.Base.validateLabels" $ do
    it "rejects a label containing a period" $ do
      shouldBeNamespaceError (validateLabels (Namespace ["foo.bar"]))
      shouldBeNamespaceError (validateLabels (Namespace ["foo", "bar.baz"]))

    it "rejects a label containing a NUL character" $ do
      shouldBeNamespaceError (validateLabels (Namespace ["foo\0bar"]))

    it "rejects an empty label" $ do
      shouldBeNamespaceError (validateLabels (Namespace [""]))
      shouldBeNamespaceError (validateLabels (Namespace ["foo", "", "bar"]))

    it "accepts valid labels, including langgraph and the wildcard" $ do
      validateLabels (Namespace ["users", "123"]) `shouldBe` Right ()
      validateLabels (Namespace ["foo", "langgraph", "foo"]) `shouldBe` Right ()
      validateLabels (Namespace ["langgraph", "foo"]) `shouldBe` Right ()
      validateLabels (Namespace ["users", "*"]) `shouldBe` Right ()

    it "accepts the empty namespace as a read prefix" $ do
      validateLabels (Namespace []) `shouldBe` Right ()

  describe "LangGraph.Store.Base.validatePutTarget" $ do
    it "rejects the empty namespace" $ do
      shouldBeNamespaceError (validatePutTarget (Namespace []))

    it "rejects a namespace whose first label is langgraph" $ do
      shouldBeNamespaceError (validatePutTarget (Namespace ["langgraph"]))
      shouldBeNamespaceError (validatePutTarget (Namespace ["langgraph", "foo"]))

    it "rejects invalid labels like a read does" $ do
      shouldBeNamespaceError (validatePutTarget (Namespace ["foo.bar"]))
      shouldBeNamespaceError (validatePutTarget (Namespace ["foo\0bar"]))
      shouldBeNamespaceError (validatePutTarget (Namespace [""]))

    it "accepts langgraph in a later label" $ do
      validatePutTarget (Namespace ["foo", "langgraph", "foo"]) `shouldBe` Right ()
      validatePutTarget (Namespace ["users", "123"]) `shouldBe` Right ()

-- | Assert that a validation result is a namespace error.
shouldBeNamespaceError :: Either StoreError a -> IO ()
shouldBeNamespaceError result =
  case result of
    Left StoreNamespaceError {} -> pure ()
    Left other ->
      expectationFailure ("expected a namespace error, got " <> show other)
    Right _ ->
      expectationFailure "expected a namespace error, got a successful validation"
