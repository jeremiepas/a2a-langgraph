-- | The tests of the LangChain JSON serialization layer, one group per
-- requirement of the specification.
module LangChain.Core.LoadSpec (spec) where

import Data.Aeson (Value (..))
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import LangChain.Core.Load.Serializable
  ( LCFields (..)
  , LCSerializable (..)
  , LCValue (..)
  , Serialized (..)
  , lcNamespace
  , toSerialized
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | A type that leaves the default serialization opt-out in place.
data OptOut = OptOut

instance LCSerializable OptOut where
  lcId _ = ["tests", "load", "OptOut"]

-- | A type that opts into serialization and declares an explicit identifier.
data Explicit = Explicit

instance LCSerializable Explicit where
  lcId _ = ["tests", "load", "Explicit"]
  lcIsSerializable _ = True
  lcToKwargs _ =
    LCFields
      ( Map.fromList
          [ ("bar", LCPlain (Number 1))
          , ("baz", LCPlain (String "hello"))
          ]
      )

-- | The tests of the serializable declaration, the writer, the escaping rules,
-- the allowlisted reader, the mapping tables and the validation rules.
spec :: Spec
spec = describe "LangChain.Core.Load" $ do
  describe "JSON form of a serializable object" $ do
    it "keeps the explicit identifier of a serializable type unchanged" $
      case toSerialized Explicit of
        SerializedConstructor ident _ -> do
          ident `shouldBe` ["tests", "load", "Explicit"]
          lcNamespace (Proxy :: Proxy Explicit) `shouldBe` ["tests", "load"]
        _ -> expectationFailure "expected the constructor form"
  describe "Which fields are written" $ pure ()
  describe "Secret values are written as secret markers" $ pure ()
  describe "A value that does not opt in is written as not implemented" $ do
    it "writes a null repr when the type gives none and keeps the identifier when only lcId is implemented" $
      case toSerialized OptOut of
        SerializedNotImplemented ident repr -> do
          ident `shouldBe` ["tests", "load", "OptOut"]
          repr `shouldBe` Nothing
        _ -> expectationFailure "expected the not_implemented form"
  describe "User dictionaries that look like the object format are escaped" $ pure ()
  describe "Only declared identifiers are built" $ pure ()
  describe "Old identifiers are translated to current ones" $ pure ()
  describe "Secrets on read come only from the caller" $ pure ()
  describe "A not implemented object fails unless ignored" $ pure ()
  describe "Nesting is limited to 200 levels" $ pure ()
  describe "Constructor arguments are validated before construction" $ pure ()
  describe "A Haskell type declares how it is written and read" $ pure ()
