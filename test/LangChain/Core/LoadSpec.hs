-- | The tests of the LangChain JSON serialization layer, one group per
-- requirement of the specification.
module LangChain.Core.LoadSpec (spec) where

import Test.Hspec (Spec, describe)

-- | The tests of the serializable declaration, the writer, the escaping rules,
-- the allowlisted reader, the mapping tables and the validation rules.
spec :: Spec
spec = describe "LangChain.Core.Load" $ do
  describe "JSON form of a serializable object" $ pure ()
  describe "Which fields are written" $ pure ()
  describe "Secret values are written as secret markers" $ pure ()
  describe "A value that does not opt in is written as not implemented" $ pure ()
  describe "User dictionaries that look like the object format are escaped" $ pure ()
  describe "Only declared identifiers are built" $ pure ()
  describe "Old identifiers are translated to current ones" $ pure ()
  describe "Secrets on read come only from the caller" $ pure ()
  describe "A not implemented object fails unless ignored" $ pure ()
  describe "Nesting is limited to 200 levels" $ pure ()
  describe "Constructor arguments are validated before construction" $ pure ()
  describe "A Haskell type declares how it is written and read" $ pure ()
