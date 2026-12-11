module LangChain.Core.Messages.Content.RegistrySpec (spec) where

import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

import qualified Data.Text as Text

import LangChain.Core.Messages.Content.Anthropic (anthropicTranslator)
import LangChain.Core.Messages.Content.Registry
    ( defaultRegistry
    , lookupTranslator
    , registerTranslator
    , registryProviders
    )

spec :: Spec
spec = describe "LangChain.Core.Messages.Content.Registry" $ do
  describe "registerTranslator" $ do
    it "registers the caller's provider for lookups" $ do
      let registry = registerTranslator "acme" anthropicTranslator defaultRegistry
      case lookupTranslator "acme" registry of
        Nothing -> expectationFailure "acme should be registered"
        Just _ -> return ()
    it "keeps the built-in provider lookups" $ do
      let registry = registerTranslator "acme" anthropicTranslator defaultRegistry
      case lookupTranslator "openai" registry of
        Nothing -> expectationFailure "openai should still be registered"
        Just _ -> return ()
    it "leaves the original registry value unchanged" $ do
      case lookupTranslator "acme" defaultRegistry of
        Just _ -> expectationFailure "acme should not be in the built-in registry"
        Nothing -> return ()
      case lookupTranslator "openai" defaultRegistry of
        Nothing -> expectationFailure "openai should be in the built-in registry"
        Just _ -> return ()
    it "lists the caller's provider alongside the built-in ones" $ do
      let registry = registerTranslator "acme" anthropicTranslator defaultRegistry
          names = registryProviders registry
      length names `shouldBe` 8
      let joined = Text.intercalate ":" names <> ":"
      joined `shouldSatisfy` (Text.isInfixOf "acme:")
