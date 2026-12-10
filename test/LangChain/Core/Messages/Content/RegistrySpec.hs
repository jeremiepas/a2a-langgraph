module LangChain.Core.Messages.Content.RegistrySpec (spec) where

import Data.Aeson (Value (Null))
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import LangChain.Core.Messages.Content.Registry
  ( defaultRegistry
  , lookupTranslator
  , registerTranslator
  , registryProviders
  )
import LangChain.Core.Messages.Content.Translate (MessageView (..), Translator (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

providers :: [Text]
providers =
  [ "openai"
  , "anthropic"
  , "bedrock"
  , "bedrock_converse"
  , "google_genai"
  , "google_vertexai"
  , "groq"
  ]

-- | A view with no content, to tell translators apart by their answer.
emptyView :: MessageView
emptyView =
  MessageView
    { viewContent = Null
    , viewToolCalls = []
    , viewToolCallChunks = []
    , viewInvalidToolCalls = []
    , viewAdditionalKwargs = mempty
    , viewResponseMetadata = mempty
    , viewChunkPosition = Nothing
    , viewIsChunk = False
    }

-- | A caller translator that declines every message and chunk.
acme :: Translator
acme = Translator (const Nothing) (const (Just []))

spec :: Spec
spec = describe "Translator registry" $ do
  it "answers both translations for the seven providers and omits langchain_v0" $ do
    mapM_
      (\name -> isJust (lookupTranslator name defaultRegistry) `shouldBe` True)
      providers
    registryProviders defaultRegistry `shouldSatisfy` (\names -> all (`elem` names) providers)
    length (registryProviders defaultRegistry) `shouldBe` 7
    isNothing (lookupTranslator "langchain_v0" defaultRegistry) `shouldBe` True

  it "returns Nothing for acme" $
    isNothing (lookupTranslator "acme" defaultRegistry) `shouldBe` True

  it "adds acme without changing the built-in map" $ do
    let registry = registerTranslator "acme" acme defaultRegistry
    fmap (\t -> translateMessage t emptyView) (lookupTranslator "acme" registry)
      `shouldBe` Just Nothing
    fmap (\t -> translateChunk t emptyView) (lookupTranslator "acme" registry)
      `shouldBe` Just (Just [])
    isJust (lookupTranslator "openai" registry) `shouldBe` True
    isNothing (lookupTranslator "acme" defaultRegistry) `shouldBe` True
    length (registryProviders registry) `shouldBe` 8
