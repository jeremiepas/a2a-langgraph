module LangChain.Core.LanguageModels.BaseSpec (spec) where

import Control.Exception (displayException)
import Data.Aeson (Value, object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Caches (CacheSetting (..))
import LangChain.Core.LanguageModels.Base
  ( BaseLanguageModel (..)
  , ChatModelError (..)
  , getNumTokens
  , getNumTokensFromMessages
  , getTokenIds
  )
import LangChain.Core.LanguageModels.ChatModels
  ( Content (..)
  , Message (..)
  , humanMessage
  , systemMessage
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the base language model and its token counter.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Base" $ do
  it "Tokens of a text and of a message list: counts three tokens for a bb ccc" $ do
    getNumTokens whitespaceModel "a bb ccc" `shouldBe` Right 3
    getTokenIds whitespaceModel "a bb ccc" `shouldBe` Right [0, 1, 2]

  it "counts six tokens for the two-message buffer" $ do
    let messages =
          [ MessageSystem (systemMessage (TextContent "You are"))
          , MessageHuman (humanMessage (TextContent "hi there"))
          ]
    getNumTokensFromMessages whitespaceModel messages [] `shouldBe` Right 6

  it "accepts tool schemas and ignores them" $ do
    let messages = [MessageHuman (humanMessage (TextContent "a bb ccc"))]
        tools =
          [ object ["type" .= ("function" :: Text), "name" .= ("Answer" :: Text)]
              :: Value
          ]
    getNumTokensFromMessages whitespaceModel messages tools `shouldBe` Right 4
    getNumTokensFromMessages whitespaceModel messages [] `shouldBe` Right 4

  it "Counting without an encoder fails: fails with No token encoder is configured for this model." $ do
    getNumTokens noEncoderModel "hello" `shouldBe` Left NoTokenEncoder
    either displayException (const "") (getNumTokens noEncoderModel "hello")
      `shouldBe` "No token encoder is configured for this model."

-- | A model whose encoder splits a text on whitespace and numbers the pieces.
whitespaceModel :: BaseLanguageModel
whitespaceModel = plainModel (Just whitespaceTokens)

-- | A model with no token encoder.
noEncoderModel :: BaseLanguageModel
noEncoderModel = plainModel Nothing

-- | Build a model with the given optional token encoder and the default
-- settings.
plainModel :: Maybe (Text -> [Int]) -> BaseLanguageModel
plainModel tokenize =
  BaseLanguageModel
    { baseCache = CacheDefault
    , baseVerbose = False
    , baseTags = []
    , baseMetadata = Map.empty
    , baseTokenize = tokenize
    }

-- | The whitespace encoder used by the examples: every whitespace-separated
-- piece is one token, with its position as identifier.
whitespaceTokens :: Text -> [Int]
whitespaceTokens text = [0 .. length (Text.words text) - 1]
