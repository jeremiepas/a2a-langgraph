-- | The tests of the JSON encoding helpers of the Agent2Agent (A2A) protocol.
module Network.A2A.Internal.JsonSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.Text (Text)
import Network.A2A.Internal.Json
  ( (.=!)
  , (.=*)
  , (.=?)
  , boolField
  , flagField
  , listField
  , objectOf
  , optTextField
  , textField
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the encoding helpers.
spec :: Spec
spec = describe "Network.A2A.Internal.Json" $ do
  it "defaults absent text, list, flag and optional text" $ do
    let absent = KeyMap.empty
    parseMaybe (\o -> textField o "text") absent `shouldBe` Just ""
    parseMaybe (\o -> listField o "parts") absent `shouldBe` Just ([] :: [Text])
    parseMaybe (\o -> boolField o "flag") absent `shouldBe` Just False
    parseMaybe (\o -> optTextField o "contextId") absent `shouldBe` Just Nothing

  it "omits a false flag and an empty list" $ do
    objectOf [flagField "append" False, "parts" .=* ([] :: [Text])] `shouldBe` object []
    objectOf [flagField "append" True, "parts" .=* ["text/plain" :: Text]]
      `shouldBe` object ["append" .= True, "parts" .= (["text/plain"] :: [Text])]

  it "writes a required field and the fields that have a value" $ do
    objectOf
      [ "name" .=! ("recipe" :: Text)
      , "tenant" .=? Just ("acme" :: Text)
      , "contextId" .=? (Nothing :: Maybe Text)
      ]
      `shouldBe` object ["name" .= ("recipe" :: Text), "tenant" .= ("acme" :: Text)]
