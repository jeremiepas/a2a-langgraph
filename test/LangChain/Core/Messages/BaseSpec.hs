module LangChain.Core.Messages.BaseSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Text (Text)
import LangChain.Core.Messages.Base
  ( Content (..)
  , contentFromValue
  , contentToValue
  , messageText
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangChain.Core.Messages.Base" $ do
  describe "contentToValue and contentFromValue" $ do
    it "round-trips a text" $ do
      contentFromValue (String "Hello") `shouldBe` TextContent "Hello"
      contentToValue (TextContent "Hello") `shouldBe` String "Hello"
      contentFromValue (contentToValue (TextContent "Hello"))
        `shouldBe` TextContent "Hello"

    it "round-trips a list of blocks" $ do
      let value =
            toJSON
              [ object ["type" .= ("text" :: Text), "text" .= ("Hello" :: Text)]
              , object
                  [ "type" .= ("image" :: Text)
                  , "url" .= ("https://example.com/cat.png" :: Text)
                  ]
              ]
      contentToValue (contentFromValue value) `shouldBe` value

    it "round-trips a list with a bare string" $ do
      let value = toJSON (["Hello"] :: [Value])
          content = contentFromValue value
      contentToValue content
        `shouldBe` toJSON [object ["type" .= ("text" :: Text), "text" .= ("Hello" :: Text)]]
      contentFromValue (contentToValue content) `shouldBe` content

  describe "messageText" $ do
    it "returns a text content unchanged" $ do
      messageText (TextContent "Hi") `shouldBe` "Hi"

    it "joins the text of two text blocks into Hello World" $ do
      let content =
            contentFromValue
              ( toJSON
                  [ object ["type" .= ("text" :: Text), "text" .= ("Hello" :: Text)]
                  , object ["type" .= ("text" :: Text), "text" .= (" World" :: Text)]
                  ]
              )
      messageText content `shouldBe` "Hello World"
