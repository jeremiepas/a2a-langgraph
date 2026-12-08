module LangChain.Core.Messages.BaseSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A human message is written and read back
-- * The text of a block content joins the text blocks
-- * Two text chunks concatenate


import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangChain.Core.Load (corePolicy, dumpd, loadAs)
import LangChain.Core.Messages.Base
  ( BaseMessage (..)
  , Content (..)
  , contentFromValue
  , contentToValue
  , ensureId
  , lcAutoPrefix
  , lcIdPrefix
  , mergeContent
  , messageFromJson
  , messageText
  , messageToJson
  , messageToObject
  , messagesToObject
  )
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , TextContentBlock (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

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

  describe "mergeContent" $ do
    it "adds Hello and World to Hello World" $ do
      mergeContent (TextContent "Hello") [TextContent " World"]
        `shouldBe` Right (TextContent "Hello World")

    it "starts a list with the text when a text meets a list" $ do
      mergeContent (TextContent "Hello") [BlockContent [textBlock " World"]]
        `shouldBe` Right (BlockContent [textBlock "Hello", textBlock " World"])

    it "appends a text to the last text element of a list" $ do
      mergeContent (BlockContent [textBlock "Hello"]) [TextContent " World"]
        `shouldBe` Right (BlockContent [textBlock "Hello World"])

    it "treats an empty text as a no-op" $ do
      mergeContent (BlockContent [textBlock "Hello"]) [TextContent ""]
        `shouldBe` Right (BlockContent [textBlock "Hello"])

    it "appends a text to an empty list as a new text block" $ do
      mergeContent (BlockContent []) [TextContent "x"]
        `shouldBe` Right (BlockContent [textBlock "x"])

  describe "BaseMessage" $ do
    it "writes and reads back the human message Hi, m1, bob with every key" $ do
      let message =
            BaseMessage
              { messageContent = TextContent "Hi"
              , messageAdditionalKwargs = Map.empty
              , messageResponseMetadata = Map.empty
              , messageName = Just "bob"
              , messageId = Just "m1"
              }
          dataObject =
            object
              [ "content" .= ("Hi" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("human" :: Text)
              , "name" .= ("bob" :: Text)
              , "id" .= ("m1" :: Text)
              ]
          expected =
            object
              [ "type" .= ("human" :: Text)
              , "data" .= dataObject
              ]
      messageToObject message "human" `shouldBe` dataObject
      messageToJson message "human" `shouldBe` expected
      messageFromJson expected `shouldBe` Right message
      messagesToObject [("human", message)] `shouldBe` toJSON [expected]

    it "reads a numeric identifier as text" $ do
      let value =
            object
              [ "content" .= ("Hi" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("human" :: Text)
              , "name" .= ("bob" :: Text)
              , "id" .= (1 :: Int)
              ]
          message =
            BaseMessage
              { messageContent = TextContent "Hi"
              , messageAdditionalKwargs = Map.empty
              , messageResponseMetadata = Map.empty
              , messageName = Just "bob"
              , messageId = Just "1"
              }
      messageFromJson value `shouldBe` Right message

  describe "serialization" $ do
    it "writes and reads back a base message with dumpd and load" $ do
      let message =
            BaseMessage
              { messageContent = TextContent "Hi"
              , messageAdditionalKwargs = Map.empty
              , messageResponseMetadata = Map.empty
              , messageName = Just "bob"
              , messageId = Just "m1"
              }
      loadAs corePolicy (dumpd message) `shouldBe` Right message

  describe "identifiers" $ do
    it "exposes the Python auto and run prefixes" $ do
      lcAutoPrefix `shouldBe` "lc_"
      lcIdPrefix `shouldBe` "lc_run-"

    it "keeps a present identifier unchanged" $ do
      identifier <- ensureId (Just "m1")
      identifier `shouldBe` "m1"

    it "prefixes a generated identifier with lc_ and differs between two calls" $ do
      first <- ensureId Nothing
      second <- ensureId Nothing
      first `shouldSatisfy` Text.isPrefixOf lcAutoPrefix
      second `shouldSatisfy` Text.isPrefixOf lcAutoPrefix
      first `shouldSatisfy` (/= second)

-- | Build a text block holding one text with no metadata.
textBlock :: Text -> ContentBlock
textBlock text = TextBlock (TextContentBlock text [] Nothing Nothing Map.empty)
