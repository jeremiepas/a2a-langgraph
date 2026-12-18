module LangGraph.Pregel.IOSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Errors (LangGraphError (EmptyChannel))
import LangGraph.Pregel.IO
import LangGraph.Types (Value)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A reader over @a = 1@ with @b@ empty.
reader :: Text -> Either LangGraphError Value
reader "a" = Right (Aeson.toJSON (1 :: Int))
reader _ = Left EmptyChannel

spec :: Spec
spec = describe "LangGraph.Pregel.IO" $ do
  it "a single empty channel reads as Nothing" $ do
    readChannels reader (SelectOne "b") True `shouldBe` Right (SingleValue Nothing)
    readChannelValue reader "a" `shouldBe` Right (Just (Aeson.toJSON (1 :: Int)))

  it "many channels give a map and skip the empty ones" $
    readChannels reader (SelectMany ["a", "b"]) True
      `shouldBe` Right (ManyValues (Map.fromList [("a", Aeson.toJSON (1 :: Int))]))

  it "skipEmpty False raises on an empty selected channel" $
    readChannels reader (SelectMany ["a", "b"]) False `shouldBe` Left EmptyChannel
