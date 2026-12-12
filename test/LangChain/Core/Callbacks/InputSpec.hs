module LangChain.Core.Callbacks.InputSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * Colours repeat and can be excluded
-- * No colour left is an error
-- * A coloured text and a bold text

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.IO as TextIO
import LangChain.Core.Callbacks.Base (CallbackError (..))
import LangChain.Core.Callbacks.Input
  ( getBoldedText
  , getColorMapping
  , getColoredText
  , printText
  )
import System.IO (SeekMode (AbsoluteSeek), hSeek)
import System.IO.Temp (withSystemTempFile)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | The tests of the colour and print helpers: the five colours repeat in
-- order, an excluded colour is skipped, excluding all five fails with
-- 'NoColorAvailable', the coloured and bold escape strings are the ones of
-- the spec, and a text and its end text reach a temporary file.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.Input" $ do
  describe "getColorMapping" $ do
    it "maps the five colours in order and repeats blue after the fifth item" $ do
      getColorMapping sampleItems Nothing
        `shouldBe` Right
          ( Map.fromList
              [ ("item-1", "blue")
              , ("item-2", "yellow")
              , ("item-3", "pink")
              , ("item-4", "green")
              , ("item-5", "red")
              , ("item-6", "blue")
              ]
          )

    it "repeats blue on the sixth item and starts at yellow when blue is excluded" $ do
      getColorMapping sampleItems Nothing
        `shouldSatisfy` sixthColor "blue"
      getColorMapping sampleItems (Just ["blue"])
        `shouldSatisfy` firstColor "yellow"
      getColorMapping sampleItems (Just ["blue"])
        `shouldBe` Right
          ( Map.fromList
              [ ("item-1", "yellow")
              , ("item-2", "pink")
              , ("item-3", "green")
              , ("item-4", "red")
              , ("item-5", "yellow")
              , ("item-6", "pink")
              ]
          )

    it "skips every excluded colour" $ do
      getColorMapping sampleItems (Just ["yellow", "green"])
        `shouldBe` Right
          ( Map.fromList
              [ ("item-1", "blue")
              , ("item-2", "pink")
              , ("item-3", "red")
              , ("item-4", "blue")
              , ("item-5", "pink")
              , ("item-6", "red")
              ]
          )

    it "fails with NoColorAvailable when all five colours are excluded" $ do
      getColorMapping
        sampleItems
        (Just ["blue", "yellow", "pink", "green", "red"])
        `shouldBe` Left NoColorAvailable

  describe "getColoredText and getBoldedText" $ do
    it "renders the coloured and bold escape strings for hello" $ do
      getColoredText "hello" "blue"
        `shouldBe` ("\ESC[36;1m\ESC[1;3mhello\ESC[0m" :: Text)
      getBoldedText "hello"
        `shouldBe` ("\ESC[1mhello\ESC[0m" :: Text)

  describe "printText" $ do
    it "writes the text and its end text to a temporary file and flushes it" $ do
      withSystemTempFile "a2a-langgraph-input-spec" $ \_path handle -> do
        printText handle (Just "blue") "hello" "END"
        hSeek handle AbsoluteSeek 0
        contents <- TextIO.hGetContents handle
        contents
          `shouldBe` ("\ESC[36;1m\ESC[1;3mhello\ESC[0mEND" :: Text)

-- | The six item names the colour mapping tests use.
sampleItems :: [Text]
sampleItems = ["item-1", "item-2", "item-3", "item-4", "item-5", "item-6"]

-- | Whether a mapping gives the first item the given colour.
firstColor :: Text -> Either CallbackError (Map.Map Text Text) -> Bool
firstColor color = \case
  Left _ -> False
  Right mapping -> Map.lookup "item-1" mapping == Just color

-- | Whether a mapping gives the sixth item the given colour.
sixthColor :: Text -> Either CallbackError (Map.Map Text Text) -> Bool
sixthColor color = \case
  Left _ -> False
  Right mapping -> Map.lookup "item-6" mapping == Just color
