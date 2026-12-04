module LangGraph.Checkpoint.IdSpec (spec) where

import Data.Bits ((.&.))
import qualified Data.Text as Text
import Data.Text (Text)
import LangGraph.Checkpoint.Base (CheckpointId (..))
import LangGraph.Checkpoint.Id (newCheckpointId)
import Numeric (readHex)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "LangGraph.Checkpoint.Id" $ do
  it "generates 36-character UUIDv6 identifiers in generation order" $ do
    first <- newCheckpointId Nothing
    second <- newCheckpointId Nothing
    let firstText = unCheckpointId first
        secondText = unCheckpointId second
    Text.length firstText `shouldBe` 36
    Text.length secondText `shouldBe` 36
    versionNibble firstText `shouldBe` '6'
    versionNibble secondText `shouldBe` '6'
    variantNibble firstText `shouldSatisfy` (`elem` ("89ab" :: String))
    variantNibble secondText `shouldSatisfy` (`elem` ("89ab" :: String))
    second `shouldSatisfy` (> first)

  it "carries clock sequence 7 in the low 14 bits" $ do
    checkpoint <- newCheckpointId (Just 7)
    clockSequenceField (unCheckpointId checkpoint) `shouldBe` 7

-- | The dash-separated fields of an identifier.
fields :: Text -> [Text]
fields = Text.splitOn "-"

-- | The hexadecimal digit that carries the UUID version.
versionNibble :: Text -> Char
versionNibble identifier = Text.index (fields identifier !! 2) 0

-- | The hexadecimal digit that carries the RFC 4122 variant.
variantNibble :: Text -> Char
variantNibble identifier = Text.index (fields identifier !! 3) 0

-- | The 14 low bits of the clock-sequence field.
clockSequenceField :: Text -> Int
clockSequenceField identifier = parseHex (fields identifier !! 3) .&. 0x3FFF

-- | Parse a hexadecimal field into an integer.
parseHex :: Text -> Int
parseHex value = case readHex (Text.unpack value) of
  [(number, "")] -> number
  _ -> error ("invalid hexadecimal field: " <> Text.unpack value)
