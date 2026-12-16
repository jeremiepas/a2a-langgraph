module LangGraph.Interrupt.InterruptSpec (spec) where

import Data.Aeson ((.=), object)
import Data.Char (isHexDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified LangGraph.Interrupt as InterruptId
import LangGraph.Types (Interrupt (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | The tests of the identifier of an interrupt.
spec :: Spec
spec = describe "LangGraph.Interrupt" $ do
  it "is 32 hex characters" $ do
    let identifier = InterruptId.interruptId "namespace" 1
    Text.length identifier `shouldBe` 32
    identifier `shouldSatisfy` Text.all isHexDigit

  it "gives the same identifier for the same namespace and slot and a different one for a different slot" $ do
    let same = InterruptId.interruptId "namespace" 1
        other = InterruptId.interruptId "namespace" 2
    InterruptId.interruptId "namespace" 1 `shouldBe` same
    (same == other) `shouldBe` False

  it "surfaces an interrupt with its value and a non-empty identifier" $ do
    let interrupt =
          Interrupt
            { interruptValue = object ["value" .= (1 :: Int)]
            , interruptId = Just (InterruptId.interruptId "namespace" 0)
            , interruptResponseSchema = Nothing
            }
    interruptValue interrupt `shouldBe` object ["value" .= (1 :: Int)]
    interruptId interrupt `shouldSatisfy` nonEmpty

-- | Whether a maybe of text holds a non-empty text.
nonEmpty :: Maybe Text -> Bool
nonEmpty (Just text) = Text.length text > 0
nonEmpty Nothing = False
