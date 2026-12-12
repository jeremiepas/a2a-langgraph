module LangChain.Core.Callbacks.ReExportSpec (spec) where

import Data.Aeson (Value (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Agents (AgentAction (..), AgentFinish (..))
import LangChain.Core.Utils.Input (getBoldedText)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The two re-export modules the message and serialization changes import.
--
-- The message change reads 'getBoldedText' from 'LangChain.Core.Utils.Input'
-- and the serialization change reads 'AgentAction', 'AgentActionMessageLog'
-- and 'AgentFinish' from 'LangChain.Core.Agents'.
spec :: Spec
spec = describe "LangChain.Core re-export modules" $ do
  it "re-exports getBoldedText from LangChain.Core.Utils.Input" $
    getBoldedText "hello"
      `shouldBe` ("\ESC[1mhello\ESC[0m" :: Text)

  it "re-exports AgentAction from LangChain.Core.Agents" $ do
    let action =
          AgentAction
            { actionTool = "search"
            , actionToolInput = String "x"
            , actionLog = "I should search"
            }
    actionTool action `shouldBe` "search"
    actionToolInput action `shouldBe` String "x"
    actionLog action `shouldBe` "I should search"

  it "re-exports AgentFinish from LangChain.Core.Agents" $ do
    let finish =
          AgentFinish
            { finishReturnValues = Map.fromList [("output", String "done")]
            , finishLog = "finished"
            }
    Map.lookup "output" (finishReturnValues finish)
      `shouldBe` Just (String "done")
    finishLog finish `shouldBe` "finished"
