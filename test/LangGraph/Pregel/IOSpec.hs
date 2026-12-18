module LangGraph.Pregel.IOSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Errors (LangGraphError (EmptyChannel, ParentCommand))
import LangGraph.Pregel.Constants (nullTaskId, resumeChannel, tasksChannel)
import LangGraph.Pregel.IO
import LangGraph.Types
  ( Command (..)
  , CommandTarget (..)
  , Goto (..)
  , ResumeValue (..)
  , Send (..)
  , Value
  )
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

  describe "mapCommand" $ do
    let cmd = Command Nothing Nothing Nothing (GotoNodes [])
        plain c v = CommandWrite nullTaskId c (PlainWrite v)

    it "a goto string becomes branch:to:<node>" $
      mapCommand cmd {commandGoto = GotoNodes ["n"]}
        `shouldBe` Right [plain "branch:to:n" (Aeson.String "__start__")]

    it "a Send becomes a task-channel write" $ do
      let s = Send "n" (Aeson.toJSON (1 :: Int)) Nothing
      mapCommand cmd {commandGoto = GotoSends [s]}
        `shouldBe` Right [CommandWrite nullTaskId tasksChannel (SendWrite s)]

    it "resume and each update pair are yielded under nullTaskId" $
      mapCommand
        cmd
          { commandResume = Just (ResumeOne (Aeson.toJSON ("r" :: Text)))
          , commandUpdate = Just (Aeson.object ["k" Aeson..= (2 :: Int)])
          }
        `shouldBe` Right
          [ plain resumeChannel (Aeson.toJSON ("r" :: Text))
          , plain "k" (Aeson.toJSON (2 :: Int))
          ]

    it "a parent-graph command is refused" $ do
      let c = cmd {commandGraph = Just ParentGraph}
      mapCommand c `shouldBe` Left (ParentCommand c)
