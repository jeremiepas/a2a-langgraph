module LangGraph.Pregel.IOSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Errors (LangGraphError (EmptyChannel, GraphError, ParentCommand))
import LangGraph.Pregel.Constants (nullTaskId, resumeChannel, tasksChannel)
import LangGraph.Pregel.IO
import LangGraph.Types
  ( Command (..)
  , CommandTarget (..)
  , Goto (..)
  , GraphError (InvalidUpdateError)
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

  describe "mapInput" $ do
    let two = Aeson.toJSON (2 :: Int)

    it "a single input channel receives the whole value" $ do
      mapInput (SelectOne "input") two `shouldBe` Right (MappedInput [("input", two)] [])
      let obj = Aeson.object ["a" Aeson..= (1 :: Int)]
      mapInput (SelectOne "input") obj `shouldBe` Right (MappedInput [("input", obj)] [])

    it "several input channels write the named keys and skip the others" $
      mapInput
        (SelectMany ["a", "b"])
        (Aeson.object ["a" Aeson..= (1 :: Int), "z" Aeson..= (2 :: Int)])
        `shouldBe` Right (MappedInput [("a", Aeson.toJSON (1 :: Int))] ["z"])

    it "several input channels refuse a non-map chunk" $
      mapInput (SelectMany ["a", "b"]) two
        `shouldBe` Left
          (GraphError (InvalidUpdateError "Expected a map input for several input channels"))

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
