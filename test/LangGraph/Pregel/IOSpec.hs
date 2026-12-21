module LangGraph.Pregel.IOSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Errors (LangGraphError (EmptyChannel, GraphError, ParentCommand))
import LangGraph.Pregel.Constants
  ( errorChannel
  , interruptChannel
  , noWritesChannel
  , nullTaskId
  , resumeChannel
  , returnChannel
  , tasksChannel
  )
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

  describe "mapOutputValues" $ do
    it "a values chunk appears only when a selected channel changed" $ do
      let one = Aeson.toJSON (1 :: Int)
      mapOutputValues reader (SelectOne "a") (Just [("a", one)])
        `shouldBe` Right (Just (SingleValue (Just one)))
      mapOutputValues reader (SelectOne "a") (Just [("z", one)]) `shouldBe` Right Nothing
      mapOutputValues reader (SelectMany ["a"]) Nothing
        `shouldBe` Right (Just (ManyValues (Map.fromList [("a", one)])))

  describe "mapOutputUpdates" $ do
    let n = Aeson.toJSON . (id :: Int -> Int)
        task name ws = OutputTask name False False ws
        obj = Aeson.object

    it "one updates chunk per finished node" $
      mapOutputUpdates
        (SelectMany ["inbox", "output"])
        [task "one" [("inbox", n 3)], task "two" [("output", n 4)]]
        `shouldBe` [obj ["one" Aeson..= obj ["inbox" Aeson..= (3 :: Int)]], obj ["two" Aeson..= obj ["output" Aeson..= (4 :: Int)]]]

    it "prefers the return write" $
      mapOutputUpdates (SelectOne "a") [task "t" [("a", n 1), (returnChannel, n 9)]]
        `shouldBe` [obj ["t" Aeson..= (9 :: Int)]]

    it "reports a control-only task as null" $
      mapOutputUpdates (SelectOne "a") [task "t" [(noWritesChannel, Aeson.Null)]]
        `shouldBe` [obj ["t" Aeson..= Aeson.Null]]

    it "reports a repeated channel as a list" $
      mapOutputUpdates (SelectMany ["a"]) [task "t" [("a", n 1), ("a", n 2)]]
        `shouldBe` [obj ["t" Aeson..= [obj ["a" Aeson..= (1 :: Int)], obj ["a" Aeson..= (2 :: Int)]]]]

    it "leaves out hidden, error-first and interrupt-first tasks" $
      mapOutputUpdates
        (SelectOne "a")
        [ OutputTask "h" True False [("a", n 1)]
        , task "e" [(errorChannel, Aeson.String "x"), ("a", n 1)]
        , task "i" [(interruptChannel, Aeson.Null)]
        ]
        `shouldBe` []

    it "adds the cached metadata for a cached result" $
      mapOutputUpdates (SelectOne "a") [OutputTask "t" False True [("a", n 1)]]
        `shouldBe` [obj ["t" Aeson..= (1 :: Int), "__metadata__" Aeson..= obj ["cached" Aeson..= True]]]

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
