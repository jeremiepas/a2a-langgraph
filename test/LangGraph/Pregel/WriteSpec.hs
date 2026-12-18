module LangGraph.Pregel.WriteSpec (spec) where

import Control.Exception (try)
import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Map qualified as Map
import LangGraph.Checkpoint.Serde.Types (tasksChannel)
import LangGraph.Pregel.Write
import LangGraph.Types (GraphError (InvalidUpdateError), Send (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

int :: Int -> Aeson.Value
int = Aeson.toJSON

inc :: WriteMapper
inc (Aeson.Number n) = Just (Aeson.Number (n + 1))
inc v = Just v

spec :: Spec
spec = describe "LangGraph.Pregel.Write" $ do
  it "fixed values and mapped values are written together" $ do
    let spec' =
          WriteSpec
            [ WriteSingle (writeEntry "output" WritePassthrough)
            , WriteSingle (writeEntry "fixed" (WriteFixed (int 5)))
            , WriteSingle ((writeEntry "output_plus_one" WritePassthrough) {writeMapper = Just inc})
            ]
    fmap Map.fromList (assembleWrites spec' (int 3))
      `shouldBe` Right (Map.fromList [("output", int 3), ("fixed", int 5), ("output_plus_one", int 4)])

  it "a skipped entry writes nothing" $ do
    let spec' =
          WriteSpec
            [ WriteSingle ((writeEntry "gone" WritePassthrough) {writeMapper = Just (const Nothing)})
            , WriteSingle (writeEntry "kept" WritePassthrough)
            ]
    assembleWrites spec' (int 1) `shouldBe` Right [("kept", int 1)]

  it "a spread mapper turns 2 into two writes assembled in order" $ do
    let spread v = case v of
          Aeson.Number n -> Just [("a", Aeson.Number n), ("b", Aeson.Number (n + 1))]
          _ -> Nothing
        spec' = WriteSpec [WriteSpread (spreadEntry spread)]
    assembleWrites spec' (int 2) `shouldBe` Right [("a", int 2), ("b", int 3)]

  it "a spread entry that returns nothing writes nothing" $
    assembleWrites (WriteSpec [WriteSpread (spreadEntry (const Nothing))]) (int 2) `shouldBe` Right []

  it "a spread entry keeps its place among single entries" $ do
    let spread v = Just [("s1", v), ("s2", v)]
        spec' =
          WriteSpec
            [ WriteSingle (writeEntry "first" WritePassthrough)
            , WriteSpread (spreadEntry spread)
            , WriteSingle (writeEntry "last" WritePassthrough)
            ]
    fmap (map fst) (assembleWrites spec' (int 1)) `shouldBe` Right ["first", "s1", "s2", "last"]

  it "the static declaration lists the channels known before running" $ do
    let spread = (spreadEntry (const Nothing)) {spreadStatic = Just ["a", "b"]}
        spec' =
          WriteSpec
            [ WriteSingle (writeEntry "out" WritePassthrough)
            , WriteSpread spread
            , WriteSpread (spreadEntry (const Nothing))
            ]
    declaredChannels spec' `shouldBe` ["out", "a", "b"]

  it "skip_none drops a null value only" $ do
    let spec' = WriteSpec [WriteSingle ((writeEntry "out" WritePassthrough) {writeSkipNone = True})]
    assembleWrites spec' Aeson.Null `shouldBe` Right []
    assembleWrites spec' (int 0) `shouldBe` Right [("out", int 0)]

  it "an empty spec writes nothing" $
    assembleWrites (WriteSpec []) (int 1) `shouldBe` Right []

  it "two sends run the same node twice" $ do
    let send = Send {sendNode = "2", sendArg = int 7, sendTimeout = Nothing}
        spec' = WriteSpec [WriteSend send, WriteSend send]
    assembleWrites spec' (int 0)
      `shouldBe` Right [(tasksChannel, sendValue send), (tasksChannel, sendValue send)]
    map fst <$> assembleWrites spec' (int 0) `shouldBe` Right [tasksChannel, tasksChannel]
    sendValue send `shouldBe` Aeson.object ["node" Aeson..= ("2" :: String), "arg" Aeson..= int 7]

  it "a node with one writer returns its input and writes to the sink" $ do
    ref <- newIORef []
    out <- doWrite (\ws -> modifyIORef ref (++ ws)) (WriteSpec [WriteSingle (writeEntry "output" WritePassthrough)]) (int 3)
    out `shouldBe` int 3
    readIORef ref `shouldReturn` [("output", int 3)]

  it "a node without a writer writes nothing" $ do
    ref <- newIORef []
    out <- doWrite (\ws -> modifyIORef ref (++ ws)) (WriteSpec []) (int 3)
    out `shouldBe` int 3
    readIORef ref `shouldReturn` []

  it "a refused write throws and leaves the sink empty" $ do
    ref <- newIORef []
    r <-
      try
        (doWrite (\ws -> modifyIORef ref (++ ws)) (WriteSpec [WriteSingle (writeEntry tasksChannel WritePassthrough)]) (int 1))
    r `shouldBe` Left (InvalidUpdateError "Cannot write to the reserved channel TASKS (__pregel_tasks)")
    readIORef ref `shouldReturn` []

  it "a write to the task channel is refused" $ do
    let refused = Left (InvalidUpdateError "Cannot write to the reserved channel TASKS (__pregel_tasks)")
    assembleWrites (WriteSpec [WriteSingle (writeEntry tasksChannel WritePassthrough)]) (int 1)
      `shouldBe` refused
    assembleWrites (WriteSpec [WriteSpread (spreadEntry (\v -> Just [(tasksChannel, v)]))]) (int 1)
      `shouldBe` refused

  it "a send to END is refused" $ do
    let send = Send {sendNode = "__end__", sendArg = int 1, sendTimeout = Nothing}
    assembleWrites (WriteSpec [WriteSend send]) (int 0)
      `shouldBe` Left (InvalidUpdateError "Cannot send a packet to the END node")
