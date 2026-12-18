module LangGraph.Pregel.AlgoSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Pregel.Algo
import LangGraph.Types (PathSegment (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe, shouldSatisfy)

-- | The identifier of the pull task of @name@ at @step@.
pullId :: Int -> Text -> Text
pullId step name = taskIdentifier "ckpt" "" step name (PullKey ["a"])

spec :: Spec
spec = describe "LangGraph.Pregel.Algo" $ do
  describe "taskIdentifier" $ do
    it "the same position gives the same UUID-shaped identifier" $ do
      pullId 1 "one" `shouldBe` pullId 1 "one"
      let ident = pullId 1 "one"
      Text.length ident `shouldBe` 36
      map (Text.index ident) [8, 13, 18, 23] `shouldBe` "----"
      Text.index ident 14 `shouldBe` '5'

    it "a different step or node gives a different identifier" $ do
      pullId 1 "one" `shouldNotBe` pullId 2 "one"
      pullId 1 "one" `shouldNotBe` pullId 1 "two"
      taskIdentifier "ckpt" "" 1 "one" (PushKey 0)
        `shouldNotBe` taskIdentifier "ckpt" "" 1 "one" (PushKey 1)
      taskIdentifier "c1" "" 1 "one" (PullKey ["a"])
        `shouldNotBe` taskIdentifier "c2" "" 1 "one" (PullKey ["a"])

    it "a push task and a pull task of the same node differ" $
      taskIdentifier "c" "" 1 "n" (PushKey 0) `shouldNotBe` taskIdentifier "c" "" 1 "n" (PullKey [])

  describe "paths" $ do
    it "a pull path is [PULL, name] and a push path is [PUSH, index]" $ do
      pullPath "one" `shouldBe` [PathText "__pregel_pull", PathText "one"]
      pushPath 3 `shouldBe` [PathText "__pregel_push", PathInt 3]

    it "taskPathText pads indexes to ten digits" $ do
      taskPathText (pullPath "one") `shouldBe` "~__pregel_pull, one"
      taskPathText (pushPath 3) `shouldBe` "~__pregel_push, 0000000003"
      taskPathText (pullPath "a" ) `shouldSatisfy` (not . Text.null)

  describe "taskNamespace" $ do
    it "joins the parent namespace, the node name and the identifier" $ do
      taskNamespace "" "inner" "id1" `shouldBe` "inner:id1"
      taskNamespace "outer:id0" "inner" "id1" `shouldBe` "outer:id0|inner:id1"

  describe "WritesOwner" $
    it "a source reads through the class" $ do
      let w = PregelTaskWrites (pullPath "one") "one" [] ["a"]
      ownerName (WritesSource w) `shouldBe` "one"
      ownerTriggers (WritesSource w) `shouldBe` ["a"]
