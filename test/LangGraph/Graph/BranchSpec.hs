module LangGraph.Graph.BranchSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map qualified as Map
import Data.Text qualified as Text
import LangGraph.Graph.Branch
import LangGraph.Types (Send (..))
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A routing function that always returns the given key.
returning :: RouteKey -> Aeson.Value -> IO [BranchDestination]
returning key _ = pure [DestinationKey key]

spec :: Spec
spec = describe "LangGraph.Graph.Branch" $ do
  it "a path map translates the routing key" $ do
    let paths = PathMapNames (Map.fromList [("go-left", "left"), ("go-right", "right")])
        route state = pure [DestinationKey (if longer state then "go-right" else "go-left")]
        longer (Aeson.String s) = Text.length s > 10
        longer _ = False
        branch = branchSpec route (Just paths)
    routed <- runBranch branch (Aeson.String "what is weather in sf")
    routed `shouldBe` [RoutedNode "right"]

  it "a list path map maps every name to itself" $ do
    normalizePathMap (PathMapList ["two", "three"])
      `shouldBe` Map.fromList [("two", "two"), ("three", "three")]
    routed <- runBranch (branchSpec (returning "two") (Just (PathMapList ["two", "three"]))) Aeson.Null
    routed `shouldBe` [RoutedNode "two"]

  it "no path map uses the returned node name" $ do
    routed <- runBranch (branchSpec (returning "analyzer") Nothing) (Aeson.String "query: what is weather in sf")
    routed `shouldBe` [RoutedNode "analyzer"]

  it "a send and a node name returned in one list both survive in order" $ do
    let packet = Send {sendNode = "two", sendArg = Aeson.String "payload", sendTimeout = Nothing}
        route _ = pure [DestinationSend packet, DestinationKey "analyzer"]
    routed <- runBranch (branchSpec route Nothing) Aeson.Null
    routed `shouldBe` [RoutedSend packet, RoutedNode "analyzer"]
