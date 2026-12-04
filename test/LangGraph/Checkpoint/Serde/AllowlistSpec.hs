module LangGraph.Checkpoint.Serde.AllowlistSpec (spec) where

import Data.Map.Strict (Map)
import Data.Proxy (Proxy (..))
import Data.Sequence (Seq)
import qualified Data.Set as Set
import Data.Text (Text)
import LangGraph.Checkpoint.Serde.Allowlist
  ( buildSerdeAllowlist
  , collectSerdeTags
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig (..)
  , SerdeType (..)
  , TypeTag (..)
  )
import LangGraph.Checkpoint.Serde.JsonPlus (recordSerdeTags)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | A state record whose only field is a nested container.
newtype NestedState = NestedState
  { -- | The nested items of the state.
    nestedItems :: Maybe (Map Text (Seq Int))
  }
  deriving stock (Eq, Show)

-- | The stable tag of 'NestedState'.
nestedStateTag :: TypeTag
nestedStateTag = TypeTag "tests.NestedState"

-- | The serializer declaration of 'NestedState', whose field tags are collected
-- by 'recordSerdeTags'.
instance SerdeType NestedState where
  serdeTag _ = nestedStateTag
  serdeTags _ =
    recordSerdeTags nestedStateTag
      [ serdeTags (Proxy @(Maybe (Map Text (Seq Int))))
      ]

-- | A channel as the allowlist collector sees it: the tag sets reachable from
-- its value type and from its update type.
data Channel = Channel
  { -- | The tags reachable from the channel's value type.
    channelValueTags :: Set.Set TypeTag
  , -- | The tags reachable from the channel's update type.
    channelUpdateTags :: Set.Set TypeTag
  }

-- | Union the tag sets a channel contributes from its value and update types.
collectChannelTags :: Channel -> Set.Set TypeTag
collectChannelTags channel =
  Set.union (channelValueTags channel) (channelUpdateTags channel)

-- | The tests of the allowlist collector.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Serde.Allowlist" $ do
  describe "collectSerdeTags" $ do
    it "collects the tags from a nested state" $ do
      let stateTags = collectSerdeTags (Proxy @NestedState)
          channelTags = collectSerdeTags (Proxy @Int)
          collected = Set.union stateTags channelTags
      collected `shouldSatisfy` Set.member nestedStateTag
      collected `shouldSatisfy` Set.member (TypeTag "str")
      collected `shouldSatisfy` Set.member (TypeTag "int")
      collected `shouldSatisfy` Set.member (TypeTag "seq")
      collected `shouldSatisfy` Set.member (TypeTag "map")
      collected `shouldSatisfy` Set.notMember (TypeTag "Any")

    it "includes a channel's update type once when value and update agree" $ do
      let channel =
            Channel
              { channelValueTags = collectSerdeTags (Proxy @Int)
              , channelUpdateTags = collectSerdeTags (Proxy @Int)
              }
          collected = collectChannelTags channel
      collected `shouldBe` Set.singleton (TypeTag "int")
      Set.size (Set.filter (== TypeTag "int") collected) `shouldBe` 1

    it "unions the tags of a Maybe with its element type" $
      collectSerdeTags (Proxy @(Maybe Int))
        `shouldBe` Set.fromList [TypeTag "null", TypeTag "int"]

    it "unions the tags of a list with its element type" $
      collectSerdeTags (Proxy @[Int])
        `shouldBe` Set.fromList [TypeTag "list", TypeTag "int"]

    it "unions the tags of a sequence with its element type" $
      collectSerdeTags (Proxy @(Seq Int))
        `shouldBe` Set.fromList [TypeTag "seq", TypeTag "int"]

    it "unions the tags of a set with its element type" $
      collectSerdeTags (Proxy @(Set.Set Int))
        `shouldBe` Set.fromList [TypeTag "set", TypeTag "int"]

    it "unions the tags of a map with its key and value types" $
      collectSerdeTags (Proxy @(Map Text (Seq Int)))
        `shouldBe` Set.fromList [TypeTag "map", TypeTag "str", TypeTag "seq", TypeTag "int"]

    it "unions the tags of a tuple with its element types" $
      collectSerdeTags (Proxy @(Int, Text))
        `shouldBe` Set.fromList [TypeTag "tuple", TypeTag "int", TypeTag "str"]

  describe "buildSerdeAllowlist" $ do
    it "adds the built-in safe tags to the collected sets" $ do
      let collected =
            [ collectSerdeTags (Proxy @NestedState)
            , collectSerdeTags (Proxy @Int)
            ]
          tags = serdeAllowedTags (buildSerdeAllowlist collected)
      tags `shouldSatisfy` Set.member nestedStateTag
      tags `shouldSatisfy` Set.member (TypeTag "seq")
      tags `shouldSatisfy` Set.member (TypeTag "map")
      mapM_
        (\tag -> tags `shouldSatisfy` Set.member tag)
        [ TypeTag "null"
        , TypeTag "bytes"
        , TypeTag "bool"
        , TypeTag "int"
        , TypeTag "float"
        , TypeTag "str"
        ]
      tags `shouldSatisfy` Set.notMember (TypeTag "tests.Other")

    it "accepts a single collected set" $ do
      let tags = serdeAllowedTags (buildSerdeAllowlist (collectSerdeTags (Proxy @Int)))
      tags `shouldSatisfy` Set.member (TypeTag "int")
      tags `shouldSatisfy` Set.member (TypeTag "null")
      tags `shouldSatisfy` Set.notMember (TypeTag "tests.Other")
