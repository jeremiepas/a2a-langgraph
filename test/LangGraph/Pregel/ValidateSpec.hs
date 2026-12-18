module LangGraph.Pregel.ValidateSpec (spec) where

import Data.Text qualified as Text
import LangGraph.Pregel.Validate
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "LangGraph.Pregel.Validate" $ do
  it "refuses `__input__` channel and `__start__` node" $ do
    let channel = emptyGraphDeclaration {declaredChannels = ["__input__"]}
        node = emptyGraphDeclaration {declaredNodes = ["__start__"]}
    validateGraph channel `shouldBe` Left (ReservedChannelName "__input__")
    validationMessage (ReservedChannelName "__input__")
      `shouldBe` "Channel name '__input__' is reserved"
    validateGraph node `shouldBe` Left (ReservedNodeName "__start__")
    validationMessage (ReservedNodeName "__start__")
      `shouldBe` "Node name '__start__' is reserved"

  it "refuses a reserved managed name" $ do
    let managed = emptyGraphDeclaration {declaredManaged = ["__error__"]}
    validateGraph managed `shouldBe` Left (ReservedManagedName "__error__")
    validationMessage (ReservedManagedName "__error__")
      `shouldBe` "Managed name '__error__' is reserved"

  it "checks channels, then managed values, then nodes" $ do
    let decl = GraphDeclaration ["__input__"] ["__error__"] ["__start__"] []
    validateGraph decl `shouldBe` Left (ReservedChannelName "__input__")
    validateGraph decl {declaredChannels = []} `shouldBe` Left (ReservedManagedName "__error__")

  it "accepts a graph with no reserved name" $
    validateGraph (GraphDeclaration ["input", "output"] ["remaining_steps"] ["ask"] [])
      `shouldBe` Right ()

  it "refuses a node reading an unknown channel" $ do
    let decl =
          emptyGraphDeclaration
            { declaredChannels = ["output", "input"]
            , declaredNodes = ["ask"]
            , declaredNodeChannels = [NodeDeclaration "ask" ["missing"] ["input"]]
            }
        err = validateGraph decl
    err `shouldBe` Left (UnknownNodeRead "ask" "missing" "['input', 'output']")
    fmap validationMessage (either Just (const Nothing) err)
      `shouldBe` Just "Node ask reads channel 'missing' not in known channels: '['input', 'output']'"

  it "accepts a read of a managed value" $
    validateGraph
      emptyGraphDeclaration
        { declaredChannels = ["input"]
        , declaredManaged = ["remaining_steps"]
        , declaredNodeChannels = [NodeDeclaration "ask" ["input", "remaining_steps"] ["input"]]
        }
      `shouldBe` Right ()

  it "refuses a trigger naming an unknown channel" $ do
    let decl =
          emptyGraphDeclaration
            { declaredChannels = ["input"]
            , declaredNodeChannels = [NodeDeclaration "ask" ["input"] ["gone"]]
            }
    validateGraph decl `shouldBe` Left (UnknownNodeTrigger "ask" "gone" "['input']")
    validationMessage (UnknownNodeTrigger "ask" "gone" "['input']")
      `shouldBe` "Node ask triggers channel 'gone' not in known channels: '['input']'"

  it "truncates the known channels to 100 characters" $ do
    let names = [Text.pack ("channel_" ++ show n) | n <- [10 .. 40 :: Int]]
        decl =
          emptyGraphDeclaration
            { declaredChannels = names
            , declaredNodeChannels = [NodeDeclaration "ask" ["missing"] []]
            }
    case validateGraph decl of
      Left (UnknownNodeRead _ _ known) -> Text.length known `shouldBe` 100
      other -> expectationFailure ("unexpected " <> show other)
