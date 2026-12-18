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
    let decl =
          emptyGraphDeclaration
            { declaredChannels = ["__input__"]
            , declaredManaged = ["__error__"]
            , declaredNodes = ["__start__"]
            }
    validateGraph decl `shouldBe` Left (ReservedChannelName "__input__")
    validateGraph decl {declaredChannels = []} `shouldBe` Left (ReservedManagedName "__error__")

  it "accepts a graph with no reserved name" $
    validateGraph
      emptyGraphDeclaration
        { declaredChannels = ["input", "output"]
        , declaredManaged = ["remaining_steps"]
        , declaredNodes = ["ask"]
        }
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

  it "refuses an unsubscribed input channel" $ do
    let decl =
          emptyGraphDeclaration
            { declaredChannels = ["unused", "input"]
            , declaredNodeChannels = [NodeDeclaration "ask" ["input"] ["input"]]
            , declaredInput = Just (SingleInput "unused")
            }
    validateGraph decl `shouldBe` Left (UnsubscribedInputChannel "unused")
    validationMessage (UnsubscribedInputChannel "unused")
      `shouldBe` "Input channel unused is not subscribed to by any node"
    validateGraph decl {declaredInput = Just (SingleInput "input")} `shouldBe` Right ()

  it "refuses an unknown single input channel" $
    fmap validationMessage (either Just (const Nothing) (validateGraph base {declaredInput = Just (SingleInput "nope")}))
      `shouldBe` Just "Input channel 'nope' not in known channels: '['input', 'output']'"

  it "checks a list of input channels" $ do
    validateGraph base {declaredInput = Just (ManyInputs ["input", "nope"])}
      `shouldBe` Left (UnknownInputListChannel "nope" "['input', 'output']")
    validationMessage (UnknownInputListChannel "nope" "['input']")
      `shouldBe` "Input channel 'nope' not in '['input']'"
    validateGraph base {declaredInput = Just (ManyInputs ["output"])}
      `shouldBe` Left (NoInputChannelSubscribed ["output"])
    validationMessage (NoInputChannelSubscribed ["output", "x"])
      `shouldBe` "None of the input channels ['output', 'x'] are subscribed to by any node"
    validateGraph base {declaredInput = Just (ManyInputs ["output", "input"])} `shouldBe` Right ()

  it "refuses an unknown output or stream channel" $ do
    validateGraph base {declaredOutput = ["output", "gone"]}
      `shouldBe` Left (UnknownOutputChannel "gone" "['input', 'output']")
    validateGraph base {declaredStream = ["gone"]}
      `shouldBe` Left (UnknownOutputChannel "gone" "['input', 'output']")
    validationMessage (UnknownOutputChannel "gone" "['input']")
      `shouldBe` "Output channel 'gone' not in known channels: '['input']'"
    validateGraph base {declaredOutput = ["output"], declaredStream = ["input"]} `shouldBe` Right ()

  it "refuses an unknown interrupt node and accepts `*`" $ do
    let two = base {declaredNodes = ["a", "b"]}
    validateGraph two {declaredInterruptAfter = SomeNodes ["missing"]}
      `shouldBe` Left (UnknownInterruptNode "missing")
    validateGraph two {declaredInterruptBefore = SomeNodes ["a", "missing"]}
      `shouldBe` Left (UnknownInterruptNode "missing")
    validationMessage (UnknownInterruptNode "missing") `shouldBe` "Node missing not in nodes"
    validateGraph two {declaredInterruptAfter = AllNodes, declaredInterruptBefore = AllNodes}
      `shouldBe` Right ()
    validateGraph two {declaredInterruptAfter = SomeNodes ["a"], declaredInterruptBefore = SomeNodes ["b"]}
      `shouldBe` Right ()

  it "refuses an unknown key and accepts absent keys" $ do
    let channels = ["count"]
    validateKeys channels (Just (SingleKey "missing")) `shouldBe` Left (UnknownKey "missing")
    validationMessage (UnknownKey "missing") `shouldBe` "Key missing not in channels"
    validateKeys channels (Just (ManyKeys ["count", "missing"])) `shouldBe` Left (UnknownKey "missing")
    validateKeys channels (Just (SingleKey "count")) `shouldBe` Right ()
    validateKeys channels (Just (ManyKeys ["count"])) `shouldBe` Right ()
    validateKeys channels Nothing `shouldBe` Right ()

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
  where
    base =
      emptyGraphDeclaration
        { declaredChannels = ["input", "output"]
        , declaredNodes = ["ask"]
        , declaredNodeChannels = [NodeDeclaration "ask" ["input"] ["input"]]
        }
