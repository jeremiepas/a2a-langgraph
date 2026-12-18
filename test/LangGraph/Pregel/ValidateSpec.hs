module LangGraph.Pregel.ValidateSpec (spec) where

import LangGraph.Pregel.Validate
import Test.Hspec (Spec, describe, it, shouldBe)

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
    let decl = GraphDeclaration ["__input__"] ["__error__"] ["__start__"]
    validateGraph decl `shouldBe` Left (ReservedChannelName "__input__")
    validateGraph decl {declaredChannels = []} `shouldBe` Left (ReservedManagedName "__error__")

  it "accepts a graph with no reserved name" $
    validateGraph (GraphDeclaration ["input", "output"] ["remaining_steps"] ["ask"])
      `shouldBe` Right ()
