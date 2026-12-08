module LangChain.Core.Callbacks.ManagerSpec (spec) where

import Data.Aeson (Value (String))
import qualified Data.Map.Strict as Map
import LangChain.Core.Callbacks.Base
  ( CallbackHandler (..)
  , CallbackManager (..)
  , CallbackSpec (..)
  , addHandler
  , noopHandler
  )
import LangChain.Core.Callbacks.Manager
  ( ConfigureOptions (..)
  , configureManager
  )
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldBe
  )

-- | The tests of the callback manager configuration: the separate inheritable
-- and local callbacks, tags and metadata, and the copy of a callback list.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.Manager" $ do
  describe "configureManager" $ do
    it "keeps inheritable and local callbacks, tags and metadata distinct" $ do
      let inheritableHandler = noopHandler "h1"
          localHandler = noopHandler "h2"
          manager =
            configureManager
              ConfigureOptions
                { configureInheritableCallbacks = HandlerList [inheritableHandler]
                , configureLocalCallbacks = HandlerList [localHandler]
                , configureInheritableTags = ["alpha"]
                , configureLocalTags = ["beta"]
                , configureInheritableMetadata =
                    Map.fromList [("user_id", String "U1")]
                , configureLocalMetadata =
                    Map.fromList [("correlation_id", String "C1")]
                }
      map handlerName (managerHandlers manager) `shouldBe` ["h1", "h2"]
      map handlerName (managerInheritableHandlers manager) `shouldBe` ["h1"]
      managerTags manager `shouldBe` ["alpha", "beta"]
      managerInheritableTags manager `shouldBe` ["alpha"]
      Map.lookup "user_id" (managerMetadata manager)
        `shouldBe` Just (String "U1")
      Map.lookup "correlation_id" (managerMetadata manager)
        `shouldBe` Just (String "C1")
      Map.lookup "user_id" (managerInheritableMetadata manager)
        `shouldBe` Just (String "U1")
      Map.lookup "correlation_id" (managerInheritableMetadata manager)
        `shouldBe` Nothing

    it "copies a list of inheritable callbacks so emptying the caller's list changes nothing" $ do
      let handler = noopHandler "h1"
          callerList = [handler]
          manager =
            configureManager
              ConfigureOptions
                { configureInheritableCallbacks = HandlerList callerList
                , configureLocalCallbacks = NoCallbacks
                , configureInheritableTags = []
                , configureLocalTags = []
                , configureInheritableMetadata = Map.empty
                , configureLocalMetadata = Map.empty
                }
          emptied = drop (length callerList) callerList :: [CallbackHandler]
          extended = addHandler False (noopHandler "h2") manager
      map handlerName emptied `shouldBe` []
      map handlerName (managerHandlers manager) `shouldBe` ["h1"]
      map handlerName (managerInheritableHandlers manager) `shouldBe` ["h1"]
      map handlerName (managerHandlers extended) `shouldBe` ["h1", "h2"]
      map handlerName callerList `shouldBe` ["h1"]
