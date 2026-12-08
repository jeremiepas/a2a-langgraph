module LangChain.Core.Callbacks.ManagerSpec (spec) where

import Data.Aeson (Value (String), object, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import LangChain.Core.Callbacks.Base
  ( CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , RunId (..)
  , addHandler
  , defaultHandlerIgnore
  , emptyManager
  , noopHandler
  )
import LangChain.Core.Callbacks.Manager
  ( ConfigureOptions (..)
  , RunManager (..)
  , StartOptions (..)
  , childManager
  , configureManager
  , defaultStartOptions
  , onChatModelStart
  , onCustomEvent
  )
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , humanMessage
  )
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldBe
  , shouldNotBe
  , shouldThrow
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

  describe "onChatModelStart" $ do
    it "returns two run managers with different identifiers for two batches" $ do
      eventsRef <- newIORef []
      let handler = recordingHandler eventsRef
          manager = addHandler False handler emptyManager
          batches =
            [ [Human (humanMessage (TextContent "a"))]
            , [Human (humanMessage (TextContent "b"))]
            ]
          prompts = [["Human: a"], ["Human: b"]]
      runs <-
        onChatModelStart
          manager
          defaultStartOptions
          (object ["id" .= (["chat_model"] :: [String])])
          batches
          prompts
      length runs `shouldBe` 2
      runManagerId (runs !! 0) `shouldNotBe` runManagerId (runs !! 1)
      recorded <- reverse <$> readIORef eventsRef
      let startIds =
            [eventRunId meta | EvChatModelStart meta _ _ _ _ _ _ <- recorded]
      length recorded `shouldBe` 2
      startIds `shouldBe` map runManagerId runs

    it "uses a given identifier for the first run only" $ do
      let given = RunId "00000000-0000-0000-0000-000000000007"
          options = defaultStartOptions {startRunId = Just given}
          batches =
            [ [Human (humanMessage (TextContent "a"))]
            , [Human (humanMessage (TextContent "b"))]
            ]
      runs <-
        onChatModelStart
          emptyManager
          options
          (object ["id" .= (["chat_model"] :: [String])])
          batches
          [["Human: a"], ["Human: b"]]
      length runs `shouldBe` 2
      runManagerId (runs !! 0) `shouldBe` given
      runManagerId (runs !! 1) `shouldNotBe` given

  describe "childManager" $ do
    it "gives a child manager only the inheritable handlers, tags and metadata" $ do
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          inheritable = noopHandler "h"
          local = noopHandler "local"
          run =
            RunManager
              { runManagerId = runId
              , runManagerParentId = Nothing
              , runManagerHandlers = [local]
              , runManagerInheritableHandlers = [inheritable]
              , runManagerTags = ["alpha", "local-tag"]
              , runManagerInheritableTags = ["alpha"]
              , runManagerMetadata =
                  Map.fromList
                    [ ("user_id", String "U1")
                    , ("step", String "2")
                    ]
              , runManagerInheritableMetadata =
                  Map.fromList [("user_id", String "U1")]
              , runManagerLog = \_ -> pure ()
              }
          child = childManager run (Just "retry:attempt:2")
      managerParentRunId child `shouldBe` Just runId
      map handlerName (managerHandlers child) `shouldBe` ["h"]
      map handlerName (managerInheritableHandlers child) `shouldBe` ["h"]
      managerTags child `shouldBe` ["alpha", "retry:attempt:2"]
      managerInheritableTags child `shouldBe` ["alpha"]
      Map.lookup "user_id" (managerMetadata child)
        `shouldBe` Just (String "U1")
      Map.lookup "step" (managerMetadata child) `shouldBe` Nothing
      Map.lookup "user_id" (managerInheritableMetadata child)
        `shouldBe` Just (String "U1")

    it "does not inherit the per-run retry tag into a second child manager" $ do
      let firstRun =
            RunManager
              { runManagerId = RunId "00000000-0000-0000-0000-000000000007"
              , runManagerParentId = Nothing
              , runManagerHandlers = []
              , runManagerInheritableHandlers = []
              , runManagerTags = ["alpha"]
              , runManagerInheritableTags = ["alpha"]
              , runManagerMetadata = Map.empty
              , runManagerInheritableMetadata = Map.empty
              , runManagerLog = \_ -> pure ()
              }
          child = childManager firstRun (Just "retry:attempt:2")
          childRun =
            RunManager
              { runManagerId = RunId "00000000-0000-0000-0000-000000000008"
              , runManagerParentId = managerParentRunId child
              , runManagerHandlers = managerHandlers child
              , runManagerInheritableHandlers =
                  managerInheritableHandlers child
              , runManagerTags = managerTags child
              , runManagerInheritableTags = managerInheritableTags child
              , runManagerMetadata = managerMetadata child
              , runManagerInheritableMetadata =
                  managerInheritableMetadata child
              , runManagerLog = \_ -> pure ()
              }
          grandchild = childManager childRun Nothing
      managerTags grandchild `shouldBe` ["alpha"]
      managerInheritableTags grandchild `shouldBe` ["alpha"]

  describe "onCustomEvent" $ do
    it "dispatches event1 and event2 with the active run, no tags and no metadata" $ do
      eventsRef <- newIORef []
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          manager =
            (addHandler False (recordingHandler eventsRef) emptyManager)
              { managerParentRunId = Just runId
              }
      onCustomEvent manager "event1" (object ["x" .= (1 :: Int)])
      onCustomEvent manager "event2" (object ["x" .= (1 :: Int)])
      recorded <- reverse <$> readIORef eventsRef
      let customs = [(meta, name, payload) | EvCustom meta name payload <- recorded]
      length customs `shouldBe` 2
      map (\(meta, _, _) -> eventRunId meta) customs
        `shouldBe` [runId, runId]
      map (\(meta, _, _) -> eventTags meta) customs
        `shouldBe` [[], []]
      map (\(meta, _, _) -> eventMetadata meta) customs
        `shouldBe` [Map.empty, Map.empty]
      map (\(_, name, _) -> name) customs
        `shouldBe` ["event1", "event2"]

    it "fails with NoParentRun outside a run and dispatches nothing" $ do
      eventsRef <- newIORef []
      let manager =
            addHandler False (recordingHandler eventsRef) emptyManager
      onCustomEvent manager "event1" (object ["x" .= (1 :: Int)])
        `shouldThrow` (== NoParentRun)
      recorded <- readIORef eventsRef
      length recorded `shouldBe` 0

-- | A handler that appends every event it receives to a reference.
recordingHandler :: IORef [CallbackEvent] -> CallbackHandler
recordingHandler eventsRef =
  CallbackHandler
    { handlerName = "recorder"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \event -> modifyIORef' eventsRef (event :)
    }
