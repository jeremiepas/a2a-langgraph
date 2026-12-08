module LangChain.Core.Callbacks.ManagerSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A handler that ignores chat models sees nothing
-- * A chat model start falls back to an LLM start
-- * A failing handler does not stop the run
-- * A handler marked to raise stops the run
-- * Inheritable and local values stay distinct
-- * A list of inheritable callbacks is copied
-- * A child manager inherits only what is inheritable
-- * The per-run tag is not inherited further
-- * Two message batches give two runs
-- * A given run identifier is used for the first run
-- * A custom event carries the active run
-- * A dispatch outside a run fails
-- * Extra arguments are refused
-- * A normal group ends once
-- * A failing group reports the error
-- * An explicit end is not duplicated

import Control.Exception (SomeException, fromException, throwIO, toException, try)
import Data.Aeson (Value (Null, String), object, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Callbacks.Base
  ( CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , HandlerIgnore (..)
  , LlmResponse (..)
  , RetryState (..)
  , RunId (..)
  , addHandler
  , defaultHandlerIgnore
  , emptyManager
  , noopHandler
  )
import LangChain.Core.Callbacks.Manager
  ( ChainGroup (..)
  , ConfigureOptions (..)
  , GroupOptions (..)
  , RunManager (..)
  , StartOptions (..)
  , agentAction
  , agentFinish
  , chainEnd
  , chainError
  , childManager
  , configureManager
  , defaultStartOptions
  , llmEnd
  , llmError
  , llmNewToken
  , onChatModelStart
  , onChainStart
  , onCustomEvent
  , onCustomEventWith
  , retrieverEnd
  , retrieverError
  , retryEvent
  , sendText
  , toolEnd
  , toolError
  , withChainGroup
  )
import LangChain.Core.Callbacks.TestSupport
  ( recordingHandler
  , runManagerWithHandlers
  )
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , humanMessage
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldNotBe
  , shouldReturn
  , shouldSatisfy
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
            [ [MessageHuman (humanMessage (TextContent "a"))]
            , [MessageHuman (humanMessage (TextContent "b"))]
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
            [ [MessageHuman (humanMessage (TextContent "a"))]
            , [MessageHuman (humanMessage (TextContent "b"))]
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

    it "falls back to an LLM start carrying the prompt Human: hello" $ do
      eventsRef <- newIORef []
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          serialized = object ["id" .= (["chat_model"] :: [String])]
          options = defaultStartOptions {startRunId = Just runId}
          manager =
            addHandler
              False
              (unimplementedChatHandler "fallback" eventsRef)
              emptyManager
          batches = [[MessageHuman (humanMessage (TextContent "hello"))]]
      runs <-
        onChatModelStart
          manager
          options
          serialized
          batches
          [["Human: hello"]]
      recorded <- reverse <$> readIORef eventsRef
      map runManagerId runs `shouldBe` [runId]
      case recorded of
        [EvLlmStart meta serialized' prompts] -> do
          eventRunId meta `shouldBe` runId
          serialized' `shouldBe` serialized
          prompts `shouldBe` ["Human: hello"]
        _ -> expectationFailure "expected one LLM start fallback"

  describe "handler failures" $ do
    it "reports a failing handler through managerLog and still delivers the event to the next handler" $ do
      logsRef <- newIORef []
      eventsRef <- newIORef []
      let failing = raisingHandler "failing"
          receiving = (recordingHandler eventsRef) {handlerName = "receiving"}
          manager =
            (addHandler False receiving (addHandler False failing emptyManager))
              { managerLog = \message -> modifyIORef' logsRef (message :)
              }
      _ <-
        onChainStart
          manager
          defaultStartOptions
          (object ["id" .= (["chain"] :: [String])])
          Null
      logs <- readIORef logsRef
      length logs `shouldBe` 1
      Text.concat logs `shouldSatisfy` Text.isInfixOf "failing"
      received <- reverse <$> readIORef eventsRef
      map eventTag received `shouldBe` ["chainStart"]

    it "rethrows the failure of a handler marked to raise" $ do
      let failing = (raisingHandler "failing") {handlerRaiseError = True}
          manager = addHandler False failing emptyManager
      onChainStart
        manager
        defaultStartOptions
        (object ["id" .= (["chain"] :: [String])])
        Null
        `shouldThrow` (== userError "boom")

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
    it "dispatches event1 and event2 with run identifier 00000000-0000-0000-0000-000000000007, no tags and no metadata" $ do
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

    it "refuses an extra dispatch argument with ExtraDispatchArgument" $ do
      eventsRef <- newIORef []
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          manager =
            (addHandler False (recordingHandler eventsRef) emptyManager)
              { managerParentRunId = Just runId
              }
      onCustomEventWith
        manager
        "event1"
        (object ["x" .= (1 :: Int)])
        (Map.fromList [("extra", String "value")])
        `shouldThrow` (== ExtraDispatchArgument)
      recorded <- readIORef eventsRef
      length recorded `shouldBe` 0

  describe "withChainGroup" $ do
    it "dispatches one chain start and one chain end for a normal group" $ do
      eventsRef <- newIORef []
      let manager = addHandler False (recordingHandler eventsRef) emptyManager
          inputs = object ["input" .= ("Foo" :: String)]
          options =
            GroupOptions
              { groupInputs = inputs
              , groupTags = []
              , groupMetadata = Map.empty
              , groupRunId = Nothing
              }
      groupId <-
        withChainGroup manager "test" options $ \group -> do
          managerParentRunId (groupManager group)
            `shouldBe` Just (runManagerId (groupRun group))
          pure (runManagerId (groupRun group))
      recorded <- reverse <$> readIORef eventsRef
      case recorded of
        [EvChainStart meta serialized receivedInputs, EvChainEnd endMeta outputs] -> do
          eventRunId meta `shouldBe` groupId
          serialized `shouldBe` object ["name" .= ("test" :: String)]
          receivedInputs `shouldBe` inputs
          eventRunId endMeta `shouldBe` groupId
          outputs `shouldBe` object []
        _ -> expectationFailure "expected one chain start and one chain end"

    it "dispatches one chain error and no chain end for a failing group" $ do
      eventsRef <- newIORef []
      let manager = addHandler False (recordingHandler eventsRef) emptyManager
          options =
            GroupOptions
              { groupInputs = object ["input" .= ("Foo" :: String)]
              , groupTags = []
              , groupMetadata = Map.empty
              , groupRunId = Nothing
              }
      outcome <-
        try
          ( withChainGroup manager "test" options $ \_ ->
              throwIO (userError "boom")
          ) ::
          IO (Either SomeException ())
      case outcome of
        Left failure -> fromException failure `shouldBe` Just (userError "boom")
        Right () -> expectationFailure "expected the body failure to be re-raised"
      recorded <- reverse <$> readIORef eventsRef
      case recorded of
        [EvChainStart meta _ _, EvChainError endMeta failure] -> do
          eventRunId meta `shouldBe` eventRunId endMeta
          fromException failure `shouldBe` Just (userError "boom")
        _ -> expectationFailure "expected one chain start and one chain error"

    it "does not duplicate the end when the body ends the group" $ do
      eventsRef <- newIORef []
      let manager = addHandler False (recordingHandler eventsRef) emptyManager
          options =
            GroupOptions
              { groupInputs = object ["input" .= ("Foo" :: String)]
              , groupTags = []
              , groupMetadata = Map.empty
              , groupRunId = Nothing
              }
          explicitOutput = object ["result" .= (1 :: Int)]
      withChainGroup manager "test" options $ \group -> do
        groupEnd group explicitOutput
        groupEnded group `shouldReturn` True
      recorded <- reverse <$> readIORef eventsRef
      let ends = [outputs | EvChainEnd _ outputs <- recorded]
          errors = [() | EvChainError {} <- recorded]
      ends `shouldBe` [explicitOutput]
      length errors `shouldBe` 0

  describe "run events" $ do
    it "does not deliver a chat model start to a handler that ignores chat models" $ do
      ignoredRef <- newIORef []
      receivedRef <- newIORef []
      let ignoring =
            (recordingHandler ignoredRef)
              { handlerName = "ignoring"
              , handlerIgnore = defaultHandlerIgnore {ignoreChatModel = True}
              }
          receiving = (recordingHandler receivedRef) {handlerName = "receiving"}
          manager =
            addHandler False ignoring (addHandler False receiving emptyManager)
          batches = [[MessageHuman (humanMessage (TextContent "hello"))]]
      _ <-
        onChatModelStart
          manager
          defaultStartOptions
          (object ["id" .= (["chat_model"] :: [String])])
          batches
          [["Human: hello"]]
      ignored <- readIORef ignoredRef
      received <- reverse <$> readIORef receivedRef
      length ignored `shouldBe` 0
      map eventTag received `shouldBe` ["chatModelStart"]
      case received of
        [EvChatModelStart _ _ receivedBatches _ _ _ _] ->
          receivedBatches `shouldBe` batches
        _ -> expectationFailure "expected one chat model start"

    it "does not deliver a chain end to a handler that ignores chains" $ do
      eventsRef <- newIORef []
      let run =
            runManagerWithHandlers
              [ (recordingHandler eventsRef)
                  { handlerIgnore = defaultHandlerIgnore {ignoreChain = True}
                  }
              ]
      chainEnd run (object ["result" .= (1 :: Int)])
      recorded <- readIORef eventsRef
      length recorded `shouldBe` 0

    it "dispatches every run event to the handlers of the run" $ do
      eventsRef <- newIORef []
      let failure = toException (userError "boom") :: SomeException
          run = runManagerWithHandlers [recordingHandler eventsRef]
      llmNewToken run "tok" Nothing
      llmEnd run (LlmResponse [] Nothing Null)
      llmError run failure Nothing
      chainEnd run (object ["result" .= (1 :: Int)])
      chainError run failure
      agentAction run (object ["tool" .= ("search" :: String)])
      agentFinish run (object ["output" .= ("done" :: String)])
      toolEnd run (object ["result" .= (2 :: Int)])
      toolError run failure
      retrieverEnd run []
      retrieverError run failure
      sendText run "text"
      retryEvent run (RetryState 2 (Just failure) 1.5)
      recorded <- reverse <$> readIORef eventsRef
      map eventTag recorded
        `shouldBe` [ "llmNewToken"
                   , "llmEnd"
                   , "llmError"
                   , "chainEnd"
                   , "chainError"
                   , "agentAction"
                   , "agentFinish"
                   , "toolEnd"
                   , "toolError"
                   , "retrieverEnd"
                   , "retrieverError"
                   , "sendText"
                   , "retry"
                   ]

-- | A short name for the constructor of a callback event.
eventTag :: CallbackEvent -> String
eventTag = \case
  EvLlmStart {} -> "llmStart"
  EvChatModelStart {} -> "chatModelStart"
  EvLlmNewToken {} -> "llmNewToken"
  EvLlmEnd {} -> "llmEnd"
  EvLlmError {} -> "llmError"
  EvChainStart {} -> "chainStart"
  EvChainEnd {} -> "chainEnd"
  EvChainError {} -> "chainError"
  EvToolStart {} -> "toolStart"
  EvToolEnd {} -> "toolEnd"
  EvToolError {} -> "toolError"
  EvRetrieverStart {} -> "retrieverStart"
  EvRetrieverEnd {} -> "retrieverEnd"
  EvRetrieverError {} -> "retrieverError"
  EvRetry {} -> "retry"
  EvText {} -> "sendText"
  EvAgentAction {} -> "agentAction"
  EvAgentFinish {} -> "agentFinish"
  EvCustom {} -> "custom"

-- | A handler that does not implement the chat model start and records every
-- other event it receives.
unimplementedChatHandler :: Text -> IORef [CallbackEvent] -> CallbackHandler
unimplementedChatHandler name eventsRef =
  CallbackHandler
    { handlerName = name
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \case
        EvChatModelStart {} -> throwIO (EventNotImplemented name)
        event -> modifyIORef' eventsRef (event :)
    }

-- | A handler that fails on every event.
raisingHandler :: Text -> CallbackHandler
raisingHandler name =
  CallbackHandler
    { handlerName = name
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \_ -> throwIO (userError "boom")
    }
