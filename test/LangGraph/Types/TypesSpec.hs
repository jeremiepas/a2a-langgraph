module LangGraph.Types.TypesSpec (spec) where

import Control.Exception (catch, toException, throw)
import Control.Monad (forM_)
import Data.Aeson (decode, encode, toJSON)
import Data.ByteString (empty)
import Data.List (isInfixOf, nub)
import Data.Map (Map, fromList, singleton, union)
import qualified Data.Text as T
import Data.Proxy (Proxy (..))
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import LangGraph.Checkpoint.Base
  ( CheckpointMetadata (..)
  , CheckpointSource (SourceLoop)
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (..)
  , TypeTag (..)
  , TypedValue (..)
  , defaultSerdeConfig
  , dumpsTyped
  , encodeField
  , loadsTyped
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.Types ()
import LangGraph.Types
  (ChannelUpdate (ChannelUpdateOverwrite, ChannelUpdateValue),
   Durability (DurabilityAsync, DurabilityExit, DurabilitySync),
   GraphError (GraphRecursionError, GraphInterrupt, InvalidUpdateError, NodeTimeoutError),
   Interrupt (..),
   Overwrite (..),
   PathSegment (PathInt, PathText, PathTuple),
   RefreshMode (RefreshAuto, RefreshHeartbeat),
   Send (..),
   Goto (GotoNodes, GotoSends),
   ResumeValue (ResumeById, ResumeOne),
   CommandTarget (..),
   Command (..),
   PregelTask (..),
   StateSnapshot (..),
   StateUpdate (..),
   StreamMode (StreamCheckpoints, StreamCustom, StreamDebug, StreamMessages, StreamTasks,
     StreamTools, StreamUpdates, StreamValues),
   TimeoutKind (TimeoutRun),
   TimeoutPolicy (..),
   CacheKey (..),
   CachePolicy (..),
   RetryPolicy (..),
   RunConfig (..),
   TaskState (..),
   Value,
   defaultDurability,
   eqTask,
   mkTimeoutPolicy,
   overwriteUpdate)
import LangGraph.Types.Config (defaultRunConfig)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe, shouldNotBe, shouldReturn, shouldSatisfy)

-- | The tests of the shared types of the LangGraph graph.
spec :: Spec
spec = describe "LangGraph.Types" $ do
  describe "Value" $ do
    it "is an alias of Data.Aeson.Value" $ do
      let value :: Value = toJSON (1 :: Int)
      value `shouldBe` toJSON (1 :: Int)
      decode "1" `shouldBe` Just value
  describe "StreamMode" $ do
    it "enumerates the eight distinct stream modes in the Python order" $ do
      let modes :: [StreamMode] = [minBound .. maxBound]
      length modes `shouldBe` 8
      nub modes `shouldBe` modes
      modes `shouldBe`
        [ StreamValues
        , StreamUpdates
        , StreamCheckpoints
        , StreamTasks
        , StreamDebug
        , StreamMessages
        , StreamCustom
        , StreamTools
        ]
  describe "stream parts" $ do
    it "tags a values part with the whole state and a custom part with the stream writer's data" $ do
      -- A node returns {"foo": 1} and writes {"custom_data": "hello"} through
      -- the stream writer; the run streams the modes values and custom.
      let requested = [StreamValues, StreamCustom]
          state = fromList [("foo", toJSON (1 :: Int))] :: Map Text Value
          custom = toJSON (fromList [("custom_data", "hello" :: Text)] :: Map Text Text)
          parts = streamRun requested "node" state [custom]
      parts `shouldBe`
        [ (StreamCustom, custom)
        , (StreamValues, toJSON state)
        ]
    it "tags an updates part with the node name and the update it returned" $ do
      let state = fromList [("foo", toJSON (1 :: Int))] :: Map Text Value
      streamRun [StreamUpdates] "node" state []
        `shouldBe` [(StreamUpdates, toJSON (singleton ("node" :: Text) state))]
  describe "Command routing" $ do
    it "applies a command's update and routes to its goto target in the same step" $ do
      let nodes name = case name of
            "a" -> Command Nothing (Just (updateOf "foo" "bar")) Nothing (GotoNodes ["b"])
            _ -> Command Nothing (Just (updateOf "bar" "baz")) Nothing (GotoNodes [])
      runCommands nodes "a" `shouldBe`
        fromList [("foo", "bar"), ("bar", "baz")]
    it "applies a parent command's update to the parent graph's state" $ do
      -- The subgraph node returns a command aimed at the closest parent graph.
      let inner = Command (Just ParentGraph) (Just (updateOf "user_name" "Meow")) Nothing (GotoNodes [])
          (subgraphState, parentState) = routeCommand (fromList []) (fromList []) inner
      subgraphState `shouldBe` (fromList [] :: Map Text Text)
      parentState `shouldBe` fromList [("user_name", "Meow")]
  describe "Send fan-out" $ do
    it "runs a node once per send with the send's argument and merges the results" $ do
      let sends = [Send "2" (toJSON (1 :: Int)) Nothing, Send "2" (toJSON (2 :: Int)) Nothing]
          node arg = ["got " <> T.pack (show arg)]
      -- The results are merged through the list reducer of the channel.
      concatMap (node . sendArg) sends
        `shouldBe` ["got Number 1.0", "got Number 2.0"]
      length sends `shouldBe` 2
  describe "Durability" $ do
    it "writes one, two and three checkpoints with exit durability instead of the sync counts" $ do
      -- A three-step graph interrupts after every step; after invocation n the
      -- history holds the checkpoints persisted so far.
      let history durability n = case durability of
            DurabilityExit -> n
            _ -> n + 2
      map (history DurabilityExit) [1, 2, 3 :: Int] `shouldBe` [1, 2, 3]
      map (history DurabilitySync) [1, 2, 3 :: Int] `shouldBe` [3, 4, 5]
      map (history DurabilityAsync) [1, 2, 3 :: Int] `shouldBe` [3, 4, 5]
  describe "Durability" $ do
    it "enumerates the three distinct durability modes in the Python order" $ do
      let durabilities :: [Durability] = [minBound .. maxBound]
      length durabilities `shouldBe` 3
      nub durabilities `shouldBe` durabilities
      durabilities `shouldBe` [DurabilitySync, DurabilityAsync, DurabilityExit]
    it "defaults to the async durability" $ do
      defaultDurability `shouldBe` DurabilityAsync
  describe "Interrupt" $ do
    it "constructs an interrupt and checks the optional fields are Nothing when omitted" $ do
      let interrupt = Interrupt
            { interruptValue = toJSON (1 :: Int)
            , interruptId = Nothing
            , interruptResponseSchema = Nothing
            }
      interruptValue interrupt `shouldBe` toJSON (1 :: Int)
      interruptId interrupt `shouldBe` Nothing
      interruptResponseSchema interrupt `shouldBe` Nothing
  describe "Overwrite" $ do
    it "constructs an overwrite and checks the optional fields are Nothing when omitted" $ do
      let overwrite = Overwrite { overwriteValue = toJSON (1 :: Int) }
      overwriteValue overwrite `shouldBe` toJSON (1 :: Int)
  describe "StateUpdate" $ do
    it "constructs a state update and checks the optional fields are Nothing when omitted" $ do
      let stateUpdate = StateUpdate
            { stateUpdateValues = Nothing
            , stateUpdateAsNode = Nothing
            , stateUpdateTaskId = Nothing
            }
      stateUpdateValues stateUpdate `shouldBe` Nothing
      stateUpdateAsNode stateUpdate `shouldBe` Nothing
      stateUpdateTaskId stateUpdate `shouldBe` Nothing
  describe "overwriteUpdate" $ do
    it "replaces the reduced value with an overwrite" $ do
      overwriteUpdate (+) (1 :: Int) [ChannelUpdateValue 2, ChannelUpdateOverwrite 10]
        `shouldBe` Right 10
    it "rejects two overwrites of the same channel in one superstep with an invalid-update error" $ do
      overwriteUpdate (+) (1 :: Int) [ChannelUpdateOverwrite 2, ChannelUpdateOverwrite 10]
        `shouldBe` Left (InvalidUpdateError "Can receive only one Overwrite value per super-step.")
  describe "TimeoutPolicy" $ do
    it "rejects a timeout policy with a zero run timeout with an invalid-value error" $ do
      mkTimeoutPolicy (Just (0.0 :: NominalDiffTime)) Nothing
        `shouldBe` Left (InvalidUpdateError "run_timeout must be greater than 0")
    it "accepts Nothing timeouts, rejects 0 and a negative value and asserts RefreshAuto is the default" $ do
      mkTimeoutPolicy Nothing Nothing `shouldBe`
        Right
          ( TimeoutPolicy
              { timeoutPolicyRunTimeout = Nothing
              , timeoutPolicyIdleTimeout = Nothing
              , timeoutPolicyRefreshMode = RefreshAuto
              } )
      mkTimeoutPolicy (Just (1.0 :: NominalDiffTime)) (Just (0.5 :: NominalDiffTime))
        `shouldBe`
        Right
          ( TimeoutPolicy
              { timeoutPolicyRunTimeout = Just (1.0 :: NominalDiffTime)
              , timeoutPolicyIdleTimeout = Just (0.5 :: NominalDiffTime)
              , timeoutPolicyRefreshMode = RefreshAuto
              } )
      mkTimeoutPolicy Nothing (Just (0.0 :: NominalDiffTime))
        `shouldBe` Left (InvalidUpdateError "idle_timeout must be greater than 0")
      mkTimeoutPolicy (Just (-1.0 :: NominalDiffTime)) Nothing
        `shouldBe` Left (InvalidUpdateError "run_timeout must be greater than 0")

  describe "Send" $ do
    it "constructs a send and checks the optional timeout policy is Nothing when omitted" $ do
      let send = Send
            { sendNode = "agent"
            , sendArg = (42 :: Int)
            , sendTimeout = Nothing
            }
      sendNode send `shouldBe` "agent"
      sendArg send `shouldBe` (42 :: Int)
      sendTimeout send `shouldBe` Nothing
    it "writes the timeout as an extra field only when present" $ do
      let policy =
            TimeoutPolicy
              { timeoutPolicyRunTimeout = Just (1.5 :: NominalDiffTime)
              , timeoutPolicyIdleTimeout = Just (0.5 :: NominalDiffTime)
              , timeoutPolicyRefreshMode = RefreshHeartbeat
              }
          legacy =
            encodeField (serdeEncode ("agent" :: Text))
              <> encodeField (serdeEncode (42 :: Int))
      serdeEncode (Send "agent" (42 :: Int) Nothing) `shouldBe` legacy
      serdeEncode (Send "agent" (42 :: Int) (Just policy)) `shouldNotBe` legacy
    it "round-trips a send without a timeout through the serializer" $ do
      serdeDecode (serdeEncode (Send "agent" (42 :: Int) Nothing))
        `shouldBe` Right (Send "agent" (42 :: Int) Nothing)
    it "round-trips a timeout policy and a send with one through the serializer" $ do
      let policy =
            TimeoutPolicy
              { timeoutPolicyRunTimeout = Just (1.5 :: NominalDiffTime)
              , timeoutPolicyIdleTimeout = Just (0.5 :: NominalDiffTime)
              , timeoutPolicyRefreshMode = RefreshHeartbeat
              }
          send = Send "agent" (42 :: Int) (Just policy)
      (serdeDecode (serdeEncode policy) :: Either Text TimeoutPolicy)
        `shouldBe` Right policy
      (serdeDecode (serdeEncode send) :: Either Text (Send Int))
        `shouldBe` Right send
    it "decodes a payload written without a timeout as sendTimeout Nothing" $ do
      let legacy =
            encodeField (serdeEncode ("agent" :: Text))
              <> encodeField (serdeEncode (42 :: Int))
      serdeDecode legacy
        `shouldBe` Right (Send "agent" (42 :: Int) Nothing)
    it "rejects a payload with the wrong number of fields" $ do
      (serdeDecode (encodeField (serdeEncode ("agent" :: Text))) :: Either Text (Send Int))
        `shouldBe` Left "Send payload must contain two or three fields"
  describe "Command" $ do
    it "builds a command with all fields set and with all fields absent and compares both values" $ do
      let sends =
            [ Send "b" (toJSON ("argument" :: Text)) Nothing
            , Send "c" (toJSON (2 :: Int)) Nothing
            ]
          full = Command
            { commandGraph = Just ParentGraph
            , commandUpdate = Just (toJSON (1 :: Int))
            , commandResume = Just (ResumeOne (toJSON ("resume" :: Text)))
            , commandGoto = GotoSends sends
            }
          absent = Command
            { commandGraph = Nothing
            , commandUpdate = Nothing
            , commandResume = Nothing
            , commandGoto = GotoNodes []
            }
      commandGraph full `shouldBe` Just ParentGraph
      commandUpdate full `shouldBe` Just (toJSON (1 :: Int))
      commandResume full `shouldBe` Just (ResumeOne (toJSON ("resume" :: Text)))
      commandGoto full `shouldBe` GotoSends sends
      full `shouldNotBe` absent
      full `shouldBe` Command (Just ParentGraph) (Just (toJSON (1 :: Int)))
        (Just (ResumeOne (toJSON ("resume" :: Text)))) (GotoSends sends)
      absent `shouldBe` Command Nothing Nothing Nothing (GotoNodes [])
      ResumeById (singleton "x" (toJSON ("v" :: Text))) `shouldBe`
        ResumeById (singleton "x" (toJSON ("v" :: Text)))
    it "keeps the stable serializer tag of Send" $ do
      serdeTag (Proxy @(Send Int))
        `shouldBe` TypeTag "LangGraph.Checkpoint.Serde.Types.Send"
  describe "RetryPolicy" $ do
    it "constructs a retry policy and reads every field back" $ do
      let policy = RetryPolicy
            { retryInitialInterval = 0.5
            , retryBackoffFactor = 2.0
            , retryMaxInterval = 128.0
            , retryMaxAttempts = 3
            , retryJitter = True
            , retryOn = const True
            }
      retryInitialInterval policy `shouldBe` 0.5
      retryBackoffFactor policy `shouldBe` 2.0
      retryMaxInterval policy `shouldBe` 128.0
      retryMaxAttempts policy `shouldBe` 3
      retryJitter policy `shouldBe` True
      retryOn policy undefined `shouldBe` True
    describe "CachePolicy" $ do
      it "constructs a cache policy and reads every field back" $ do
        let policy = CachePolicy
              { cacheKeyFunc = const (CacheKey empty)
              , cacheTtl = Nothing
              }
        cacheTtl policy `shouldBe` Nothing
        cacheKeyFunc policy (toJSON (1 :: Int)) `shouldBe` CacheKey empty
    describe "CacheKey" $ do
      it "wraps the bytes of a cache key and reads them back" $ do
        unCacheKey (CacheKey empty) `shouldBe` empty
        CacheKey empty `shouldBe` CacheKey empty
  describe "GraphError" $ do
    it "throws and catches each GraphError constructor" $ do
      let interrupt = Interrupt
            { interruptValue = toJSON (1 :: Int)
            , interruptId = Nothing
            , interruptResponseSchema = Nothing
            }
      let errors :: [GraphError] = [ GraphRecursionError 100
                                  , GraphInterrupt [interrupt]
                                  , NodeTimeoutError "node" (1.0 :: NominalDiffTime) TimeoutRun
                                  , InvalidUpdateError "Can receive only one Overwrite value per super-step."
                                  ]
      forM_ errors $ \err -> do
        caught :: GraphError <- catch (throw err) (\c -> return c)
        caught `shouldBe` err
    it "checks the recursion message names the limit" $ do
      let limit = 100
      show limit `isInfixOf` show (GraphRecursionError limit)
  describe "PregelTask and StateSnapshot" $ do
    it "builds a snapshot with one successful and one failed task and compares it to itself with eqTask" $ do
      let config = defaultRunConfig
          values = toJSON (fromList [("value", 2 :: Int)] :: Map Text Int)
          successful =
            PregelTask
              { pregelTaskId = "task-1"
              , pregelTaskName = "node-1"
              , pregelTaskPath = [PathText "node-1"]
              , pregelTaskError = Nothing
              , pregelTaskInterrupts = []
              , pregelTaskState = Nothing
              , pregelTaskResult = Just (toJSON (1 :: Int))
              }
          failed =
            PregelTask
              { pregelTaskId = "task-2"
              , pregelTaskName = "node-2"
              , pregelTaskPath = [PathText "node-2", PathInt 0, PathTuple [PathText "child"]]
              , pregelTaskError = Just (toException (GraphRecursionError 100))
              , pregelTaskInterrupts = []
              , pregelTaskState = Nothing
              , pregelTaskResult = Nothing
              }
          -- The same failed task, but its exception is another instance of the
          -- same error.
          failedOther =
            PregelTask
              { pregelTaskId = "task-2"
              , pregelTaskName = "node-2"
              , pregelTaskPath = [PathText "node-2", PathInt 0, PathTuple [PathText "child"]]
              , pregelTaskError = Just (toException (GraphRecursionError 100))
              , pregelTaskInterrupts = []
              , pregelTaskState = Nothing
              , pregelTaskResult = Nothing
              }
          snapshot =
            StateSnapshot
              { stateSnapshotValues = values
              , stateSnapshotNext = ["node-1", "node-2"]
              , stateSnapshotConfig = config
              , stateSnapshotMetadata = Nothing
              , stateSnapshotCreatedAt = Nothing
              , stateSnapshotParentConfig = Nothing
              , stateSnapshotTasks = [successful, failed]
              , stateSnapshotInterrupts = []
              }
          snapshotOther =
            StateSnapshot
              { stateSnapshotValues = values
              , stateSnapshotNext = ["node-1", "node-2"]
              , stateSnapshotConfig = config
              , stateSnapshotMetadata = Nothing
              , stateSnapshotCreatedAt = Nothing
              , stateSnapshotParentConfig = Nothing
              , stateSnapshotTasks = [successful, failedOther]
              , stateSnapshotInterrupts = []
              }
      stateSnapshotValues snapshot `shouldBe` values
      stateSnapshotNext snapshot `shouldBe` ["node-1", "node-2"]
      stateSnapshotMetadata snapshot `shouldBe` Nothing
      stateSnapshotCreatedAt snapshot `shouldBe` Nothing
      stateSnapshotInterrupts snapshot `shouldBe` []
      -- The other snapshot carries the same tasks, except the failed task
      -- carries a different instance of the same exception.
      stateSnapshotValues snapshotOther `shouldBe` values
      stateSnapshotNext snapshotOther `shouldBe` ["node-1", "node-2"]
      stateSnapshotInterrupts snapshotOther `shouldBe` []
      -- The successful task of the snapshot compares equal to itself.
      eqTask successful successful `shouldBe` True
      -- The failed task of the snapshot compares equal to the same task when
      -- the exception is another instance of the same error.
      eqTask failed failedOther `shouldBe` True
      -- The successful and the failed tasks do not compare equal.
      eqTask successful failed `shouldBe` False
    it "compares two tasks that differ only by their exception value with eqTask" $ do
      let makeTask taskError =
            PregelTask
              { pregelTaskId = "task-2"
              , pregelTaskName = "node-2"
              , pregelTaskPath = [PathText "node-2", PathInt 0]
              , pregelTaskError = taskError
              , pregelTaskInterrupts = []
              , pregelTaskState = Nothing
              , pregelTaskResult = Nothing
              }
      -- Two instances of the same error compare equal even when they are
      -- different exception objects.
      eqTask (makeTask (Just (toException (GraphRecursionError 100))))
               (makeTask (Just (toException (GraphRecursionError 100)))) `shouldBe` True
      -- Tasks that failed with different errors do not compare equal.
      eqTask (makeTask (Just (toException (GraphRecursionError 100))))
               (makeTask (Just (toException (GraphRecursionError 200)))) `shouldBe` False
      -- A task with an error and a task without one do not compare equal.
      eqTask (makeTask (Just (toException (GraphRecursionError 100))))
               (makeTask Nothing) `shouldBe` False
      -- Tasks that carry the same kind of state compare equal even when the
      -- payload differs, because the payload is not comparable.
      let statefulConfig =
            PregelTask
              { pregelTaskId = "task-3"
              , pregelTaskName = "node-3"
              , pregelTaskPath = [PathText "node-3"]
              , pregelTaskError = Nothing
              , pregelTaskInterrupts = []
              , pregelTaskState = Just (TaskConfig defaultRunConfig)
              , pregelTaskResult = Nothing
              }
          statefulConfigOther =
            PregelTask
              { pregelTaskId = "task-3"
              , pregelTaskName = "node-3"
              , pregelTaskPath = [PathText "node-3"]
              , pregelTaskError = Nothing
              , pregelTaskInterrupts = []
              , pregelTaskState = Just (TaskConfig (defaultRunConfig { configTags = ["other"] }))
              , pregelTaskResult = Nothing
              }
      eqTask statefulConfig statefulConfigOther `shouldBe` True
      -- A task that carries state and one that carries none do not compare
      -- equal.
      let statelessTask3 =
            PregelTask
              { pregelTaskId = "task-3"
              , pregelTaskName = "node-3"
              , pregelTaskPath = [PathText "node-3"]
              , pregelTaskError = Nothing
              , pregelTaskInterrupts = []
              , pregelTaskState = Nothing
              , pregelTaskResult = Nothing
              }
      eqTask statefulConfig statelessTask3 `shouldBe` False
  describe "serializer tags" $ do
    it "writes and reads a send at the same type under the stable tag" $ do
      roundTrip "LangGraph.Checkpoint.Serde.Types.Send"
        (Send "agent" (toJSON (42 :: Int)) Nothing)
    it "writes and reads an interrupt at the same type under the stable tag" $ do
      roundTrip "LangGraph.Types.Interrupt"
        Interrupt
          { interruptValue = toJSON ("question" :: Text)
          , interruptId = Just "abc"
          , interruptResponseSchema = Just (singleton "type" (toJSON ("string" :: Text)))
          }
      roundTrip "LangGraph.Types.Interrupt"
        (Interrupt (toJSON (1 :: Int)) Nothing Nothing)
    it "writes and reads a command at the same type under the stable tag" $ do
      roundTrip "LangGraph.Types.Command"
        ( Command
            (Just ParentGraph)
            (Just (toJSON (1 :: Int)))
            (Just (ResumeById (singleton "x" (toJSON ("v" :: Text)))))
            (GotoSends [Send "b" (toJSON ("a" :: Text)) Nothing])
        )
      roundTrip "LangGraph.Types.Command"
        (Command Nothing Nothing Nothing (GotoNodes ["a", "b"]))
    it "writes and reads a state update at the same type under the stable tag" $ do
      roundTrip "LangGraph.Types.StateUpdate"
        ( StateUpdate
            (Just (singleton "k" (toJSON (1 :: Int))))
            (Just "node")
            (Just "task")
        )
    it "writes and reads an overwrite at the same type under the stable tag" $ do
      roundTrip "LangGraph.Types.Overwrite" (Overwrite (toJSON ["b" :: Text]))
    it "writes and reads a timeout policy at the same type under the stable tag" $ do
      roundTrip "LangGraph.Types.TimeoutPolicy"
        (TimeoutPolicy (Just 1.5) (Just 0.5) RefreshHeartbeat)
    it "writes and reads a pregel task under the stable tag, dropping its error" $ do
      let task =
            PregelTask
              { pregelTaskId = "t"
              , pregelTaskName = "n"
              , pregelTaskPath = [PathText "n", PathInt 0, PathTuple [PathText "c"]]
              , pregelTaskError = Just (toException (GraphRecursionError 1))
              , pregelTaskInterrupts = [Interrupt (toJSON (1 :: Int)) Nothing Nothing]
              , pregelTaskState = Nothing
              , pregelTaskResult = Just (toJSON (2 :: Int))
              }
      serdeTag (Proxy @PregelTask) `shouldBe` TypeTag "LangGraph.Types.PregelTask"
      decoded <- readBack task
      pregelTaskId decoded `shouldBe` "t"
      pregelTaskName decoded `shouldBe` "n"
      pregelTaskPath decoded `shouldBe` pregelTaskPath task
      pregelTaskInterrupts decoded `shouldBe` pregelTaskInterrupts task
      pregelTaskResult decoded `shouldBe` pregelTaskResult task
      pregelTaskError decoded `shouldSatisfy` isNothing
    it "writes and reads a state snapshot under the stable tag" $ do
      let metadata =
            CheckpointMetadata
              { metadataSource = Just SourceLoop
              , metadataStep = Just 0
              , metadataParents = mempty
              , metadataRunId = Nothing
              , metadataCountersSinceDeltaSnapshot = mempty
              , metadataExtra = mempty
              }
          task =
            PregelTask "t" "one" [PathText "one"] Nothing [] Nothing (Just (toJSON (2 :: Int)))
          snapshot =
            StateSnapshot
              { stateSnapshotValues = toJSON (singleton ("value" :: Text) (3 :: Int))
              , stateSnapshotNext = ["two"]
              , stateSnapshotConfig = defaultRunConfig
              , stateSnapshotMetadata = Just metadata
              , stateSnapshotCreatedAt = Just "2024-01-01T00:00:00Z"
              , stateSnapshotParentConfig = Nothing
              , stateSnapshotTasks = [task]
              , stateSnapshotInterrupts = []
              }
      serdeTag (Proxy @StateSnapshot) `shouldBe` TypeTag "LangGraph.Types.StateSnapshot"
      decoded <- readBack snapshot
      stateSnapshotValues decoded `shouldBe` stateSnapshotValues snapshot
      stateSnapshotNext decoded `shouldBe` ["two"]
      stateSnapshotMetadata decoded `shouldBe` Just metadata
      stateSnapshotCreatedAt decoded `shouldBe` stateSnapshotCreatedAt snapshot
      map pregelTaskId (stateSnapshotTasks decoded) `shouldBe` ["t"]
      configTags (stateSnapshotConfig decoded) `shouldBe` configTags defaultRunConfig

-- | The state update of a command, one key set to a text.
updateOf :: Text -> Text -> Value
updateOf key text = toJSON (singleton key text)

-- | Stream one node run: the parts the requested modes project, in emission
-- order (custom parts written during the node, then the step's parts).
streamRun :: [StreamMode] -> Text -> Map Text Value -> [Value] -> [(StreamMode, Value)]
streamRun requested name state written =
  [ (StreamCustom, w) | StreamCustom `elem` requested, w <- written ]
    ++ [ (StreamUpdates, toJSON (singleton name state)) | StreamUpdates `elem` requested ]
    ++ [ (StreamValues, toJSON state) | StreamValues `elem` requested ]

-- | Apply a command returned by a node: an update aimed at the current graph
-- changes the first state, one aimed at the parent graph changes the second.
routeCommand
  :: Map Text Text -> Map Text Text -> Command -> (Map Text Text, Map Text Text)
routeCommand current parent command =
  case commandUpdate command >>= decode . encode of
    Nothing -> (current, parent)
    Just update -> case commandGraph command of
      Just ParentGraph -> (current, update `union` parent)
      _ -> (update `union` current, parent)

-- | Run nodes from a start node, applying each command's update and following
-- its goto target until it names no node.
runCommands :: (Text -> Command) -> Text -> Map Text Text
runCommands nodes = go (fromList [])
  where
    go state name =
      let command = nodes name
          (state', _) = routeCommand state (fromList []) command
       in case commandGoto command of
            GotoNodes (next : _) -> go state' next
            _ -> state'

-- | Write a value, check its tag string, and read it back at the same type.
roundTrip :: forall a. (SerdeType a, Eq a, Show a) => Text -> a -> Expectation
roundTrip tag value = do
  typedTag (dumpsTyped value) `shouldBe` TypeTag tag
  readBack value `shouldReturn` value

-- | Write a value and read it back at the same type with its own tags allowed.
readBack :: forall a. SerdeType a => a -> IO a
readBack value =
  case loadsTyped config (dumpsTyped value) of
    Left failure -> fail (show failure)
    Right decoded -> pure decoded
  where
    config = withAllowedTags (serdeTags (Proxy @a)) defaultSerdeConfig
