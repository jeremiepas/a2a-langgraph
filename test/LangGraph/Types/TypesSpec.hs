module LangGraph.Types.TypesSpec (spec) where

import Control.Exception (catch, throw)
import Control.Monad (forM_)
import Data.Aeson (decode, toJSON)
import Data.ByteString (empty)
import Data.List (isInfixOf, nub)
import Data.Map (singleton)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import LangGraph.Checkpoint.Serde.Base (SerdeType (..), TypeTag (..), encodeField)
import LangGraph.Checkpoint.Serde.Types ()
import LangGraph.Types
  (ChannelUpdate (ChannelUpdateOverwrite, ChannelUpdateValue),
   Durability (DurabilityAsync, DurabilityExit, DurabilitySync),
   GraphError (GraphRecursionError, GraphInterrupt, InvalidUpdateError, NodeTimeoutError),
   Interrupt (..),
   Overwrite (..),
   RefreshMode (RefreshAuto, RefreshHeartbeat),
   Send (..),
   Goto (GotoNodes, GotoSends),
   ResumeValue (ResumeById, ResumeOne),
   CommandTarget (..),
   Command (..),
   StateUpdate (..),
   StreamMode (StreamCheckpoints, StreamCustom, StreamDebug, StreamMessages, StreamTasks,
     StreamTools, StreamUpdates, StreamValues),
   TimeoutKind (TimeoutRun),
   TimeoutPolicy (..),
   CacheKey (..),
   CachePolicy (..),
   RetryPolicy (..),
   Value,
   defaultDurability,
   mkTimeoutPolicy,
   overwriteUpdate)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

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
    it "decodes a legacy two-field payload as a send without a timeout" $ do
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
