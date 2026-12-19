{-# LANGUAGE TypeFamilies #-}

module LangGraph.Pregel.AlgoSpec (spec) where

import Control.Exception (SomeException, throwIO, try)
import LangGraph.Channels.Base qualified as B
import Data.Aeson qualified as Aeson
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Cache.Base (Cache (..), Namespace (..))
import LangGraph.Cache.Key (defaultCacheKey)
import LangGraph.Channels.Base (channelRead, channelStored)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Channels.LastValue (LastValueAfterFinish, newLastValueAfterFinish)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig, dumpsTyped, loadsTyped)
import LangGraph.Channels.BinaryOperatorAggregate (newBinaryOperatorAggregate)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Checkpoint.Base (ChannelVersion (..), PendingWrite (..))
import LangGraph.Pregel.Constants (nullTaskId)
import LangGraph.Errors (LangGraphError (EmptyChannel))
import LangGraph.Managed.Base (ManagedValueSpec (..))
import LangGraph.Pregel.Algo
import LangGraph.Pregel.IO (ChannelSelector (..), ChannelValues (..))
import LangGraph.Scratchpad (newScratchpad)
import LangGraph.Retry
  ( NodeConnectionError (..)
  , NodeProgrammingError (..)
  , ProgrammingErrorKind (..)
  , RetryHooks (..)
  , defaultRetryPolicy
  )
import LangGraph.Types (CacheKey (..), CachePolicy (..), ChannelUpdate (..), PathSegment (..), RetryPolicy (..), Send (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldNotSatisfy, shouldReturn, shouldSatisfy)

-- | A test channel that records every batch of updates it receives, in order.
-- It reports a change on a non-empty batch when @recChanges@ is set, and it is
-- available when @recAvail@ is set.
data Recorder = Recorder
  { recLog :: [[Int]]
  , recChanges :: Bool
  , recAvail :: Bool
  }

instance B.Channel Recorder where
  type ChannelValue Recorder = Int
  type ChannelUpdate Recorder = Int
  type ChannelStored Recorder = [[Int]]
  channelUpdate r ups =
    Right (r {recLog = recLog r ++ [ups]}, recChanges r && not (null ups))
  channelRead r = if recAvail r then Right (length (recLog r)) else Left EmptyChannel
  channelStored r = Just (recLog r)
  channelRestore r _ = r

-- | The batches a 'Recorder' channel received, read back through the stored form.
recorded :: ApplyResult -> Text -> Maybe [[Int]]
recorded res name = case Map.lookup name (applyChannels res) of
  Just (SomeChannel sp) -> do
    stored <- channelStored (restoreChannel sp)
    either (const Nothing) Just (loadsTyped defaultSerdeConfig (dumpsTyped stored))
  Nothing -> Nothing

-- | The identifier of the pull task of @name@ at @step@.
pullId :: Int -> Text -> Text
pullId step name = taskIdentifier "ckpt" "" step name (PullKey ["a"])

spec :: Spec
spec = describe "LangGraph.Pregel.Algo" $ do
  describe "taskIdentifier" $ do
    it "the same position gives the same UUID-shaped identifier" $ do
      pullId 1 "one" `shouldBe` pullId 1 "one"
      let ident = pullId 1 "one"
      Text.length ident `shouldBe` 36
      map (Text.index ident) [8, 13, 18, 23] `shouldBe` "----"
      Text.index ident 14 `shouldBe` '5'

    it "a different step or node gives a different identifier" $ do
      pullId 1 "one" `shouldNotBe` pullId 2 "one"
      pullId 1 "one" `shouldNotBe` pullId 1 "two"
      taskIdentifier "ckpt" "" 1 "one" (PushKey 0)
        `shouldNotBe` taskIdentifier "ckpt" "" 1 "one" (PushKey 1)
      taskIdentifier "c1" "" 1 "one" (PullKey ["a"])
        `shouldNotBe` taskIdentifier "c2" "" 1 "one" (PullKey ["a"])

    it "a push task and a pull task of the same node differ" $
      taskIdentifier "c" "" 1 "n" (PushKey 0) `shouldNotBe` taskIdentifier "c" "" 1 "n" (PullKey [])

  describe "paths" $ do
    it "a pull path is [PULL, name] and a push path is [PUSH, index]" $ do
      pullPath "one" `shouldBe` [PathText "__pregel_pull", PathText "one"]
      pushPath 3 `shouldBe` [PathText "__pregel_push", PathInt 3]

    it "taskPathText pads indexes to ten digits" $ do
      taskPathText (pullPath "one") `shouldBe` "~__pregel_pull, one"
      taskPathText (pushPath 3) `shouldBe` "~__pregel_push, 0000000003"
      taskPathText (pullPath "a" ) `shouldSatisfy` (not . Text.null)

  describe "taskNamespace" $ do
    it "joins the parent namespace, the node name and the identifier" $ do
      taskNamespace "" "inner" "id1" `shouldBe` "inner:id1"
      taskNamespace "outer:id0" "inner" "id1" `shouldBe` "outer:id0|inner:id1"

  describe "prepareNextTasks" $ do
    let chain = [("one", ["input"]), ("two", ["inbox"])]
        triggerMap = Map.fromList [("input", ["one"]), ("inbox", ["two"])]
        base =
          PlanInput
            { planCheckpointId = "ckpt"
            , planParentNs = ""
            , planStep = 1
            , planNodes = chain
            , planVersions = Map.fromList [("input", VersionInt 1)]
            , planVersionsSeen = Map.empty
            , planAvailable = const True
            , planSends = []
            , planUpdated = Nothing
            , planTriggerToNodes = triggerMap
            }
        names = map (twName . plannedWrites)
        afterOne =
          base
            { planStep = 2
            , planVersions = Map.fromList [("input", VersionInt 1), ("inbox", VersionInt 2)]
            , planVersionsSeen = Map.fromList [("one", Map.fromList [("input", VersionInt 1)])]
            }

    it "a chain of two nodes runs one node per step" $ do
      names (prepareNextTasks base) `shouldBe` ["one"]
      names (prepareNextTasks afterOne) `shouldBe` ["two"]
      map (twTriggers . plannedWrites) (prepareNextTasks afterOne) `shouldBe` [["inbox"]]

    it "a node whose versions did not change is not scheduled" $ do
      let done =
            afterOne
              { planVersionsSeen =
                  Map.fromList
                    [ ("one", Map.fromList [("input", VersionInt 1)])
                    , ("two", Map.fromList [("inbox", VersionInt 2)])
                    ]
              }
      names (prepareNextTasks done) `shouldBe` []

    it "no channel version means no pull task" $
      names (prepareNextTasks base {planVersions = Map.empty}) `shouldBe` []

    it "a pending Send becomes a push task before the pull tasks" $ do
      let packet = Send "two" (Aeson.Number 5) Nothing
          plan = prepareNextTasks base {planSends = [packet]}
      names plan `shouldBe` ["two", "one"]
      map plannedSend plan `shouldBe` [Just packet, Nothing]

    it "the narrowed plan equals the full scan" $ do
      prepareNextTasks afterOne {planUpdated = Just ["inbox"]} `shouldBe` prepareNextTasks afterOne
      prepareNextTasks base {planUpdated = Just ["input"]} `shouldBe` prepareNextTasks base

  describe "prepareExecutableTasks" $ do
    let nodes = [("one", ["input"]), ("two", ["inbox"])]
        plan =
          PlanInput
            { planCheckpointId = "ckpt"
            , planParentNs = ""
            , planStep = 1
            , planNodes = nodes
            , planVersions = Map.empty
            , planVersionsSeen = Map.empty
            , planAvailable = const True
            , planSends = []
            , planUpdated = Nothing
            , planTriggerToNodes = Map.empty
            }
        sendTwo = Send "two" (Aeson.Number 5) Nothing

    it "each available Send becomes a push task at its index with the send node" $ do
      let (warnings, tasks) = prepareExecutableTasks plan [PacketSend sendTwo, PacketSend sendTwo {sendNode = "one"}]
      warnings `shouldBe` []
      map (twName . plannedWrites) tasks `shouldBe` ["two", "one"]
      map (twPath . plannedWrites) tasks `shouldBe` [pushPath 0, pushPath 1]
      map plannedSend tasks `shouldBe` [Just sendTwo, Just sendTwo {sendNode = "one"}]

    it "an unknown node and a non-Send packet are ignored with a warning" $ do
      let (warnings, tasks) =
            prepareExecutableTasks plan [PacketSend sendTwo {sendNode = "ghost"}, PacketOther (Aeson.String "x"), PacketSend sendTwo]
      length warnings `shouldBe` 2
      map (twPath . plannedWrites) tasks `shouldBe` [pushPath 2]

    it "an out-of-range index is ignored with a warning" $ do
      preparePushTask plan [PacketSend sendTwo] 3 `shouldSatisfy` either (const True) (const False)
      preparePushTask plan [PacketSend sendTwo] (-1) `shouldSatisfy` either (const True) (const False)
      preparePushTask plan [PacketSend sendTwo] 0 `shouldSatisfy` either (const False) (const True)

  describe "scheduleTask" $ do
    let hooks = RetryHooks (const (pure ())) (pure ()) (pure ())
        fast = defaultRetryPolicy {retryInitialInterval = 0, retryJitter = False, retryMaxAttempts = 3}
        key = CacheKey "k"
        ns = Namespace ["writes"]
        newCache = do
          store <- newIORef Map.empty
          pure
            Cache
              { cacheGet = \ks -> do
                  m <- readIORef store
                  pure (Right (Map.restrictKeys m (Set.fromList ks)))
              , cacheSet = \es -> modifyIORef' store (Map.union (Map.map fst es)) >> pure (Right ())
              , cacheClear = const (pure (Right ()))
              }
        counted :: IORef Int -> IO a -> IO a
        counted ref act = modifyIORef' ref (+ 1) >> act
        plain cache = PrepareContext cache ns hooks
        noCache = ScheduleSpec [fast] Nothing Nothing

    it "a retryable failure is retried to its limit" $ do
      calls <- newIORef 0
      r <- try (scheduleTask (plain Nothing) noCache (counted calls (throwIO (NodeConnectionError "down"))))
      (r :: Either SomeException ScheduleResult) `shouldSatisfy` either (const True) (const False)
      readIORef calls `shouldReturn` 3

    it "a non-retryable failure is not retried" $ do
      calls <- newIORef 0
      r <- try (scheduleTask (plain Nothing) noCache (counted calls (throwIO (NodeProgrammingError InvalidArgument "bad"))))
      (r :: Either SomeException ScheduleResult) `shouldSatisfy` either (const True) (const False)
      readIORef calls `shouldReturn` 1

    it "a cache hit returns the stored writes without running the node" $ do
      cache <- newCache
      let ctx = plain (Just cache)
          spec' = ScheduleSpec [] (Just (CachePolicy defaultCacheKey Nothing)) (Just key)
      calls <- newIORef 0
      first <- scheduleTask ctx spec' (counted calls (pure [("out", Aeson.Number 1)]))
      second <- scheduleTask ctx spec' (counted calls (pure [("out", Aeson.Number 9)]))
      first `shouldBe` Executed [("out", Aeson.Number 1)]
      second `shouldBe` FromCache [("out", Aeson.Number 1)]
      readIORef calls `shouldReturn` 1

  describe "shouldInterrupt" $ do
    let versions = Map.fromList [("input", VersionInt 1)]
        tasks = [("one", []), ("two", []), ("hid", ["langsmith:hidden"])] :: [(Text, [Text])]
        run seen sel = map fst (shouldInterrupt versions seen sel fst snd tasks)

    it "* matches every task without the hidden tag" $
      run Map.empty AllNodes `shouldBe` ["one", "two"]

    it "a named list matches only those nodes" $
      run Map.empty (NamedNodes ["two"]) `shouldBe` ["two"]

    it "a hidden task is never matched by *" $
      run Map.empty AllNodes `shouldNotSatisfy` ("hid" `elem`)

    it "does not fire when no version advanced since the last interrupt" $
      run (Map.fromList [("input", VersionInt 1)]) AllNodes `shouldBe` []

  describe "applyWrites" $ do
    let decodeWrite v = case Aeson.fromJSON v of
          Aeson.Success n -> Right (ChannelUpdateValue (n :: Int))
          Aeson.Error _ -> Left EmptyChannel
        additive =
          SomeChannel
            ChannelRestoreSpec
              { restoreName = "value"
              , restoreChannel = newBinaryOperatorAggregate (+) (Just (1 :: Int))
              , restoreNeedsHistory = False
              , restoreDecodeStored = const (Left EmptyChannel)
              , restoreDecodeWrite = decodeWrite
              }
        channels = Map.fromList [("value", additive)]
        versions = Map.fromList [("value", VersionInt 1)]
        trigger = Map.fromList [("value", ["a"])]
        taskA = WritesSource (PregelTaskWrites (pullPath "a") "a" [("value", Aeson.Number 2)] ["value"])
        taskB = WritesSource (PregelTaskWrites (pullPath "b") "b" [("value", Aeson.Number 3)] ["value"])
        -- the stored form of the channel, read back as the number it holds
        readValue res = case Map.lookup "value" (applyChannels res) of
          Just (SomeChannel sp) -> do
            stored <- channelStored (restoreChannel sp)
            n <- either (const Nothing) Just (loadsTyped defaultSerdeConfig (dumpsTyped stored))
            Just (Aeson.Number (fromIntegral (n :: Int)))
          Nothing -> Nothing

    it "checkpointNullVersion and increment follow the version kind" $ do
      checkpointNullVersion versions `shouldBe` Just (VersionInt 0)
      checkpointNullVersion Map.empty `shouldBe` Nothing
      increment Nothing `shouldBe` VersionInt 1
      increment (Just (VersionInt 4)) `shouldBe` VersionInt 5

    it "two tasks add to the same channel in one step" $
      case applyWrites (increment . Just . maybe (VersionInt 0) id) channels versions Map.empty trigger [taskA, taskB] of
        Left e -> expectationFailure (show e)
        Right res -> do
          readValue res `shouldBe` Just (Aeson.Number 6)
          Map.lookup "value" (applyVersions res) `shouldBe` Just (VersionInt 2)

    describe "transition order" $ do
      let barrier =
            SomeChannel
              ChannelRestoreSpec
                { restoreName = "bar"
                , restoreChannel = newLastValueAfterFinish "bar" :: LastValueAfterFinish Int
                , restoreNeedsHistory = False
                , restoreDecodeStored = const (Left EmptyChannel)
                , restoreDecodeWrite = decodeWrite
                }
          withBarrier = Map.insert "bar" barrier channels
          barVersions = Map.insert "bar" (VersionInt 1) versions
          writer = WritesSource (PregelTaskWrites (pullPath "w") "w" [("bar", Aeson.Number 5)] ["value"])
          nextV = increment . Just . maybe (VersionInt 0) id
          finishedBar res = case Map.lookup "bar" (applyChannels res) of
            Just (SomeChannel sp) -> Just (either (const False) (const True) (channelRead (restoreChannel sp)))
            Nothing -> Nothing

      it "finishes every channel when no updated channel triggers a node" $
        case applyWrites nextV withBarrier barVersions Map.empty Map.empty [writer] of
          Left e -> expectationFailure (show e)
          Right res -> finishedBar res `shouldBe` Just True

      it "does not finish when an updated channel triggers a node" $
        case applyWrites nextV withBarrier barVersions Map.empty (Map.fromList [("bar", ["n"]), ("value", ["a"])]) [writer, taskA] of
          Left e -> expectationFailure (show e)
          Right res -> finishedBar res `shouldBe` Just False

      it "finishes the channels when the channel that triggers a node holds a value the step did not change" $
        -- "value" triggers node a and is available, but the step only writes "bar": the empty update
        -- leaves "value" unchanged, so it is not an updated channel and the barrier is finished
        case applyWrites nextV withBarrier barVersions Map.empty (Map.fromList [("value", ["a"])]) [writer] of
          Left e -> expectationFailure (show e)
          Right res -> do
            finishedBar res `shouldBe` Just True
            Set.member "value" (applyUpdated res) `shouldBe` False

      it "consumes the triggered channel and gives an untouched available channel the empty update" $ do
        -- b triggered on "bar" (consumed), and "value" was not written: it only
        -- gets the empty update, which leaves the additive total unchanged
        let t = WritesSource (PregelTaskWrites (pullPath "b") "b" [] ["bar"])
        case applyWrites nextV withBarrier barVersions Map.empty Map.empty [t] of
          Left e -> expectationFailure (show e)
          Right res -> readValue res `shouldBe` Just (Aeson.Number 1)

    it "records the version a task read before the transition" $
      case applyWrites (increment . Just . maybe (VersionInt 0) id) channels versions Map.empty trigger [taskA] of
        Left e -> expectationFailure (show e)
        Right res -> do
          Map.lookup "a" (applyVersionsSeen res) `shouldBe` Just (Map.fromList [("value", VersionInt 1)])
          Map.lookup "value" (applyVersions res) `shouldBe` Just (VersionInt 2)

    it "ignores reserved and task-channel writes and warns on an unknown channel" $ do
      let noisy =
            WritesSource
              ( PregelTaskWrites
                  (pullPath "a")
                  "a"
                  [("__return__", Aeson.Number 9), ("__pregel_tasks", Aeson.Number 9), ("ghost", Aeson.Number 9)]
                  ["value"]
              )
      case applyWrites (increment . Just . maybe (VersionInt 0) id) channels versions Map.empty trigger [noisy] of
        Left e -> expectationFailure (show e)
        Right res -> do
          readValue res `shouldBe` Just (Aeson.Number 1)
          length (applyWarnings res) `shouldBe` 1

    describe "edge cases with a recording channel" $ do
      let decodeInt v = case Aeson.fromJSON v of
            Aeson.Success n -> Right (n :: Int)
            Aeson.Error _ -> Left EmptyChannel
          recSome name chan =
            SomeChannel
              ChannelRestoreSpec
                { restoreName = name
                , restoreChannel = chan
                , restoreNeedsHistory = False
                , restoreDecodeStored = const (Left EmptyChannel)
                , restoreDecodeWrite = decodeInt
                }
          nextV = increment . Just . maybe (VersionInt 0) id
          run chan writes =
            applyWrites
              nextV
              (Map.fromList [("rec", recSome "rec" chan)])
              (Map.fromList [("rec", VersionInt 1)])
              Map.empty
              Map.empty
              [WritesSource (PregelTaskWrites (pullPath "a") "a" writes [])]
          writeRec n = ("rec", Aeson.Number n)

      it "a write to a reserved name or the task channel never reaches the channel" $
        case run (Recorder [] True False) [("__return__", Aeson.Number 1), ("__pregel_tasks", Aeson.Number 2)] of
          Left e -> expectationFailure (show e)
          Right res -> do
            recorded res "rec" `shouldBe` Just []
            Map.lookup "rec" (applyVersions res) `shouldBe` Just (VersionInt 1)

      it "an unknown channel is ignored with a warning" $
        case run (Recorder [] True False) [("ghost", Aeson.Number 1)] of
          Left e -> expectationFailure (show e)
          Right res -> do
            recorded res "rec" `shouldBe` Just []
            length (applyWarnings res) `shouldBe` 1
            Map.keys (applyVersions res) `shouldBe` ["rec"]

      it "all writes of a step reach the channel in one update" $
        case run (Recorder [] True True) [writeRec 2, writeRec 3] of
          Left e -> expectationFailure (show e)
          Right res -> recorded res "rec" `shouldBe` Just [[2, 3]]

      it "an update that changes the channel advances its version" $
        case run (Recorder [] True True) [writeRec 2] of
          Left e -> expectationFailure (show e)
          Right res -> do
            Map.lookup "rec" (applyVersions res) `shouldBe` Just (VersionInt 2)
            Set.member "rec" (applyUpdated res) `shouldBe` True

      it "an update that leaves the channel unchanged keeps its version" $
        case run (Recorder [] False True) [writeRec 2] of
          Left e -> expectationFailure (show e)
          Right res -> Map.lookup "rec" (applyVersions res) `shouldBe` Just (VersionInt 1)

      it "a channel the update did not change does not count" $
        case run (Recorder [] False True) [writeRec 2] of
          Left e -> expectationFailure (show e)
          Right res -> Set.member "rec" (applyUpdated res) `shouldBe` False

      it "a channel that stays unavailable is not counted as updated" $
        case run (Recorder [] True False) [writeRec 2] of
          Left e -> expectationFailure (show e)
          Right res -> do
            recorded res "rec" `shouldBe` Just [[2]]
            Set.member "rec" (applyUpdated res) `shouldBe` False

  describe "resume values" $ do
    let approved = Aeson.object ["approved" Aeson..= True]
        asked = PendingWrite "t1" "__interrupt__" (Aeson.toJSON [Aeson.object ["value" Aeson..= Aeson.Null, "id" Aeson..= ("abc" :: Text)]])
        resume = PendingWrite nullTaskId "__resume__"

    it "an object that is not a map of interrupt identifiers is a plain answer" $ do
      let pending = [asked, resume approved]
      taskResumeValues pending "t1" `shouldBe` [approved]
      taskResumeById pending `shouldBe` Map.empty

    it "an object keyed by interrupt identifiers answers by identifier" $ do
      let byId = Aeson.object ["abc" Aeson..= ("yes" :: Text)]
          pending = [asked, resume byId]
      taskResumeValues pending "t1" `shouldBe` []
      taskResumeById pending `shouldBe` Map.fromList [("abc", Aeson.String "yes")]

  describe "WritesOwner" $
    it "a source reads through the class" $ do
      let w = PregelTaskWrites (pullPath "one") "one" [] ["a"]
      ownerName (WritesSource w) `shouldBe` "one"
      ownerTriggers (WritesSource w) `shouldBe` ["a"]

  describe "localRead" $ do
    let saved n = if n == "total" then Right (Aeson.Number 1) else Left EmptyChannel
        -- a fresh copy where the writes of the task are added to the total
        withWrites ws n
          | n == "total" = Right (Aeson.Number (1 + sum [x | ("total", Aeson.Number x) <- ws]))
          | otherwise = Left EmptyChannel
        chans = LocalChannels saved withWrites
        taskWrites = [("total", Aeson.Number 2)]
        managed = Map.fromList [("is_last", ManagedValueSpec (const (Aeson.Bool True)))]

    it "a fresh read sees the writes of the current step" $ do
      pad <- newScratchpad 1 10 []
      localRead pad Map.empty chans taskWrites True (SelectOne "total")
        `shouldBe` Right (SingleValue (Just (Aeson.Number 3)))

    it "a saved read sees the checkpoint" $ do
      pad <- newScratchpad 1 10 []
      localRead pad Map.empty chans taskWrites False (SelectOne "total")
        `shouldBe` Right (SingleValue (Just (Aeson.Number 1)))

    it "a managed value is read from the scratchpad and empty channels are skipped" $ do
      pad <- newScratchpad 1 10 []
      localRead pad managed chans [] True (SelectMany ["total", "is_last", "gone"])
        `shouldBe` Right (ManyValues (Map.fromList [("total", Aeson.Number 1), ("is_last", Aeson.Bool True)]))

  describe "sanitizeUntrackedInSend" $ do
    let arg = Aeson.object ["keep" Aeson..= (1 :: Int), "secret" Aeson..= ("x" :: Text)]
        send = Send {sendNode = "n", sendArg = arg, sendTimeout = Nothing}
        untracked = Set.fromList ["secret"]

    it "removes an untracked value nested in a Send" $
      sendArg (sanitizeUntrackedInSend untracked send) `shouldBe` Aeson.object ["keep" Aeson..= (1 :: Int)]

    it "leaves a Send whose argument is not a map unchanged" $ do
      let s = send {sendArg = Aeson.Number 5}
      sanitizeUntrackedInSend untracked s `shouldBe` s
