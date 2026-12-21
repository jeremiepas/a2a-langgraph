module LangGraph.Pregel.LoopSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangGraph.Channels.BinaryOperatorAggregate (BinaryOperatorAggregate, newBinaryOperatorAggregate)
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..), emptyCheckpoint)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig, dumpsTyped, loadsTyped, serdeTags)
import Data.Text qualified as Text
import LangGraph.Errors (LangGraphError (EmptyChannel, GraphError))
import Control.Exception (try)
import LangGraph.Pregel.Algo (BreakpointSelector (..), PlannedTask (..), PregelTaskWrites (..), WritesSource (..), pullPath, shouldInterrupt)
import LangGraph.Pregel.Graph (RunStart (..))
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Types (ChannelUpdate (..), Command (..), Goto (..), Send (..))
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , PendingWrite (..)
  , SaverError (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  , withAllowlist
  )
import LangGraph.Checkpoint.Memory (memoryCheckpointSaver, newMemorySaver)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types ()
import LangGraph.Pregel.Loop
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import LangGraph.Types (Durability (..), GraphError (..), Value)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldReturn)

-- | The tests of the checkpoint-driven loop.
spec :: Spec
spec = describe "LangGraph.Pregel.Loop" $ do
  describe "withLoop" $ do
    it "starts from an empty checkpoint when the thread has none" $ do
      saver <- newSaver
      withLoop (LoopOptions saver (rootConfig (ThreadId "none")) 25) $ \loop -> do
        values <- checkpointValues <$> loopCheckpoint loop
        values `shouldBe` Map.empty
        loopStep loop >>= (`shouldBe` (-1))
        loopStatus loop >>= (`shouldBe` StatusInput)
        loopTasks loop >>= (`shouldBe` [])
        loopOutput loop >>= (`shouldBe` Nothing)
        loopCheckpointNs loop `shouldBe` CheckpointNamespace ""
    it "loads the latest checkpoint without an identifier and the addressed one with it" $ do
      saver <- newSaver
      first <- store saver 0
      second <- store saver 1
      let thread = rootConfig (ThreadId "t")
      withLoop (LoopOptions saver thread 25) $ \loop -> do
        latest <- loopCheckpoint loop
        checkpointId latest `shouldBe` checkpointId second
        loopStep loop >>= (`shouldBe` 2)
      withLoop (LoopOptions saver thread {configCheckpoint = Just (checkpointId first)} 25) $ \loop -> do
        addressed <- loopCheckpoint loop
        checkpointId addressed `shouldBe` checkpointId first
        loopStep loop >>= (`shouldBe` 1)
        meta <- loopMetadata loop
        metadataStep meta `shouldBe` Just 0
  describe "the resume decision" $ do
    it "resumes on a present checkpoint with an absent input, a Command or a repeated run identifier" $ do
      isResuming True NoInput Nothing Nothing `shouldBe` True
      isResuming True (InputCommand (Command Nothing Nothing Nothing (GotoNodes []))) Nothing Nothing `shouldBe` True
      isResuming True (InputValue (Aeson.Number 1)) (Just "r") (Just "r") `shouldBe` True
      isResuming True (InputValue (Aeson.Number 1)) (Just "r") (Just "s") `shouldBe` False
      isResuming True (InputValue (Aeson.Number 1)) Nothing Nothing `shouldBe` False
      isResuming False NoInput Nothing Nothing `shouldBe` False
    it "a resume marks every channel version as seen by __interrupt__" $ do
      saver <- newSaver
      _ <- invoke saver "r" 2
      withLoop (LoopOptions saver (rootConfig (ThreadId "r")) 25) $ \loop -> do
        start <- loopFirst loop (firstOptions NoInput)
        start `shouldBe` StartResume
        checkpoint <- loopCheckpoint loop
        Map.lookup "__interrupt__" (checkpointVersionsSeen checkpoint)
          `shouldBe` Just (checkpointChannelVersions checkpoint)
    it "a paused node is not triggered again by a version it already read" $ do
      saver <- newSaver
      _ <- invoke saver "p" 2
      withLoop (LoopOptions saver (rootConfig (ThreadId "p")) 25) $ \loop -> do
        before <- loopCheckpoint loop
        let fires c = shouldInterrupt (checkpointChannelVersions c) (Map.findWithDefault Map.empty "__interrupt__" (checkpointVersionsSeen c)) AllNodes id (const []) ["node" :: Text]
        fires before `shouldBe` ["node"]
        _ <- loopFirst loop (firstOptions NoInput)
        after <- loopCheckpoint loop
        fires after `shouldBe` []
    it "sets the step to the loaded step plus one and the stop past the recursion limit" $ do
      saver <- newSaver
      _ <- store saver 4
      withLoop (LoopOptions saver (rootConfig (ThreadId "t")) 10) $ \loop -> do
        loopStep loop >>= (`shouldBe` 5)
        loopStop loop `shouldBe` 16
    it "refuses a recursion limit below 1" $ do
      saver <- newSaver
      r <- try (withLoop (LoopOptions saver (rootConfig (ThreadId "x")) 0) (const (pure ())))
      case r of
        Left (LoopInvalidRecursionLimit 0) -> pure ()
        other -> expectationFailure ("unexpected: " <> either show (const "no error") other)
    it "a second invocation on the same thread continues the state" $ do
      saver <- newSaver
      first <- invoke saver "1" 2
      second <- invoke saver "1" 3
      other <- invoke saver "2" 5
      (first, second, other) `shouldBe` (2, 5, 5)
      totalOf saver "1" `shouldReturn` Just (Aeson.Number 7)
      totalOf saver "2" `shouldReturn` Just (Aeson.Number 5)
  describe "tick" $ do
    it "a hundred chained nodes need a limit of a hundred" $ do
      saver <- newSaver
      chain saver "hundred" 100 100 2 `shouldReturn` Right 102
      saver2 <- newSaver
      chain saver2 "two" 2 1 2 `shouldReturn` Left (GraphError (GraphRecursionError 1))
    it "stops with the status done when no task remains" $ do
      saver <- newSaver
      withLoop (LoopOptions saver (rootConfig (ThreadId "empty")) 5) $ \loop -> do
        _ <- loopFirst loop (chainOptions 1 (InputValue (Aeson.toJSON (1 :: Int))))
        _ <- tick loop (tickOptions 0)
        loopStatus loop >>= (`shouldBe` StatusDone)
    it "pauses before a breakpoint and hands back the pending writes" $ do
      saver <- newSaver
      withLoop (LoopOptions saver (rootConfig (ThreadId "brk")) 5) $ \loop -> do
        _ <- loopFirst loop (chainOptions 1 (InputValue (Aeson.toJSON (1 :: Int))))
        r <- try (tick loop (tickOptions 1) {tickInterruptBefore = Just AllNodes})
        case r of
          Left (GraphError (GraphInterrupt [])) -> pure ()
          other -> expectationFailure ("unexpected: " <> either show show other)
        loopStatus loop >>= (`shouldBe` StatusInterruptBefore)
  describe "afterTick" $ do
    it "applies the writes, emits the values chunk, saves a loop checkpoint and clears the flag" $ do
      saver <- newSaver
      emitted <- newIORef (0 :: Int)
      withLoop (LoopOptions saver (rootConfig (ThreadId "after")) 5) $ \loop -> do
        _ <- loopFirst loop (chainOptions 1 (InputValue (Aeson.toJSON (1 :: Int))))
        _ <- tick loop (tickOptions 1)
        stepBefore <- loopStep loop
        tasks <- loopTasks loop
        mapM_ (\t -> loopSetTaskWrites loop (plannedId t) [("c1", Aeson.toJSON (2 :: Int))]) tasks
        afterTick loop (afterOptions (SelectOne "c1") (modifyIORef' emitted (+ 1)) Nothing DurabilitySync)
        readIORef emitted `shouldReturn` 1
        loopStep loop >>= (`shouldBe` (stepBefore + 1))
        meta <- loopMetadata loop
        metadataSource meta `shouldBe` Just SourceLoop
        loopPendingWrites loop >>= (`shouldBe` [])
        loopResuming loop >>= (`shouldBe` False)
    it "emits no values chunk when no output channel changed" $ do
      saver <- newSaver
      emitted <- newIORef (0 :: Int)
      withLoop (LoopOptions saver (rootConfig (ThreadId "quiet")) 5) $ \loop -> do
        _ <- loopFirst loop (chainOptions 1 (InputValue (Aeson.toJSON (1 :: Int))))
        _ <- tick loop (tickOptions 1)
        afterTick loop (afterOptions (SelectOne "c1") (modifyIORef' emitted (+ 1)) Nothing DurabilitySync)
        readIORef emitted `shouldReturn` 0
    it "pauses after the step when an after-breakpoint applies" $ do
      saver <- newSaver
      withLoop (LoopOptions saver (rootConfig (ThreadId "brk-after")) 5) $ \loop -> do
        _ <- loopFirst loop (chainOptions 1 (InputValue (Aeson.toJSON (1 :: Int))))
        _ <- tick loop (tickOptions 1)
        r <- try (afterTick loop (afterOptions (SelectOne "c1") (pure ()) (Just AllNodes) DurabilitySync))
        case r of
          Left (GraphError (GraphInterrupt [])) -> pure ()
          other -> expectationFailure ("unexpected: " <> either show show other)
        loopStatus loop >>= (`shouldBe` StatusInterruptAfter)
        -- the checkpoint was saved before the pause
        loopStep loop >>= (`shouldBe` 1)
    it "advances the step counter only after the save" $ do
      saver <- newSaver
      down <- newIORef False
      let failing =
            saver
              { saverPut = \c k m v -> do
                  isDown <- readIORef down
                  if isDown then pure (Left (SaverBackend "down")) else saverPut saver c k m v
              }
      withLoop (LoopOptions failing (rootConfig (ThreadId "fail")) 5) $ \loop -> do
        _ <- loopFirst loop (chainOptions 1 (InputValue (Aeson.toJSON (1 :: Int))))
        writeIORef down True
        stepBefore <- loopStep loop
        r <- try (afterTick loop (afterOptions (SelectOne "c1") (pure ()) Nothing DurabilitySync))
        case r of
          Left (LoopSaverFailed _) -> pure ()
          other -> expectationFailure ("unexpected: " <> either show (const "no error") other)
        loopStep loop >>= (`shouldBe` stepBefore)
    it "moves the pending writes to the exit accumulator under durability exit" $ do
      saver <- newSaver
      withLoop (LoopOptions saver (rootConfig (ThreadId "exit")) 5) $ \loop -> do
        _ <- loopFirst loop (chainOptions 1 (InputValue (Aeson.toJSON (1 :: Int))))
        _ <- tick loop (tickOptions 1)
        afterTick loop (afterOptions (SelectOne "c1") (pure ()) Nothing DurabilityExit)
        loopPendingWrites loop >>= (`shouldBe` [])
  describe "durability" $ do
    it "the durability mode changes how many checkpoints a paused run keeps" $ do
      let counts mode = do
            saver <- newSaver
            let run input = pausedRun saver mode input
            _ <- run (InputValue (Aeson.toJSON (2 :: Int)))
            a <- countCheckpoints saver
            _ <- run NoInput
            b <- countCheckpoints saver
            _ <- run NoInput
            c <- countCheckpoints saver
            pure [a, b, c]
      counts DurabilitySync `shouldReturn` [3, 4, 5]
      counts DurabilityAsync `shouldReturn` [3, 4, 5]
      counts DurabilityExit `shouldReturn` [1, 2, 3]
  describe "loopPutWrites" $ do
    let num n = Aeson.toJSON (n :: Int)
        put loop emitted taskId writes =
          loopPutWrites loop (putOptions emitted) taskId writes
        putOptions emitted =
          PutWritesOptions
            { putFinalize = \c v -> if c == "total" then Aeson.toJSON ("final-" <> Text.pack (show (fromMaybe 0 (Aeson.parseMaybe Aeson.parseJSON v :: Maybe Int)))) else v
            , putEmitOutput = \t ws -> modifyIORef' emitted (<> [(t, ws)])
            }
        -- the finalizer only touches "total", so the other tests write through "input"
        plain emitted = (putOptions emitted) {putFinalize = const id}
        started saver thread mode act =
          withLoop (LoopOptions saver (rootConfig (ThreadId thread)) 25) $ \loop -> do
            _ <- loopFirst loop (firstOptions (InputValue (num 1)))
            loopSetDurability loop mode
            act loop
        stored saver loop = do
          config <- loopCheckpointConfig loop
          found <- saverGetTuple saver config
          pure (either (const []) (maybe [] (fromMaybe [] . tuplePendingWrites)) found)
    it "keeps the last control write of a task" $ do
      saver <- newSaver
      emitted <- newIORef []
      started saver "pw-last" DurabilitySync $ \loop -> do
        loopPutWrites loop (plain emitted) "t1" [("__interrupt__", num 1), ("__interrupt__", num 2)]
        loopPendingWrites loop >>= (`shouldBe` [PendingWrite "t1" "__interrupt__" (num 2)])
    it "gives a message write its final identifier" $ do
      saver <- newSaver
      emitted <- newIORef []
      started saver "pw-final" DurabilitySync $ \loop -> do
        put loop emitted "t1" [("total", num 3)]
        loopPendingWrites loop >>= (`shouldBe` [PendingWrite "t1" "total" (Aeson.toJSON ("final-3" :: Text))])
    it "replaces the earlier entries of the task and keeps those of other tasks" $ do
      saver <- newSaver
      emitted <- newIORef []
      started saver "pw-replace" DurabilitySync $ \loop -> do
        loopPutWrites loop (plain emitted) "t1" [("total", num 1)]
        loopPutWrites loop (plain emitted) "t2" [("total", num 5)]
        loopPutWrites loop (plain emitted) "t1" [("total", num 2)]
        loopPendingWrites loop
          >>= (`shouldBe` [PendingWrite "t2" "total" (num 5), PendingWrite "t1" "total" (num 2)])
    it "skips an untracked channel" $ do
      saver <- newSaver
      emitted <- newIORef []
      started saver "pw-skip" DurabilitySync $ \loop -> do
        loopPutWrites loop (plain emitted) "t1" [("ghost", num 1), ("total", num 2)]
        loopPendingWrites loop >>= (`shouldBe` [PendingWrite "t1" "total" (num 2)])
    it "submits the write to the saver unless the durability is exit" $ do
      saver <- newSaver
      emitted <- newIORef []
      started saver "pw-sync" DurabilitySync $ \loop -> do
        loopPutWrites loop (plain emitted) "t1" [("total", num 2)]
        stored saver loop >>= (`shouldBe` [PendingWrite "t1" "total" (num 2)])
      started saver "pw-exit" DurabilityExit $ \loop -> do
        loopPutWrites loop (plain emitted) "t1" [("total", num 2)]
        stored saver loop >>= (`shouldBe` [])
        loopPendingWrites loop >>= (`shouldBe` [PendingWrite "t1" "total" (num 2)])
    it "emits the task output chunk once" $ do
      saver <- newSaver
      emitted <- newIORef []
      started saver "pw-emit" DurabilitySync $ \loop -> do
        loopPutWrites loop (plain emitted) "t1" [("total", num 2), ("input", num 3)]
        readIORef emitted >>= (`shouldBe` [("t1", [("total", num 2), ("input", num 3)])])
  describe "acceptPush and matchCachedWrites" $ do
    let num n = Aeson.toJSON (n :: Int)
        planned thread act = do
          saver <- newSaver
          withLoop (LoopOptions saver (rootConfig (ThreadId thread)) 25) $ \loop -> do
            _ <- loopFirst loop (chainOptions 2 (InputValue (num 1)))
            _ <- tick loop (tickOptions 2)
            act loop
        names = ["n0", "n1"]
        noEmit = const (pure ())
        output = PutWritesOptions {putFinalize = const id, putEmitOutput = \_ _ -> pure ()}
    it "a task produced by a running task starts in the same step" $
      planned "push-step" $ \loop -> do
        [parent] <- loopTasks loop
        stepBefore <- loopStep loop
        events <- newIORef (0 :: Int)
        pushed <- acceptPush loop names (const (modifyIORef' events (+ 1))) parent 0 (Send "n1" (num 7) Nothing)
        case pushed of
          Nothing -> expectationFailure "the push was refused"
          Just task -> do
            plannedSend task `shouldBe` Just (Send "n1" (num 7) Nothing)
            plannedId task `shouldNotBe` plannedId parent
            tasks <- loopTasks loop
            map plannedId tasks `shouldBe` [plannedId parent, plannedId task]
            loopStep loop >>= (`shouldBe` stepBefore)
            readIORef events `shouldReturn` 1
        again <- acceptPush loop names noEmit parent 0 (Send "n1" (num 7) Nothing)
        fmap plannedId again `shouldBe` fmap plannedId pushed
        length <$> loopTasks loop >>= (`shouldBe` 2)
        refused <- acceptPush loop names noEmit parent 1 (Send "ghost" (num 7) Nothing)
        refused `shouldBe` Nothing
    it "a restored cached task reports its stored writes" $
      planned "cached-restore" $ \loop -> do
        [task] <- loopTasks loop
        loopPutWrites loop output (plannedId task) [("c1", num 5)]
        reported <- newIORef []
        matched <- matchCachedWrites loop (\e -> case e of EventCachedWrites t -> modifyIORef' reported (<> [plannedId t]); _ -> pure ())
        map (twWrites . plannedWrites) matched `shouldBe` [[("c1", num 5)]]
        readIORef reported `shouldReturn` [plannedId task]
        map (twWrites . plannedWrites) <$> loopTasks loop >>= (`shouldBe` [[("c1", num 5)]])
    it "a cached write is not emitted twice" $
      planned "cached-once" $ \loop -> do
        [task] <- loopTasks loop
        loopPutWrites loop output (plannedId task) [("c1", num 5)]
        count <- newIORef (0 :: Int)
        let emit e = case e of EventCachedWrites _ -> modifyIORef' count (+ 1); _ -> pure ()
        _ <- matchCachedWrites loop emit
        second <- matchCachedWrites loop emit
        second `shouldBe` []
        readIORef count `shouldReturn` 1
  where
    -- the four-node chain with a breakpoint after n1, n2 and n3 (n0 plays the hidden start node)
    pausedRun saver mode input =
      withLoop (LoopOptions saver (rootConfig (ThreadId "dur")) 25) $ \loop -> do
        loopSetDurability loop mode
        _ <- loopFirst loop (chainOptions 4 input)
        let go = do
              more <- tick loop (tickOptions 4)
              if more
                then do
                  tasks <- loopTasks loop
                  chans <- loopChannels loop
                  let readInt name = Map.lookup name chans >>= encodeInt >>= Aeson.parseMaybe Aeson.parseJSON
                  mapM_
                    ( \t ->
                        let i = read (Text.unpack (Text.drop 1 (twName (plannedWrites t)))) :: Int
                         in loopSetTaskWrites
                              loop
                              (plannedId t)
                              [(chainName (i + 1), Aeson.toJSON ((fromMaybe 0 (readInt (chainName i)) :: Int) + 1))]
                    )
                    tasks
                  afterTick loop (afterOptions (SelectOne "c4") (const (pure ()) =<< pure ()) (Just (NamedNodes ["n1", "n2", "n3"])) mode)
                  go
                else pure ()
        r <- try go
        loopExit loop
        case r of
          Left (GraphError (GraphInterrupt _)) -> pure ()
          Left other -> expectationFailure (show other)
          Right () -> pure ()
    countCheckpoints saver = do
      listed <- saverList saver (Just (rootConfig (ThreadId "dur"))) Map.empty Nothing Nothing
      either (\e -> expectationFailure (show e) >> pure 0) (pure . length) listed
    afterOptions selector emit interruptAfter durability =
      AfterTickOptions
        { afterOutput = selector
        , afterEmitValues = const emit
        , afterInterruptAfter = interruptAfter
        , afterDurability = durability
        }
    chainName i ="c" <> Text.pack (show (i :: Int))
    chainSpecs n =
      [ SomeChannel
          ChannelRestoreSpec
            { restoreName = chainName i
            , restoreChannel = newLastValue (chainName i) :: LastValue Int
            , restoreNeedsHistory = False
            , restoreDecodeStored = decodeInt
            , restoreDecodeWrite = fmap ChannelUpdateValue . decodeInt
            }
      | i <- [0 .. n]
      ]
    chainOptions n input =
      (firstOptions input)
        { firstSpecs = chainSpecs n
        , firstInputChannels = SelectOne "c0"
        , firstTriggerToNodes = Map.fromList [(chainName i, ["n" <> Text.pack (show i)]) | i <- [0 .. n - 1]]
        }
    tickOptions n =
      TickOptions
        { tickNodes = [("n" <> Text.pack (show i), [chainName i]) | i <- [0 .. n - 1]]
        , tickSends = const []
        , tickInterruptBefore = Nothing
        , tickDrain = pure Nothing
        , tickEmit = const (pure ())
        }
    -- a chain of n nodes: node i reads c_i and writes c_i plus one to c_(i+1)
    chain :: CheckpointSaver Value -> Text -> Int -> Int -> Int -> IO (Either LangGraphError Int)
    chain saver thread n limit input =
      try $ withLoop (LoopOptions saver (rootConfig (ThreadId thread)) limit) $ \loop -> do
        _ <- loopFirst loop (chainOptions n (InputValue (Aeson.toJSON input)))
        let go = do
              more <- tick loop (tickOptions n)
              if more
                then do
                  tasks <- loopTasks loop
                  chans <- loopChannels loop
                  let readInt name = Map.lookup name chans >>= encodeInt >>= Aeson.parseMaybe Aeson.parseJSON
                  loopApply
                    loop
                    [ WritesSource
                        (plannedWrites t)
                          { twWrites =
                              [ (chainName (i + 1), Aeson.toJSON ((fromMaybe 0 (readInt (chainName i)) :: Int) + 1))
                              ]
                          }
                    | t <- tasks
                    , let i = read (Text.unpack (Text.drop 1 (twName (plannedWrites t)))) :: Int
                    ]
                  loopSaveCheckpoint loop SourceLoop
                  go
                else loopRaiseOutOfSteps loop
        go
        chans <- loopChannels loop
        pure (fromMaybe 0 (Map.lookup (chainName n) chans >>= encodeInt >>= Aeson.parseMaybe Aeson.parseJSON))
    decodeInt :: Value -> Either LangGraphError Int
    decodeInt v = case Aeson.fromJSON v of
      Aeson.Success n -> Right n
      Aeson.Error _ -> Left EmptyChannel
    channelSpecs :: [SomeChannel Value]
    channelSpecs =
      [ SomeChannel
          ChannelRestoreSpec
            { restoreName = "input"
            , restoreChannel = newLastValue "input" :: LastValue Int
            , restoreNeedsHistory = False
            , restoreDecodeStored = decodeInt
            , restoreDecodeWrite = fmap ChannelUpdateValue . decodeInt
            }
      , SomeChannel
          ChannelRestoreSpec
            { restoreName = "total"
            , restoreChannel = newBinaryOperatorAggregate (+) Nothing :: BinaryOperatorAggregate Int
            , restoreNeedsHistory = False
            , restoreDecodeStored = decodeInt
            , restoreDecodeWrite = fmap ChannelUpdateValue . decodeInt
            }
      ]
    encodeInt :: SomeChannel Value -> Maybe Value
    encodeInt (SomeChannel sp) = do
      stored <- channelStored (restoreChannel sp)
      n <- either (const Nothing) Just (loadsTyped defaultSerdeConfig (dumpsTyped stored))
      Just (Aeson.toJSON (n :: Int))
    firstOptions input =
      FirstOptions
        { firstInput = input
        , firstRunId = Nothing
        , firstSpecs = channelSpecs
        , firstInputChannels = SelectOne "input"
        , firstTriggerToNodes = Map.fromList [("input", ["node"])]
        , firstEncode = encodeInt
        }
    -- one run of the additive graph: the node writes the total plus the input to the additive
    -- total channel and returns it, so the channel holds the running sum of the writes
    invoke :: CheckpointSaver Value -> Text -> Int -> IO Int
    invoke saver thread n =
      withLoop (LoopOptions saver (rootConfig (ThreadId thread)) 25) $ \loop -> do
        _ <- loopFirst loop (firstOptions (InputValue (Aeson.toJSON n)))
        chans <- loopChannels loop
        let readInt name = Map.lookup name chans >>= encodeInt >>= Aeson.parseMaybe Aeson.parseJSON
        input <- maybe (expectationFailure "no input" >> pure 0) pure (readInt "input")
        let written = fromMaybe 0 (readInt "total") + (input :: Int)
        loopApply loop [WritesSource (PregelTaskWrites (pullPath "node") "node" [("total", Aeson.toJSON written)] ["input"])]
        loopSaveCheckpoint loop SourceLoop
        pure written
    totalOf saver thread =
      withLoop (LoopOptions saver (rootConfig (ThreadId thread)) 25) $ \loop ->
        Map.lookup "total" . checkpointValues <$> loopCheckpoint loop
    newSaver :: IO (CheckpointSaver Value)
    newSaver =
      withAllowlist (serdeTags (Proxy :: Proxy Value)) . memoryCheckpointSaver
        <$> newMemorySaver checkpointSerdeConfig
    store saver step = do
      checkpoint <- emptyCheckpoint
      let metadata =
            CheckpointMetadata
              { metadataSource = Just SourceLoop
              , metadataStep = Just step
              , metadataParents = Map.empty
              , metadataRunId = Nothing
              , metadataCountersSinceDeltaSnapshot = Map.empty
              , metadataExtra = Map.empty
              }
      result <- saverPut saver (rootConfig (ThreadId "t")) checkpoint metadata Map.empty
      case result of
        Left failure -> expectationFailure (show failure) >> pure checkpoint
        Right _ -> pure checkpoint
