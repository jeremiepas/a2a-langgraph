-- | The pending writes of a failed step.
module LangGraph.Pregel.FailureSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.List (sortOn)
import Data.Map qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangGraph.Channels.BinaryOperatorAggregate (BinaryOperatorAggregate, newBinaryOperatorAggregate)
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Checkpoint.Base
  ( CheckpointSaver (..)
  , CheckpointSource (..)
  , PendingWrite (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  , withAllowlist
  )
import LangGraph.Checkpoint.Memory (memoryCheckpointSaver, newMemorySaver)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig, dumpsTyped, loadsTyped, serdeTags)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types ()
import LangGraph.Errors (LangGraphError (EmptyChannel))
import LangGraph.Pregel.Algo (PlannedTask (..), PregelTaskWrites (..), WritesSource (..))
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop
import LangGraph.Types (ChannelUpdate (..), Durability (..), Value)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | The tests of the pending writes of a failed step.
spec :: Spec
spec = describe "LangGraph.Pregel.Loop failed step" $
  it "the succeeded sibling is not called again" $ do
    saver <- newSaver
    let thread = rootConfig (ThreadId "failed")
        num n = Aeson.toJSON (n :: Int)
        err = Aeson.toJSON ("ConnectionError: I'm not good" :: Text)
        count = do
          listed <- saverList saver (Just thread) Map.empty Nothing Nothing
          either (\e -> expectationFailure (show e) >> pure 0) (pure . length) listed
        valueOf loop = do
          chans <- loopChannels loop
          pure (Map.lookup "value" chans >>= encodeInt >>= Aeson.parseMaybe Aeson.parseJSON :: Maybe Int)
        nextOf loop = do
          tasks <- loopTasks loop
          pure [twName (plannedWrites t) | t <- tasks, null (twWrites (plannedWrites t))]
        byName loop name = do
          tasks <- loopTasks loop
          case [t | t <- tasks, twName (plannedWrites t) == name] of
            (t : _) -> pure t
            [] -> expectationFailure ("no task " <> show name) >> fail "no task"
        tickOpts =
          TickOptions
            { tickNodes = [("one", ["input"]), ("two", ["input"])]
            , tickSends = const []
            , tickInterruptBefore = Nothing
            , tickDrain = pure Nothing
            , tickEmit = const (pure ())
            }
        put loop taskId writes =
          loopPutWrites loop (PutWritesOptions {putFinalize = const id, putEmitOutput = \_ _ -> pure ()}) taskId writes
    -- the thread holds value = 1 and the input
    withLoop (LoopOptions saver thread 25) $ \loop -> do
      _ <- loopFirst loop (firstOptions NoInput)
      loopApply loop [WritesSource (PregelTaskWrites [] "seed" [("input", num 0), ("value", num 1)] [])]
      loopSaveCheckpoint loop SourceInput
    saved <- count
    -- the first run: one succeeds, two fails
    (oneId, twoId) <- withLoop (LoopOptions saver thread 25) $ \loop -> do
      _ <- loopFirst loop (firstOptions NoInput)
      True <- tick loop tickOpts
      one <- byName loop "one"
      two <- byName loop "two"
      put loop (plannedId one) [("value", num 2)]
      loopFailTask loop (plannedId two) err
      pending <- sortOn pendingChannel <$> loopPendingWrites loop
      pending
        `shouldBe` [ PendingWrite (plannedId two) "__error__" err
                   , PendingWrite (plannedId one) "value" (num 2)
                   ]
      step <- loopStep loop
      loopExit loop
      loopStep loop >>= (`shouldBe` step)
      pure (plannedId one, plannedId two)
    -- no loop checkpoint was saved
    count >>= (`shouldBe` saved)
    -- the second run starts from the stored writes: value = 3 and only two is left
    withLoop (LoopOptions saver thread 25) $ \loop -> do
      _ <- loopFirst loop (firstOptions NoInput)
      True <- tick loop tickOpts
      one <- byName loop "one"
      two <- byName loop "two"
      plannedId one `shouldBe` oneId
      plannedId two `shouldBe` twoId
      nextOf loop >>= (`shouldBe` ["two"])
      loopApply loop [WritesSource (plannedWrites one)]
      valueOf loop >>= (`shouldBe` Just 3)
      -- the error stays in the pending writes and is not handed back
      sortOn pendingChannel <$> loopPendingWrites loop
        >>= (`shouldBe` [PendingWrite twoId "__error__" err, PendingWrite oneId "value" (num 2)])
    -- the resume: two succeeds, the old and the new writes apply, 1 + 2 + 3 = 6
    withLoop (LoopOptions saver thread 25) $ \loop -> do
      _ <- loopFirst loop (firstOptions NoInput)
      True <- tick loop tickOpts
      two <- byName loop "two"
      -- only the unfinished task is run: the identifiers are the ones of the first run and the
      -- first node holds its old write, so it is not called a second time
      plannedId two `shouldBe` twoId
      nextOf loop >>= (`shouldBe` ["two"])
      one <- byName loop "one"
      plannedId one `shouldBe` oneId
      twWrites (plannedWrites one) `shouldBe` [("value", num 2)]
      loopSetTaskWrites loop (plannedId two) [("value", num 3)]
      afterTick loop (AfterTickOptions (SelectOne "value") (const (pure ())) Nothing DurabilitySync)
      valueOf loop >>= (`shouldBe` Just 6)
  where
    decodeInt :: Value -> Either LangGraphError Int
    decodeInt v = case Aeson.fromJSON v of
      Aeson.Success n -> Right n
      Aeson.Error _ -> Left EmptyChannel
    specs :: [SomeChannel Value]
    specs =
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
            { restoreName = "value"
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
        , firstSpecs = specs
        , firstInputChannels = SelectOne "input"
        , firstTriggerToNodes = Map.fromList [("input", ["one", "two"])]
        , firstEncode = encodeInt
        }
    newSaver :: IO (CheckpointSaver Value)
    newSaver =
      withAllowlist (serdeTags (Proxy :: Proxy Value)) . memoryCheckpointSaver
        <$> newMemorySaver checkpointSerdeConfig
