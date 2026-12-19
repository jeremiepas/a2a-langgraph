-- | The interrupt of a node and its resume through the loop.
module LangGraph.Pregel.InterruptSpec (spec) where

import Control.Exception (try)
import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text qualified as Text
import Data.Char (isDigit)
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Checkpoint.Base
  ( CheckpointMetadata (..)
  , CheckpointSaver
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
import LangGraph.Errors (LangGraphError (EmptyChannel, GraphError))
import LangGraph.Interrupt (interrupt)
import LangGraph.Pregel.Algo (BreakpointSelector (..), PlannedTask (..), PregelTaskWrites (..))
import LangGraph.Pregel.Constants (interruptChannel, nullTaskId)
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop
import LangGraph.Types
  ( ChannelUpdate (..)
  , Command (..)
  , Durability (..)
  , Goto (..)
  , GraphError (GraphInterrupt)
  , Interrupt (..)
  , ResumeValue (..)
  , Value
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | Where a run of the two-node chain paused.
data Paused = PausedBefore | PausedAfter
  deriving stock (Eq, Show)

-- | The tests of the interrupt of a node.
spec :: Spec
spec = describe "LangGraph.Pregel.Loop interrupt" $ do
  it "two questions in one node are answered in order" $ do
    saver <- newSaver
    let thread = rootConfig (ThreadId "two")
        node context = do
          a <- interrupt context (Aeson.object ["value" Aeson..= (1 :: Int)])
          b <- interrupt context (Aeson.object ["value" Aeson..= (2 :: Int)])
          pure (Aeson.toJSON [a, b])
        invoke input = withLoop (LoopOptions saver thread 25) $ \loop -> do
          _ <- loopFirst loop (firstOptions input)
          True <- tick loop tickOpts
          [task] <- loopTasks loop
          ti <- loopTaskInterrupts loop task
          raised <- try (node (tiContext ti))
          case raised of
            Right answers -> pure (Right answers)
            Left (GraphInterrupt interrupts) -> do
              paused <- try (loopInterruptAll loop [(task, ti, interrupts)])
              case paused of
                Left (GraphError (GraphInterrupt is)) -> pure (Left (map interruptValue is))
                Left other -> fail (show other)
                Right () -> fail "the run did not pause"
            Left other -> fail (show other)
    first <- invoke (InputValue (Aeson.toJSON (0 :: Int)))
    first `shouldBe` Left [Aeson.object ["value" Aeson..= (1 :: Int)]]
    second <- invoke (resumeWith (ResumeOne (Aeson.String "answer 1")))
    second `shouldBe` Left [Aeson.object ["value" Aeson..= (2 :: Int)]]
    final <- invoke (resumeWith (ResumeOne (Aeson.String "answer 2")))
    -- the state of the Python test appends the update " foofoo " to the starting "DE"
    let joined = case final of
          Right (Aeson.Array xs) -> Text.unwords [t | Aeson.String t <- foldr (:) [] xs]
          _ -> ""
    Aeson.object ["my_key" Aeson..= ("DE" <> " foofoo " <> joined)]
      `shouldBe` Aeson.object ["my_key" Aeson..= ("DE foofoo answer 1 answer 2" :: Text.Text)]
  it "refuses a null answer and a bare answer while several interrupts wait" $ do
    saver <- newSaver
    let thread = rootConfig (ThreadId "several")
        run input action = withLoop (LoopOptions saver thread 25) $ \loop -> do
          _ <- loopFirst loop (firstOptions input)
          action loop
        waiting taskId interruptKey loop =
          loopPutWrites
            loop
            (PutWritesOptions {putFinalize = const id, putEmitOutput = \_ _ -> pure ()})
            taskId
            [(interruptChannel, Aeson.toJSON [Aeson.object ["value" Aeson..= Aeson.Null, "id" Aeson..= (interruptKey :: Text.Text)]])]
    run (InputValue (Aeson.toJSON (0 :: Int))) (\_ -> pure ())
    nullAnswer <- try (run (resumeWith (ResumeOne Aeson.Null)) (\_ -> pure ()))
    case nullAnswer of
      Left LoopNullResume -> pure ()
      other -> fail ("expected a null resume refusal, got " <> either show (const "success") other)
    run NoInput (\loop -> waiting "t1" "id-a" loop >> waiting "t2" "id-b" loop)
    bare <- try (run (resumeWith (ResumeOne (Aeson.String "x"))) (\_ -> pure ()))
    case bare of
      Left (LoopAmbiguousResume ids) -> ids `shouldBe` ["id-a", "id-b"]
      other -> fail ("expected an ambiguous resume refusal, got " <> either show (const "success") other)
    byId <- try (run (resumeWith (ResumeById (Map.fromList [("id-a", Aeson.String "x")]))) (\_ -> pure ()))
    case byId of
      Left e -> fail ("a resume by identifier was refused: " <> show (e :: LoopError))
      Right () -> pure ()
  it "a node asks again until the answer is valid" $ do
    saver <- newSaver
    let thread = rootConfig (ThreadId "age")
        resume answer =
          InputCommand (Command Nothing Nothing (Just (ResumeOne (Aeson.String answer))) (GotoNodes []))
        invoke input = withLoop (LoopOptions saver thread 25) $ \loop -> do
          _ <- loopFirst loop (firstOptions input)
          True <- tick loop tickOpts
          [task] <- loopTasks loop
          ti <- loopTaskInterrupts loop task
          raised <- try (ageNode (tiContext ti))
          case raised of
            Right age -> pure (Right age)
            Left (GraphInterrupt interrupts) -> do
              paused <- try (loopInterrupt loop task ti interrupts)
              case paused of
                Left (GraphError (GraphInterrupt is)) -> pure (Left (map interruptValue is))
                Left other -> fail (show other)
                Right () -> fail "the run did not pause"
            Left other -> fail (show other)
    -- the thread starts with an input, then the question is asked three times
    first <- invoke (InputValue (Aeson.toJSON (0 :: Int)))
    first `shouldBe` Left [Aeson.String "How old are you?"]
    second <- invoke (resume "13")
    second `shouldBe` Left [Aeson.String "invalid response"]
    third <- invoke (resume "15")
    third `shouldBe` Left [Aeson.String "invalid response"]
    -- the answers consumed so far are stored in the resume slot of the task
    pending <- withLoop (LoopOptions saver thread 25) $ \loop -> do
      _ <- loopFirst loop (firstOptions NoInput)
      loopPendingWrites loop
    [pendingValue w | w <- pending, pendingChannel w == "__resume__", pendingTaskId w /= nullTaskId]
      `shouldBe` [Aeson.toJSON [Aeson.String "13", Aeson.String "15"]]
    final <- invoke (resume "19")
    fmap (\age -> Aeson.object ["node" Aeson..= age]) final
      `shouldBe` Right (Aeson.object ["node" Aeson..= Aeson.object ["age" Aeson..= (19 :: Int)]])
  it "a breakpoint before the first node delays it by one resume" $ do
    saver <- newSaver
    ran <- newIORef []
    let thread = rootConfig (ThreadId "before")
        before = Just (NamedNodes ["node1"])
    -- the first invocation pauses before node1 and changes nothing
    paused <- chainRun saver thread ran (InputValue (Aeson.toJSON (1 :: Int))) before Nothing
    paused `shouldBe` Left PausedBefore
    readIORef ran >>= (`shouldBe` [])
    -- the resume runs node1, then node2: the breakpoint does not fire again
    done <- chainRun saver thread ran (resumeWith (ResumeOne (Aeson.String "node1"))) before Nothing
    done `shouldBe` Right ()
    readIORef ran >>= (`shouldBe` ["node1", "node2"])
  it "an after-breakpoint pauses after the saved checkpoint" $ do
    saver <- newSaver
    ran <- newIORef []
    let thread = rootConfig (ThreadId "after")
        after = Just (NamedNodes ["node1"])
    paused <- chainRun saver thread ran (InputValue (Aeson.toJSON (1 :: Int))) Nothing after
    paused `shouldBe` Left PausedAfter
    readIORef ran >>= (`shouldBe` ["node1"])
    -- the loop checkpoint of node1 was saved before the pause
    sources <- withLoop (LoopOptions saver thread 25) $ \loop -> do
      _ <- loopFirst loop (chainFirst NoInput)
      metadataSource <$> loopMetadata loop
    sources `shouldBe` Just SourceLoop
    done <- chainRun saver thread ran NoInput Nothing after
    done `shouldBe` Right ()
    readIORef ran >>= (`shouldBe` ["node1", "node2"])
  it "a breakpoint fires only when a channel version advanced" $ do
    saver <- newSaver
    ran <- newIORef []
    let thread = rootConfig (ThreadId "advanced")
        every = Just AllNodes
    -- a fresh input advanced a version: the star breakpoint fires
    first <- chainRun saver thread ran (InputValue (Aeson.toJSON (1 :: Int))) every Nothing
    first `shouldBe` Left PausedBefore
    -- the resume marks every version seen: node1 runs, and the advance it makes stops node2
    second <- chainRun saver thread ran NoInput every Nothing
    second `shouldBe` Left PausedBefore
    readIORef ran >>= (`shouldBe` ["node1"])
    third <- chainRun saver thread ran NoInput every Nothing
    third `shouldBe` Right ()
    readIORef ran >>= (`shouldBe` ["node1", "node2"])
  where
    resumeWith r = InputCommand (Command Nothing Nothing (Just r) (GotoNodes []))
    -- a chain: node1 reads @input@ and writes @mid@, node2 reads @mid@ and writes @out@
    chainRun saver thread ran input before after =
      withLoop (LoopOptions saver thread 25) $ \loop -> do
        _ <- loopFirst loop (chainFirst input)
        let tickOptions =
              TickOptions
                { tickNodes = [("node1", ["input"]), ("node2", ["mid"])]
                , tickSends = const []
                , tickInterruptBefore = before
                , tickDrain = pure Nothing
                , tickEmit = const (pure ())
                }
            afterOptions =
              AfterTickOptions
                { afterOutput = SelectOne "out"
                , afterEmitValues = const (pure ())
                , afterInterruptAfter = after
                , afterDurability = DurabilitySync
                }
            go = do
              more <- try (tick loop tickOptions)
              case more of
                Left (GraphError (GraphInterrupt _)) -> pure (Left PausedBefore)
                Left other -> fail (show other)
                Right False -> pure (Right ())
                Right True -> do
                  tasks <- loopTasks loop
                  mapM_
                    ( \t -> do
                        let name = twName (plannedWrites t)
                        modifyIORef' ran (<> [name])
                        loopSetTaskWrites loop (plannedId t) [(if name == "node1" then "mid" else "out", Aeson.toJSON (1 :: Int))]
                    )
                    tasks
                  stepped <- try (afterTick loop afterOptions)
                  case stepped of
                    Left (GraphError (GraphInterrupt _)) -> pure (Left PausedAfter)
                    Left other -> fail (show other)
                    Right () -> go
        go
    chainSpecs :: [SomeChannel Value]
    chainSpecs =
      [ SomeChannel
          ChannelRestoreSpec
            { restoreName = name
            , restoreChannel = newLastValue name :: LastValue Int
            , restoreNeedsHistory = False
            , restoreDecodeStored = decodeInt
            , restoreDecodeWrite = fmap ChannelUpdateValue . decodeInt
            }
      | name <- ["input", "mid", "out"]
      ]
    chainFirst input =
      FirstOptions
        { firstInput = input
        , firstRunId = Nothing
        , firstSpecs = chainSpecs
        , firstInputChannels = SelectOne "input"
        , firstTriggerToNodes = Map.fromList [("input", ["node1"]), ("mid", ["node2"])]
        , firstEncode = encodeInt
        }
    -- the node of the Python test: ask, then ask again while the answer is not an adult age
    ageNode context = do
      answer <- interrupt context (Aeson.String "How old are you?")
      age <- loopAnswer answer
      pure (Aeson.object ["age" Aeson..= age])
      where
        loopAnswer :: Value -> IO Int
        loopAnswer answer = case answer of
          Aeson.String t
            | not (Text.null t) && Text.all isDigit t
            , let age = read (Text.unpack t) :: Int
            , age >= 18 ->
                pure age
          _ -> interrupt context (Aeson.String "invalid response") >>= loopAnswer
    tickOpts =
      TickOptions
        { tickNodes = [("node", ["input"])]
        , tickSends = const []
        , tickInterruptBefore = Nothing
        , tickDrain = pure Nothing
        , tickEmit = const (pure ())
        }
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
        , firstTriggerToNodes = Map.fromList [("input", ["node"])]
        , firstEncode = encodeInt
        }
    newSaver :: IO (CheckpointSaver Value)
    newSaver =
      withAllowlist (serdeTags (Proxy :: Proxy Value)) . memoryCheckpointSaver
        <$> newMemorySaver checkpointSerdeConfig
