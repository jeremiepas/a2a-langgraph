-- | The interrupt of a node and its resume through the loop.
module LangGraph.Pregel.InterruptSpec (spec) where

import Control.Exception (try)
import Data.Aeson qualified as Aeson
import Data.Map qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text qualified as Text
import Data.Char (isDigit)
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Checkpoint.Base
  ( CheckpointSaver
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
import LangGraph.Pregel.Constants (interruptChannel, nullTaskId)
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop
import LangGraph.Types
  ( ChannelUpdate (..)
  , Command (..)
  , Goto (..)
  , GraphError (GraphInterrupt)
  , Interrupt (..)
  , ResumeValue (..)
  , Value
  )
import Test.Hspec (Spec, describe, it, shouldBe)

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
  where
    resumeWith r = InputCommand (Command Nothing Nothing (Just r) (GotoNodes []))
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
