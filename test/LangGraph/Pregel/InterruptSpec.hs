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
import LangGraph.Pregel.Constants (nullTaskId)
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
spec = describe "LangGraph.Pregel.Loop interrupt" $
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
