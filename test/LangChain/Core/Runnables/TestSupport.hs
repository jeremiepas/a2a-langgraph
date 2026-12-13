-- | The helpers shared by the runnable test modules: two exception types that
-- stand for Python's @ValueError@ and @RuntimeError@, integer and text
-- lambdas, a thread-safe recording callback handler and the readers of the
-- chain events it records.
module LangChain.Core.Runnables.TestSupport
  ( ValueError (..)
  , RuntimeError (..)
  , isValueError
  , isRuntimeError
  , intLambda
  , intLambdaIO
  , recorder
  , handlersConfig
  , ChainStart (..)
  , chainStarts
  , chainEnds
  , chainErrors
  , within
  , number
  , inFlightCounter
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import Control.Exception (Exception, SomeException, bracket_, fromException)
import Data.Aeson (Value (..))
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , RunId
  , defaultHandlerIgnore
  )
import LangChain.Core.Runnables
  ( Runnable
  , RunnableConfig (..)
  , ValueRunnable
  , defaultRunnableConfig
  , runnableLambda
  , toValue
  , withName
  )
import System.Timeout (timeout)

-- | Python's @ValueError@.
newtype ValueError = ValueError Text
  deriving stock (Eq, Show)

instance Exception ValueError

-- | Python's @RuntimeError@.
newtype RuntimeError = RuntimeError Text
  deriving stock (Eq, Show)

instance Exception RuntimeError

-- | Whether a failure is a 'ValueError'.
isValueError :: SomeException -> Bool
isValueError failure = isJust (fromException failure :: Maybe ValueError)

-- | Whether a failure is a 'RuntimeError'.
isRuntimeError :: SomeException -> Bool
isRuntimeError failure = isJust (fromException failure :: Maybe RuntimeError)

-- | A named value lambda over integers.
intLambda :: Text -> (Int -> Int) -> ValueRunnable
intLambda name function = intLambdaIO name (pure . function)

-- | A named value lambda over integers with an effect.
intLambdaIO :: Text -> (Int -> IO Int) -> ValueRunnable
intLambdaIO name function =
  withName name (toValue (runnableLambda (\x _ -> function x) :: Runnable Int Int))

-- | A handler that records every event it receives, safely across threads,
-- and the action that reads the recorded events in order. The name must be
-- unique within one configuration, because a manager keeps one handler per
-- name.
recorder :: Text -> IO (CallbackHandler, IO [CallbackEvent])
recorder name = do
  ref <- newIORef []
  let handler =
        CallbackHandler
          { handlerName = name
          , handlerIgnore = defaultHandlerIgnore
          , handlerRaiseError = False
          , handlerOn = \event -> atomicModifyIORef' ref (\events -> (event : events, ()))
          }
  pure (handler, reverse <$> readIORef ref)

-- | A configuration that carries the given handlers.
handlersConfig :: [CallbackHandler] -> RunnableConfig
handlersConfig handlers = defaultRunnableConfig {rcCallbacks = HandlerList handlers}

-- | The start of a chain run as a handler saw it.
data ChainStart = ChainStart
  { startName :: Maybe Text
  , startRunId :: RunId
  , startParent :: Maybe RunId
  , startTags :: [Text]
  }
  deriving stock (Eq, Show)

-- | The chain starts among the events, in order.
chainStarts :: [CallbackEvent] -> [ChainStart]
chainStarts events =
  [ ChainStart (eventName meta) (eventRunId meta) (eventParentRunId meta) (eventTags meta)
  | EvChainStart meta _ _ <- events
  ]

-- | The chain ends among the events, with their outputs, in order.
chainEnds :: [CallbackEvent] -> [(RunId, Value)]
chainEnds events = [(eventRunId meta, outputs) | EvChainEnd meta outputs <- events]

-- | The run identifiers of the chain errors among the events, in order.
chainErrors :: [CallbackEvent] -> [RunId]
chainErrors events = [eventRunId meta | EvChainError meta _ <- events]

-- | Run an action that must finish within five seconds.
within :: IO a -> IO a
within action =
  timeout 5000000 action >>= maybe (fail "the action did not finish within five seconds") pure

-- | A JSON number.
number :: Integer -> Value
number = Number . fromInteger

-- | A counter of the invocations in flight and the largest value it reached:
-- the wrapper to put around one invocation, and the reader of the maximum.
inFlightCounter :: IO (IO a -> IO a, IO Int)
inFlightCounter = do
  state <- newMVar (0 :: Int, 0 :: Int)
  let enter = modifyMVar_ state (\(current, peak) -> pure (current + 1, max peak (current + 1)))
      leave = modifyMVar_ state (\(current, peak) -> pure (current - 1, peak))
      wrap action = bracket_ enter leave (threadDelay 20000 >> action)
  pure (wrap, snd <$> readMVar state)
