-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The runnable steps of the graph engine and how to run them.
--
-- Holds @Runnable@, 'fromFunction', and @invoke@, which runs a step with a
-- configuration, filling in the defaults of an absent one; @withChainRun@,
-- which runs a body under one chain run of the callbacks of a configuration;
-- the 'ValueRunnable' of a runnable on generic values and 'toValue', which
-- converts a typed runnable to one, and the batching types 'BatchMode' and
-- 'BatchResult' with 'defaultBatch', 'batchResults' and 'batch', which run a
-- batch of values concurrently and keep the input order.
-- The configuration the runnables carry lives in 'LangChain.Core.Runnables.Config'.
-- The drawable graph of a runnable is built by 'runnableGraph' for a leaf,
-- 'sequenceGraph' for a sequence and 'parallelGraph' for a parallel map, and
-- the nodes and edges of the graph live in 'LangChain.Core.Runnables.Graph.Types'.
{-# LANGUAGE RankNTypes #-}

module LangChain.Core.Runnables.Base
  ( -- * A runnable step
    Runnable (..)
  , fromFunction
  , runnableLambda
  , runnableGenerator
  , LambdaResult (..)
  , AddChunks (addChunks)
  , invoke
  , -- * The chain run
    withChainRun
  , -- * The lifecycle listeners
    withListeners
  , RootListeners (..)
  , rootListenersTracer
  , Run (..)
  , -- * The value runnable and batching
    ValueRunnable
  , toValue
  , BatchMode (..)
  , BatchResult (..)
  , defaultBatch
  , batchResults
  , firstBatchFailure
  , batch
  , -- * The stream and the transform
    runnableStream
  , runnableTransform
  , -- * A sequence of runnables
    RunnableSequence
  , runnableSequence
  , sequenceConcat
  , sequenceSteps
  , sequenceFirst
  , sequenceMiddle
  , sequenceLast
  , sequenceToValue
  , -- * Mapping a runnable over a sequence
    runnableEach
  , -- * A parallel map of runnables
    runnableParallel
  , -- * Coercing a value into a runnable
    CoerceToRunnable (coerceToRunnable)
  , coerceGenerator
  , -- * Binding arguments and configuration
    Binding
  , ConfigPatch (..)
  , emptyConfigPatch
  , mkBinding
  , bindWith
  , bind
  , withConfig
  , bindingName
  , bindingArgs
  , bindingRunnable
  , -- * The drawable graph of a runnable
    runnableGraph
  , sequenceGraph
  , parallelGraph
  ) where


import Control.Concurrent.Async (async, wait)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (SomeException, fromException, throwIO, try)
import LangChain.Core.Runnables.Callbacks
  ( CallbackEvent (EvChainEnd, EvChainError, EvChainStart)
  , CallbackHandler (..)
  , CallbackManager (..)
  , EventMeta (..)
  , RunManager
  , RunId (..)
  , StartOptions (..)
  , chainEnd
  , chainError
  , childManager
  , defaultHandlerIgnore
  , defaultStartOptions
  , onChainStart
  )
import LangChain.Core.Runnables.Config
  (Error (..), RunnableConfig (..), configsForBatch, configCallbackManager, defaultRunnableConfig)
import LangChain.Core.Runnables.Graph.Types
  ( Edge (..)
  , Graph (..)
  , Node (..)
  , NodeData (..)
  , trimFirst
  , trimLast
  )
import LangChain.Core.Runnables.Iter (Stream (..), streamOfList, streamNext)
import LangChain.Core.Runnables.Utils (addValues)
import Data.Aeson (Value (..), FromJSON, fromJSON, Result (Success), ToJSON, toJSON, object, (.=))
import Data.Aeson.Key qualified as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import System.IO.Unsafe (unsafePerformIO)

-- | One step of a graph: it takes a value and produces a value.
--
-- The 'run' field is the optional configuration the runnable was created with,
-- and @invoke@ runs the step with a configuration, filling in the defaults of an
-- absent one. Invoking returns the output of the step, or the error it raised.
-- The runnable is parameterized by @c@, the type of a callback, so the
-- configuration it runs with is concrete and a batch can copy it once per
-- input.
data Runnable i o c = Runnable
  { -- | The optional configuration the runnable was created with.
    run :: !(Maybe (RunnableConfig c))
  , -- | The step the runnable runs: it takes a value and a configuration and
    -- returns the output of the step on the right, or the error it raised on the
    -- left, unchanged. The @invoke@ wrapper fills in the defaults of an absent
    -- configuration before calling it.
    step :: !(i -> RunnableConfig c -> Either Error o)
  , -- | The optional custom stream, which overrides the default stream of one
    -- chunk derived from the step's invoke. A generator lambda provides it so it
    -- can yield its chunks one by one instead of a single accumulated value.
    stream :: !(Maybe (RunnableConfig c -> i -> IO (Stream o)))
  , -- | The optional custom batch, which overrides the default batch that runs the
    -- step on each input at once. A sequence provides it so it invokes the batch of
    -- each step in order, passing the outputs of one step to the next, instead of
    -- batching the whole sequence as a single step.
    customBatch :: !(Maybe (RunnableConfig c -> BatchMode -> [i] -> IO [BatchResult o]))
  }

-- | Wrap a plain function as a @Runnable@.
--
-- The runnable is created with no configuration and ignores the configuration it
-- is invoked with, so it runs the function on the input and returns its result.
fromFunction :: (i -> o) -> Runnable i o c
fromFunction function = Runnable Nothing (\input _config -> Right (function input)) Nothing Nothing

-- | Accumulate the chunks yielded by a generator function into one value.
--
-- The method adds one chunk to an accumulator, keeping the chunk when the two
-- cannot be added; the default keeps the last chunk. 'Value' accumulates with
-- 'addValues', the way the chunks of a generator are merged.
class AddChunks a where
  -- | Add one chunk to an accumulator, keeping the chunk when they cannot be
  -- added.
  addChunks :: a -> a -> Either Error a
  -- | Keep the chunk: the default when the two values cannot be added.
  addChunks _ chunk = Right chunk

instance AddChunks Value where
  addChunks = addValues

instance AddChunks Int where
  addChunks x chunk = Right (x + chunk)

-- | The result of a lambda step.
--
-- A lambda function may return one of three results: a plain value, which is the
-- output of the step; a runnable, which is invoked recursively with the same
-- input and the recursion limit decreased by one; or the chunks of a generator
-- function, which are accumulated into the output for an invoke and yielded one
-- by one for a stream.
data LambdaResult i o c
  = -- | A plain value, the output of the step.
    LambdaValue o
  | -- | A runnable to be invoked recursively with the same input.
    LambdaRunnable (Runnable i o c)
  | -- | The chunks of a generator function.
    LambdaChunks [o]

-- | Wrap a lambda function as a @Runnable@.
--
-- The lambda function takes a configuration and an input and returns a
-- 'LambdaResult'. When the result is a plain value it is returned as the output;
-- when it is a runnable, that runnable is invoked with the same input and the
-- recursion limit of the configuration decreased by one, and a recursion limit of
-- '0' raises an error; when it is the chunks of a generator function, they are
-- accumulated into the output for an invoke and yielded one by one for a stream.
runnableLambda ::
  AddChunks o =>
  (RunnableConfig c -> i -> Either Error (LambdaResult i o c)) ->
  Runnable i o c
runnableLambda lambda =
  Runnable
    { run = Nothing
    , step = \input config -> case lambda config input of
        Left err -> Left err
        Right (LambdaValue output) -> Right output
        Right (LambdaRunnable r) -> invokeReturned r config input
        Right (LambdaChunks chunks) -> Right (accumulateChunks chunks)
    , stream = Just (\config input -> case lambda config input of
        Left err -> throwIO err
        Right (LambdaValue output) -> streamOfList [output]
        Right (LambdaRunnable r) ->
          let limit = recursionLimit config
          in if limit <= 0
               then throwIO (Error "Recursion limit reached.")
               else runnableStream r (config { recursionLimit = limit - 1 }) input
        Right (LambdaChunks chunks) -> streamOfList chunks
      )
    , customBatch = Nothing
    }
  where
    -- | Invoke a runnable returned by a lambda, raising an error when the
    -- recursion limit of the configuration is reached.
    invokeReturned :: Runnable i o c -> RunnableConfig c -> i -> Either Error o
    invokeReturned r config input =
      let limit = recursionLimit config
      in if limit <= 0
           then Left (Error "Recursion limit reached.")
           else invoke r (config { recursionLimit = limit - 1 }) input

-- | Wrap a generator function as a @Runnable@.
--
-- The generator function takes an input and returns the chunks it yields. On an
-- invoke the chunks are accumulated into the output with @accumulateChunks@; on
-- a stream they are yielded one by one, in the order of the list.
runnableGenerator :: AddChunks o => (i -> [o]) -> Runnable i o c
runnableGenerator generator =
  Runnable
    { run = Nothing
    , step = \input _config -> Right (accumulateChunks (generator input))
    , stream = Just (\_config input -> streamOfList (generator input))
    , customBatch = Nothing
    }

-- | Accumulate the chunks of a generator function into one value.
--
-- The chunks are added with 'addChunks', keeping the chunk when the next one
-- cannot be added; the default keeps the last chunk. An empty list of chunks
-- raises an error.
accumulateChunks :: AddChunks o => [o] -> o
accumulateChunks chunks = case foldl' addChunk (Nothing :: Maybe o) chunks of
  Nothing -> error "accumulateChunks: empty chunks"
  Just value -> value
  where
    addChunk :: AddChunks o => Maybe o -> o -> Maybe o
    addChunk acc chunk = case acc of
      Nothing -> Just chunk
      Just v -> case addChunks v chunk of
        Right summed -> Just summed
        Left _ -> Just chunk

-- | Run a @Runnable@ with a value and a configuration.
--
-- The value is passed to the runnable's step together with the configuration, and
-- the result is the output of the step on the right, or the error it raised on the
-- left, unchanged. The configuration is not merged with the runnable's stored one;
-- the configuration passed here is the one the step runs with.
invoke :: Runnable i o c -> RunnableConfig c -> i -> Either Error o
invoke runnable config input = case runnable of
  Runnable _ stepFn _ _ -> stepFn input config

-- | Run a body under one chain run of the callbacks of a configuration.
--
-- The run is named by the given name and starts from the callbacks, tags,
-- metadata and run identifier of the configuration. The body receives the run
-- manager and the configuration of a child run: its callbacks are replaced by
-- the child manager of the run, with an optional tag, and its run identifier is
-- cleared so the child starts its own run. On success the output of the body is
-- reported with 'chainEnd'; on failure the failure is reported with
-- 'chainError' and rethrown, so the caller sees the same failure.
withChainRun ::
  ToJSON a =>
  RunnableConfig CallbackHandler ->
  Text ->
  Value ->
  Maybe Text ->
  (RunManager -> RunnableConfig CallbackHandler -> IO a) ->
  IO a
withChainRun config name inputs childTag body = do
  manager <-
    onChainStart
      (configCallbackManager config)
      startOptions
      (object ["name" .= name])
      inputs
  let childConfig = config
        { callbacks = managerHandlers (childManager manager childTag)
        , runId = Nothing
        }
  outcome <- try (body manager childConfig)
  case outcome of
    Right result -> chainEnd manager (toJSON result) >> pure result
    Left failure -> chainError manager failure >> throwIO failure
  where
    startOptions =
      defaultStartOptions
        { startRunId =
            case runId config of
              Just identifier -> Just (RunId identifier)
              Nothing -> Nothing
          }

-- | The record of one run, as received by the lifecycle listeners.
--
-- A run is identified by its @RunId@ and its name, and carries the input it was
-- started with, the output it produced when it ended, the failure it raised when
-- it failed, and the tags and metadata of its run. The output and the failure are
-- 'Nothing' until the run ends or fails.
data Run = Run
  { -- | The identifier of the run.
    runIdentifier :: !RunId
  , -- | The name of the run.
    runName :: !Text
  , -- | The input the run was started with.
    runInput :: !Value
  , -- | The output the run produced when it ended.
    runOutput :: !(Maybe Value)
  , -- | The failure the run raised when it failed.
    runError :: !(Maybe SomeException)
  , -- | The tags of the run.
    runTags :: ![Text]
  , -- | The metadata of the run.
    runMetadata :: !(Map Text Value)
  }

-- | The lifecycle listeners of a run.
--
-- Each listener receives the @Run@ of the run it is attached to: the start
-- listener before the run, the end listener with the output, and the error
-- listener with the failure. A listener is a function, so it can record the runs
-- it is given.
data RootListeners = RootListeners
  { -- | The listener called before the run starts.
    onStart :: Run -> IO ()
  , -- | The listener called after the run ends, with its output.
    onEnd :: Run -> IO ()
  , -- | The listener called when the run fails, with its failure.
    onError :: Run -> IO ()
  }

-- | Build the callback handler that fires the lifecycle listeners of the root
-- run of a run tree.
--
-- The tracer records the first run it sees and calls the start listener with it;
-- it then calls the end listener with the run and its output, or the error
-- listener with the run and its failure, only for that root run. Runs other than
-- the root (the children of the run tree) are ignored.
rootListenersTracer :: RootListeners -> IO CallbackHandler
rootListenersTracer listeners = do
  rootRef <- newIORef (Nothing :: Maybe Run)
  pure CallbackHandler
    { handlerName = "rootListenersTracer"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \event ->
        case event of
          EvChainStart meta serialized input -> do
            current <- readIORef rootRef
            case current of
              Nothing ->
                let run =
                      Run
                        { runIdentifier = eventRunId meta
                        , runName = runNameOf serialized
                        , runInput = input
                        , runOutput = Nothing
                        , runError = Nothing
                        , runTags = eventTags meta
                        , runMetadata = eventMetadata meta
                        }
                in atomicModifyIORef' rootRef (\_ -> (Just run, Just run))
                   >> onStart listeners run
              Just _ -> pure ()
          EvChainEnd meta output -> do
            current <- readIORef rootRef
            case current of
              Just root
                | eventRunId meta == runIdentifier root ->
                    onEnd listeners (root { runOutput = Just output })
              _ -> pure ()
          EvChainError meta failure -> do
            current <- readIORef rootRef
            case current of
              Just root
                | eventRunId meta == runIdentifier root ->
                    onError listeners (root { runError = Just failure })
              _ -> pure ()
    }
  where
    -- | The name of a run, read from the serialized chain it was started with.
    runNameOf :: Value -> Text
    runNameOf (Object m) = case KeyMap.lookup (Key.fromText "name") m of
      Just (String name) -> name
      _ -> "unknown"
    runNameOf _ = "unknown"

-- | Attach lifecycle listeners to a runnable, naming the run it wraps.
--
-- The listeners are fired by the 'rootListenersTracer' attached to the
-- configuration of the run the wrapped runnable runs in: the start listener
-- before the call, the end listener with the output, and the error listener with
-- the failure. The tracer is appended to the callbacks of the configuration, so
-- the callbacks already present are kept. The run is started with the given name
-- and the wrapped runnable is invoked with the child configuration of the run, so
-- the listeners fire for the run of the whole wrapped runnable, and still inside
-- an existing chain group.
withListeners ::
  (ToJSON i, ToJSON o) =>
  Text ->
  RootListeners ->
  Runnable i o CallbackHandler ->
  Runnable i o CallbackHandler
withListeners name listeners inner =
  Runnable
    { run = Nothing
    , step = \input config ->
        unsafePerformIO $ do
          tracer <- rootListenersTracer listeners
          let listenerConfig = config { callbacks = callbacks config ++ [tracer] }
          outcome <-
            try
              ( withChainRun listenerConfig name (toJSON input) Nothing
                  (\_manager childConfig ->
                   case invoke inner childConfig input of
                     Right value -> pure value
                     Left err -> throwIO err) )
          case outcome of
            Right value -> pure (Right value)
            Left failure -> pure (Left (errorOf failure))
    , stream = Nothing
    , customBatch = Nothing
    }

-- | The runnable error carried by a failure of a listener run, or a default one
-- when the failure is not a runnable error.
errorOf :: SomeException -> Error
errorOf failure = case fromException failure of
  Just err -> err
  Nothing -> Error "Unknown listener failure"

-- | A @Runnable@ that takes and returns a 'Value'.
--
-- The 'Value' is the generic value of "aeson", which stands in for the generic
-- value of "data-data" (the original LangGraph type), since "data-data" is not
-- available to build this package here.
type ValueRunnable = Runnable Value Value ()

-- | Convert a typed runnable into a 'ValueRunnable'.
--
-- The 'ValueRunnable' takes and returns the generic value of "aeson": the input
-- value is parsed with the input type and the output is encoded with the output
-- type, so a typed step can enter a chain of values. For 'Value' itself the
-- "aeson" instances are the identity, so a chain of value steps pays nothing.
-- The optional configuration the runnable was created with is carried over to
-- the value runnable.
toValue :: (FromJSON i, ToJSON o) => Runnable i o () -> ValueRunnable
toValue runnable =
  Runnable (run runnable) step (toValueStream (stream runnable)) Nothing
  where
    step :: Value -> RunnableConfig () -> Either Error Value
    step input config = case fromJSON input of
      Success typedInput -> case invoke runnable config typedInput of
        Right output -> Right (toJSON output)
        Left err -> Left err
      -- The input is not a JSON value of the input type of the runnable.
      _ -> Left (Error "Cannot parse the input of the typed runnable.")
    -- | Carry the optional custom stream over, adapted to the generic value: the
    -- input value is parsed with the input type and every output chunk is encoded
    -- with the output type.
    toValueStream :: (FromJSON i, ToJSON o) => Maybe (RunnableConfig () -> i -> IO (Stream o))
                  -> Maybe (RunnableConfig () -> Value -> IO (Stream Value))
    toValueStream customStream = case customStream of
      Nothing -> Nothing
      Just customStreamFn -> Just $ \config value -> case fromJSON value of
        Success typedInput -> do
          stream <- customStreamFn config typedInput
          pure (mapStream (\chunk -> toJSON chunk) stream)
        -- The input is not a JSON value of the input type of the runnable.
        _ -> streamOfList []

-- | How a batch of values runs.
data BatchMode
  = -- | Run every input and, on the first failure, rethrow the error it raised,
    -- in the order of the batch.
    RaiseOnError
  | -- | Run every input and keep each position, a failed position holding the
    -- error it raised, so one failure leaves the others running.
    ReturnErrors
  deriving stock (Eq, Show)

-- | The result of one value in a batch.
--
-- A position holds the output of one value, and a failed position holds the error
-- that value raised, so a single failure leaves its position failed without
-- stopping the others.
data BatchResult o
  = -- | The output of the value.
    BatchOk o
  | -- | The error the value raised.
    BatchFailed Error
  deriving stock (Eq, Show)

-- | The result of running a step on one value of a batch.
--
-- The output of the step is wrapped in 'BatchOk', or the error it raised in
-- 'BatchFailed', so a batch keeps one position per value whatever the outcome.
runStep :: Runnable i o c -> RunnableConfig c -> i -> BatchResult o
runStep runnable config input = case invoke runnable config input of
  Right output -> BatchOk output
  Left err -> BatchFailed err

-- | Run one chunk of a batch: the step on each (configuration, input) pair at once,
-- waiting for every pair to settle, so at most the chunk size runs concurrently.
runChunk :: Runnable i o c -> [(RunnableConfig c, i)] -> IO [BatchResult o]
runChunk runnable group = do
  as <- mapM (\(cfg, input) -> async (pure (runStep runnable cfg input))) group
  mapM wait as

-- | Split a list into chunks of at most @n@ elements, keeping the order.
chunksOf :: Int -> [a] -> [[a]]
chunksOf n = reverse . go []
  where
    go acc [] = acc
    go acc rest =
      let (g, rest') = splitAt n rest
      in go (g : acc) rest'

-- | The primitive batch: it runs the runnable's step on every input, at most the
-- concurrency limit of the configuration at once, with the configuration of each
-- position, and returns one result per position, in the order of the inputs. A
-- failed step is a 'BatchFailed' at its position; the other steps still run. A
-- single input is invoked on the calling thread.
defaultBatch :: Runnable i o c -> [RunnableConfig c] -> [i] -> IO [BatchResult o]
defaultBatch runnable configs inputs =
  case zip configs inputs of
    [] -> pure []
    [(cfg, input)] -> pure [runStep runnable cfg input]
    _ -> do
      limit <- case configs of
        (cfg:_) -> pure (concurrencyLimit cfg)
        [] -> pure Nothing
      pairs <- pure (zip configs inputs)
      chunk <- case limit of
        Nothing -> pure (length pairs)
        Just n -> pure (max 1 n)
      go (chunksOf chunk pairs)
      where
        go cs = case cs of
          [] -> pure []
          (ch:chs) -> do
            r <- runChunk runnable ch
            rest <- go chs
            pure (r ++ rest)

-- | The first error of a batch of results, in the order of the batch.
firstBatchFailure :: [BatchResult o] -> Maybe Error
firstBatchFailure = go
  where
    go [] = Nothing
    go (BatchFailed err:_) = Just err
    go (BatchOk _ : rest) = go rest

-- | Fold a batch of results into the outputs in order, or the first error raised.
foldBatchResults :: [BatchResult o] -> Either Error [o]
foldBatchResults = go []
  where
    go acc [] = Right (reverse acc)
    go acc (BatchOk out : rest) = go (out : acc) rest
    go _ (BatchFailed err : _) = Left err

-- | Run a batch with a configuration, in a mode. 'ReturnErrors' returns one slot
-- per input, in order, with a failed slot holding the error it raised;
-- @RaiseOnError@ rethrows the first failure, in the order of the batch. A
-- runnable that carries a custom batch, such as a sequence, runs it instead of the
-- default batch, so it can invoke the batch of each of its steps in order.
batchResults :: Runnable i o c -> RunnableConfig c -> BatchMode -> [i] -> IO [BatchResult o]
batchResults runnable config mode inputs = case customBatch runnable of
  Just customBatch -> customBatch config mode inputs
  Nothing -> do
    results <- defaultBatch runnable (configsForBatch config inputs) inputs
    case mode of
      ReturnErrors -> pure results
      RaiseOnError -> case firstBatchFailure results of
        Nothing -> pure results
        Just err -> throwIO err

-- | Run a batch and return the outputs in the order of the inputs, or the first
-- error the batch raised, on the left.
batch :: Runnable i o c -> RunnableConfig c -> [i] -> IO (Either Error [o])
batch runnable config inputs = do
  results <- batchResults runnable config ReturnErrors inputs
  pure (foldBatchResults results)

-- | Stream a @Runnable@ with a value and a configuration.
--
-- The default stream is one chunk holding the result of the invoke: the value is
-- passed to the runnable's step with the configuration, and the output is yielded
-- as the single chunk of the stream. A step that fails raises the error it
-- raised, as 'batch' does with @RaiseOnError@.
runnableStream :: Runnable i o c -> RunnableConfig c -> i -> IO (Stream o)
runnableStream runnable config input = case stream runnable of
  Just customStream -> customStream config input
  -- | The default stream is one chunk holding the result of the invoke.
  Nothing -> case invoke runnable config input of
    Right output -> streamOfList [output]
    Left err -> throwIO err

-- | Transform a stream of values into a stream of outputs.
--
-- The default transform buffers the input stream and accumulates every chunk with
-- 'addValues', keeping the last chunk when the next one cannot be added, then
-- streams the accumulated value through 'runnableStream'. An empty stream yields
-- an empty stream. The input is of type 'Value' so the chunks can be added.
runnableTransform :: Runnable Value o c -> RunnableConfig c -> Stream Value -> IO (Stream o)
runnableTransform runnable config stream = do
  chunks <- readStream stream
  case chunks of
    [] -> streamOfList []
    _ -> runnableStream runnable config (accumulateValues chunks)

-- | Read every item of a stream, in order.
readStream :: Stream a -> IO [a]
readStream stream = do
  item <- streamNext stream
  case item of
    Nothing -> pure []
    Just x -> do
      rest <- readStream stream
      pure (x : rest)

-- | Build a stream that applies a function to every item of a stream.
--
-- The stream is a pull stream, so each read advances the input stream by one
-- item and applies the function to it, keeping the order and the end.
mapStream :: (a -> b) -> Stream a -> Stream b
mapStream function stream =
  Stream (do
    item <- streamNext stream
    case item of
      Nothing -> pure Nothing
      Just x -> pure (Just (function x))
    )

-- | Accumulate the chunks of a value stream into one value with 'addValues',
-- keeping the last chunk whenever the next one cannot be added.
accumulateValues :: [Value] -> Value
accumulateValues chunks = case foldl' addChunk (Nothing :: Maybe Value) chunks of
  Nothing -> Null
  Just value -> value
  where
    addChunk :: Maybe Value -> Value -> Maybe Value
    addChunk acc chunk = case acc of
      Nothing -> Just chunk
      Just v -> case addValues v chunk of
        Right summed -> Just summed
        Left _ -> Just chunk

-- | A sequence of runnables: the output of one is the input of the next.
--
-- The steps of the sequence are the value runnables in the order they run; the
-- first step, the middle steps and the last step are derived from the list. The
-- type of the intermediate values is unknown to the top level, so every step
-- takes and returns the generic value, the way the middle steps of a sequence
-- do. The sequence is invoked by passing the output of each step to the next,
-- its batch invokes the batch of each step in order, and its stream pipes the
-- transform of each step into the next.
data RunnableSequence = RunnableSequence
  { -- | All the steps of the sequence, in the order they run.
    sequenceSteps :: [ValueRunnable]
  }

-- | Build a sequence from a list of value runnables.
--
-- The steps run in the order of the list. An empty list raises an error: a
-- sequence needs at least one step.
runnableSequence :: [ValueRunnable] -> RunnableSequence
runnableSequence steps = case steps of
  [] -> error "runnableSequence: a sequence needs at least one step"
  _ -> RunnableSequence steps

-- | The first step of the sequence.
sequenceFirst :: RunnableSequence -> ValueRunnable
sequenceFirst s = case sequenceSteps s of
  (first : _) -> first
  [] -> error "sequenceFirst: the sequence has no steps"

-- | The middle steps of the sequence, between the first and the last step.
sequenceMiddle :: RunnableSequence -> [ValueRunnable]
sequenceMiddle = init . drop 1 . sequenceSteps

-- | The last step of the sequence.
sequenceLast :: RunnableSequence -> ValueRunnable
sequenceLast = last . sequenceSteps

-- | Compose two sequences into one, the output of one being the input of the
-- next.
--
-- The two sequences are flattened into one, keeping the order: the steps of the
-- left sequence are followed by the steps of the right sequence, so the first
-- step is the first step of the left, the middle steps are the middle steps of
-- the left followed by the first and middle steps of the right, and the last
-- step is the last step of the right.
sequenceConcat :: RunnableSequence -> RunnableSequence -> RunnableSequence
sequenceConcat left right = RunnableSequence (sequenceSteps left ++ sequenceSteps right)

-- | The value runnable of a sequence: it runs every step in order, passing the
-- output of each step to the next, and returns the output of the last step. Its
-- batch invokes the batch of each step in order, passing the outputs of one step
-- to the next, and its stream pipes the transform of each step into the next.
sequenceToValue :: RunnableSequence -> ValueRunnable
sequenceToValue s =
  Runnable
    { run = Nothing
    , step = \input config -> foldStepResults (sequenceSteps s) input config
    , stream = Just (sequenceStream s)
    , customBatch = Just (sequenceBatch s)
    }
  where
    -- | Run the steps in order, passing the output of each step to the next,
    -- returning the output of the last step or the first error a step raised.
    foldStepResults :: [ValueRunnable] -> Value -> RunnableConfig () -> Either Error Value
    foldStepResults [] input _config = Right input
    foldStepResults (step : rest) input config =
      case invoke step config input of
        Right output -> foldStepResults rest output config
        Left err -> Left err

-- | Batch a sequence step by step: invoke the batch of each step in order,
-- passing the outputs of one step to the next, so every step receives every
-- input and the order of the batch is preserved. In 'ReturnErrors' mode a failed
-- input keeps its position with the error the first step that failed on it
-- raised, and the later steps only receive the inputs the earlier steps kept.
-- In @RaiseOnError@ mode the first failure a step raised is rethrown at once.
sequenceBatch :: RunnableSequence -> RunnableConfig () -> BatchMode -> [Value] -> IO [BatchResult Value]
sequenceBatch s config mode inputs =
  go (sequenceSteps s) (map BatchOk inputs)
  where
    go [] state = pure state
    go (step:rest) state = do
      let okInputs = [value | BatchOk value <- state]
      results <- batchResults step config mode okInputs
      go rest (mergeState state results)

-- | Merge the results of one step of a sequence batch into the running state of
-- the batch: the positions the step failed on hold its errors, the positions it
-- kept hold its outputs, and the positions a previous step failed on are kept, so
-- one failure leaves its position failed without stopping the others.
mergeState :: [BatchResult o] -> [BatchResult o] -> [BatchResult o]
mergeState state results = reverse $ go state results []
  where
    go [] [] acc = acc
    go (BatchFailed err: rest) restResults acc = go rest restResults (BatchFailed err : acc)
    go (BatchOk _: rest) (result: restResults) acc = go rest restResults (result : acc)
    go _ _ _ = error "mergeState: the results of a step do not match its inputs"

-- | Stream a sequence by piping the transform of each step into the next: the
-- input stream is the single input, and the transform of every step is applied
-- to the stream the previous step produced, so a step that can emit before its
-- input ends streams its chunks one by one.
sequenceStream :: RunnableSequence -> RunnableConfig () -> Value -> IO (Stream Value)
sequenceStream s config input = do
  stream <- streamOfList [input]
  go (sequenceSteps s) stream
  where
    go [] stream = pure stream
    go (step:rest) stream = do
      transformed <- runnableTransform step config stream
      go rest transformed

-- | Map a runnable over a sequence of inputs.
--
-- The bound runnable is applied to every element of the input list, and the
-- result is the list of outputs in the order of the inputs. Each element is
-- invoked through the bound runnable, so its configuration and errors are
-- preserved.
runnableEach :: Runnable i o c -> Runnable [i] [o] c
runnableEach bound =
  Runnable
    { run = Nothing
    , step = \inputs config -> mapElements inputs config
    , stream = Nothing
    , customBatch = Nothing
    }
  where
    -- | Invoke the bound runnable on every element, in order, returning the list
    -- of outputs or the first error any element raised.
    mapElements inputs config =
      case inputs of
        [] -> Right []
        (input : rest) -> case invoke bound config input of
          Right output -> case mapElements rest config of
            Right outputs -> Right (output : outputs)
            Left err -> Left err
          Left err -> Left err

-- | A parallel map of runnables: it runs every entry on the same input and
-- returns an object mapping each entry key to the output of its runnable.
--
-- The entries are the value runnables of the map, in the order of the list, so
-- the output object keeps the keys of the map in that order. On an invoke the
-- entries are invoked one by one on the same input (the step of a runnable is
-- pure, so the entries cannot run concurrently there) and their outputs are
-- gathered into the object, returning the first error any entry raised. A batch
-- uses the default batch, so every input is handled by every entry at most the
-- concurrency limit of the configuration at once. On a stream every entry runs
-- concurrently, up to the concurrency limit of the configuration: each entry's
-- stream runs in the background, and once every entry is exhausted each chunk
-- an entry produces is emitted wrapped in an object holding only the entry's
-- key, so the chunks can be added together with 'addValues' to rebuild the final
-- map. An empty map returns an empty object.
runnableParallel :: [(Text, ValueRunnable)] -> ValueRunnable
runnableParallel entries =
  Runnable
    { run = Nothing
    , step = \input config -> parallelStep entries input config
    , stream = Just (parallelStream entries)
    , customBatch = Nothing
    }
  where
    -- | Invoke every entry on the same input, in the order of the entries,
    -- gathering the outputs into an object keyed by the entry keys, and
    -- returning the first error any entry raised.
    parallelStep :: [(Text, ValueRunnable)] -> Value -> RunnableConfig () -> Either Error Value
    parallelStep entryList input config =
      foldl' step (Right (object [])) entryList
      where
        step :: Either Error Value -> (Text, ValueRunnable) -> Either Error Value
        step acc (key, entry) = case acc of
          Left err -> Left err
          Right cur -> case invoke entry config input of
            Right output -> addValues cur (object [(Key.fromText key .= output)])
            Left err -> Left err

    -- | Stream a parallel map by running every entry concurrently, up to the
    -- concurrency limit: the entries of each group run in the background and
    -- append every chunk they produce to a shared buffer, and once every entry
    -- is exhausted the buffer is drained and every chunk is emitted, each
    -- wrapped in an object holding only the entry's key. The stream ends when
    -- every entry is exhausted.
    parallelStream :: [(Text, ValueRunnable)] -> RunnableConfig () -> Value -> IO (Stream Value)
    parallelStream entryList config input = do
      buffer <- newMVar ([] :: [(Text, Value)])
      limit <- case concurrencyLimit config of
        Nothing -> pure (length entryList)
        Just k  -> pure (max 1 k)
      mapM_ (\group -> runGroup buffer group config input) (chunksOf limit entryList)
      events <- modifyMVar buffer $ \es -> pure (es, es)
      streamOfList (map wrap events)

    -- | Run one group of entries at once: every entry of the group runs in the
    -- background and appends its chunks to the buffer, and the group ends when
    -- every entry of it is exhausted.
    runGroup :: MVar [(Text, Value)] -> [(Text, ValueRunnable)] -> RunnableConfig () -> Value -> IO ()
    runGroup buffer group config input = do
      handles <- mapM (\(key, entry) -> async (runEntry buffer key entry config input)) group
      mapM_ wait handles

    -- | Run the stream of an entry: append every chunk it produces to the
    -- buffer, until the stream is exhausted. An error the entry raises is
    -- raised when its handle is waited on.
    runEntry :: MVar [(Text, Value)] -> Text -> ValueRunnable -> RunnableConfig () -> Value -> IO ()
    runEntry buffer key entry config input = do
      entryStream <- runnableStream entry config input
      go entryStream
      where
        -- | Read one chunk of the entry's stream and append it to the
        -- buffer, until the stream is exhausted.
        go :: Stream Value -> IO ()
        go stream = do
          item <- streamNext stream
          case item of
            Just chunk -> do
              modifyMVar buffer $ \es -> pure (es ++ [(key, chunk)], ())
              go stream
            Nothing -> pure ()

    -- | Wrap a chunk of an entry in an object holding only the entry's key.
    wrap :: (Text, Value) -> Value
    wrap (key, chunk) = object [(Key.fromText key, chunk)]

-- | Coerce a runnable-like value into a 'ValueRunnable'.
--
-- A runnable is coerced into a value runnable with 'toValue'; a map of runnables
-- is coerced into one parallel step (see 'runnableParallel'); and a callable is
-- coerced into a lambda that runs the function on the input (see 'fromFunction').
-- A generator function is not coerced by this class, because it is also a
-- callable and the two would overlap; coerce it with 'coerceGenerator' instead.
class CoerceToRunnable a where
  -- | Coerce the value into a 'ValueRunnable'.
  coerceToRunnable :: a -> ValueRunnable

-- | A runnable coerces into a 'ValueRunnable' with 'toValue'.
instance (FromJSON i, ToJSON o) => CoerceToRunnable (Runnable i o ()) where
  coerceToRunnable = toValue

-- | A map of runnables coerces into one parallel step.
instance CoerceToRunnable (Map Text ValueRunnable) where
  coerceToRunnable m = runnableParallel (Map.toList m)

-- | A callable coerces into a lambda that runs the function on the input.
instance (FromJSON i, ToJSON o) => CoerceToRunnable (i -> o) where
  coerceToRunnable f = toValue (fromFunction f)

-- | Coerce a generator function into a 'ValueRunnable'.
--
-- A generator function is a callable that returns the list of chunks it yields;
-- it is coerced with 'runnableGenerator', which accumulates the chunks into the
-- output on an invoke and yields them one by one on a stream. It is a separate
-- function from the callable coercion because a generator function is also a
-- callable, so the two cannot be instances of the same type class without
-- overlapping.
coerceGenerator :: (FromJSON i, ToJSON o, AddChunks o) => (i -> [o]) -> ValueRunnable
coerceGenerator g = toValue (runnableGenerator g)

-- | The part of a configuration a binding carries: only the entries that were
-- set, so a merge can tell a set scalar from a default one.
--
-- The scalar entries are absent ('Nothing') when unset; tags, metadata and
-- callbacks combine on a merge.
data ConfigPatch c = ConfigPatch
  { -- | The recursion limit to apply, when set.
    patchRecursionLimit :: !(Maybe Int)
  , -- | The tags to add.
    patchTags :: ![Text]
  , -- | The metadata to add.
    patchMetadata :: ![(Text, Text)]
  , -- | The callbacks to add.
    patchCallbacks :: ![c]
  , -- | The concurrency limit to apply, when set.
    patchConcurrencyLimit :: !(Maybe Int)
  , -- | The run identifier to apply, when set.
    patchRunId :: !(Maybe Text)
  }

-- | A patch that sets nothing.
emptyConfigPatch :: ConfigPatch c
emptyConfigPatch = ConfigPatch Nothing [] [] [] Nothing Nothing

-- | Merge two patches: the later scalar wins, tags and callbacks combine in
-- order without repeating a tag, and the later metadata value wins per key.
mergePatches :: ConfigPatch c -> ConfigPatch c -> ConfigPatch c
mergePatches earlier later =
  ConfigPatch
    { patchRecursionLimit = patchRecursionLimit later `orElse` patchRecursionLimit earlier
    , patchTags = mergeTags (patchTags earlier) (patchTags later)
    , patchMetadata = mergeMetadata (patchMetadata earlier) (patchMetadata later)
    , patchCallbacks = patchCallbacks earlier ++ patchCallbacks later
    , patchConcurrencyLimit = patchConcurrencyLimit later `orElse` patchConcurrencyLimit earlier
    , patchRunId = patchRunId later `orElse` patchRunId earlier
    }

-- | The first value when present, else the second.
orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing y = y

-- | Combine two tag lists in order, dropping a tag already present.
mergeTags :: [Text] -> [Text] -> [Text]
mergeTags earlier later = earlier ++ filter (`notElem` earlier) later

-- | Combine two metadata lists, the later value winning for a shared key.
mergeMetadata :: [(Text, Text)] -> [(Text, Text)] -> [(Text, Text)]
mergeMetadata earlier later =
  filter (\(k, _) -> k `notElem` map fst later) earlier ++ later

-- | Merge a bound patch with the configuration of a call.
--
-- The configuration of the call is the later one: its tags and metadata combine
-- with the bound ones, and its scalar wins when it differs from the default; a
-- scalar the call left at its default takes the bound value.
applyPatch :: ConfigPatch c -> RunnableConfig c -> RunnableConfig c
applyPatch patch config =
  config
    { recursionLimit =
        if recursionLimit config /= recursionLimit defaultRunnableConfig
          then recursionLimit config
          else maybe (recursionLimit config) id (patchRecursionLimit patch)
    , tags = mergeTags (patchTags patch) (tags config)
    , metadata = mergeMetadata (patchMetadata patch) (metadata config)
    , callbacks = patchCallbacks patch ++ callbacks config
    , concurrencyLimit = concurrencyLimit config `orElse` patchConcurrencyLimit patch
    , runId = runId config `orElse` patchRunId patch
    }

-- | A runnable with bound arguments and a bound configuration.
--
-- The underlying runnable is built from the bound arguments, so a step can read
-- them. The binding reports under the name of the underlying runnable.
data Binding i o c = Binding
  { -- | The name of the underlying runnable, which the binding reports under.
    bindingName :: !Text
  , -- | The bound arguments, passed to every invoke, batch and stream.
    bindingArgs :: !(Map Text Value)
  , bindingPatch :: !(ConfigPatch c)
  , bindingBase :: Map Text Value -> Runnable i o c
  }

-- | Build a binding with no argument and no configuration from the name of the
-- underlying runnable and a function from the bound arguments to it.
mkBinding :: Text -> (Map Text Value -> Runnable i o c) -> Binding i o c
mkBinding name base = Binding name Map.empty emptyConfigPatch base

-- | The one wrapper behind 'bind' and 'withConfig': merge arguments and a
-- configuration into a binding. The later argument wins for a shared key, and
-- the patches merge with the later scalar winning and tags and metadata combining.
bindWith :: Map Text Value -> ConfigPatch c -> Binding i o c -> Binding i o c
bindWith args patch binding =
  binding
    { bindingArgs = Map.union args (bindingArgs binding)
    , bindingPatch = mergePatches (bindingPatch binding) patch
    }

-- | Bind extra arguments to a runnable.
bind :: Map Text Value -> Binding i o c -> Binding i o c
bind args = bindWith args emptyConfigPatch

-- | Bind a configuration to a runnable.
withConfig :: ConfigPatch c -> Binding i o c -> Binding i o c
withConfig = bindWith Map.empty

-- | The runnable of a binding: every invoke, batch and stream passes the bound
-- arguments to the underlying runnable and merges the bound configuration with
-- the configuration of the call.
bindingRunnable :: Binding i o c -> Runnable i o c
bindingRunnable binding =
  Runnable
    { run = Nothing
    , step = \input config -> invoke inner (merged config) input
    , stream = Just (\config input -> runnableStream inner (merged config) input)
    , customBatch = Just (\config mode inputs -> batchResults inner (merged config) mode inputs)
    }
  where
    inner = bindingBase binding (bindingArgs binding)
    merged = applyPatch (bindingPatch binding)

-- | The drawable graph of a leaf runnable: the three-node chain of the input
-- schema, the runnable and the output schema, named after the runnable:
-- @<name>Input@, @<name>@ and @<name>Output@, with two edges between them.
--
-- The runnable node holds the runnable as a generic value, and the input and
-- output schema nodes carry the name of their schema. The graph is not
-- trimmed: a leaf keeps its input and output schema nodes.
runnableGraph :: Text -> ValueRunnable -> Graph
runnableGraph name _runnable =
  Graph
    { graphNodes = Map.fromList
        [ (input, Node input input (Just (NodeSchema input)) Nothing)
        , (name, Node name name (Just (NodeRunnable Null)) Nothing)
        , (output, Node output output (Just (NodeSchema output)) Nothing)
        ]
    , graphEdges = [Edge input name Nothing False, Edge name output Nothing False]
    }
  where
    input = name <> "Input"
    output = name <> "Output"

-- | The drawable graph of a sequence of runnables: the chain of the input
-- schema, the steps and the output schema, @<name>Input@, @<name>_1@, ...,
-- @<name>_n@, @<name>Output@, with one edge between consecutive nodes, trimmed
-- of its first and last schema nodes, so that the graph is the chain of the
-- steps @<name>_1@, ..., @<name>_n@.
--
-- The steps are named after the sequence, numbered from one in the order they
-- run, and hold the runnable as a generic value. The input and output schema
-- nodes are trimmed when they have a single edge to their neighbour, so a
-- sequence of one step is a single node.
sequenceGraph :: Text -> RunnableSequence -> Graph
sequenceGraph name sequence' =trimLast . trimFirst $
  Graph
    { graphNodes = Map.fromList $
        [ (input, Node input input (Just (NodeSchema input)) Nothing)
        , (output, Node output output (Just (NodeSchema output)) Nothing)
        ]
          ++ [ (step i, Node (step i) (step i) (Just (NodeRunnable Null)) Nothing)
             | i <- [1 .. length steps]
             ]
    , graphEdges = [Edge input (step 1) Nothing False]
        ++ [Edge (step i) (step (i + 1)) Nothing False | i <- [1 .. length steps - 1]]
        ++ [Edge (step (length steps)) output Nothing False]
    }
  where
    input = name <> "Input"
    output = name <> "Output"
    step :: Int -> Text
    step i = name <> "_" <> T.pack (show i)
    steps = sequenceSteps sequence'

-- | The drawable graph of a parallel map of runnables: the fan-in and fan-out
-- of the input schema to every entry and of every entry to the output schema:
-- @Parallel\<k1,k2,...\>Input@, the entries named after their keys, and
-- @Parallel\<k1,k2,...\>Output@, with one edge from the input to each entry
-- and one edge from each entry to the output.
--
-- The entries hold the runnable as a generic value. The input and output
-- schema nodes are trimmed when they have a single edge to their neighbour,
-- which is never the case for more than one entry, so the graph keeps them.
parallelGraph :: [(Text, ValueRunnable)] -> Graph
parallelGraph entries = trimLast . trimFirst $
  Graph
    { graphNodes = Map.fromList $
        [ (input, Node input input (Just (NodeSchema input)) Nothing)
        , (output, Node output output (Just (NodeSchema output)) Nothing)
        ]
          ++ [ (key, Node key key (Just (NodeRunnable Null)) Nothing)
             | (key, _) <- entries
             ]
    , graphEdges = [Edge input key Nothing False | (key, _) <- entries]
        ++ [Edge key output Nothing False | (key, _) <- entries]
    }
  where
    name = "Parallel<" <> T.intercalate "," (map fst entries) <> ">"
    input = name <> "Input"
    output = name <> "Output"
