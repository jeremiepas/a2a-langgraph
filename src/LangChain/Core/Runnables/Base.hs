-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The call interface of a runnable and the combinators of @runnables/base.py@.
--
-- 'invoke', 'batch', 'stream' and 'transform' take an optional configuration
-- and complete it with 'ensureConfig' before calling the field of the
-- t'Runnable' record, so every call sees tags, metadata, callbacks, a recursion
-- limit and a maximum concurrency. Every argument list reads: the runnable,
-- then the input, then the configuration.
--
-- Every combinator reports to the callbacks of its configuration through one
-- helper, 'withChainRun' (or 'streamWithChainRun' for a stream), which is the
-- @_call_with_config@ of Python: it starts one chain run on the callback
-- manager of the configuration, named after the configuration's run name or
-- else the runnable, reports the output or the failure, and gives the body the
-- run manager so each nested call receives a configuration patched with a
-- child manager ('childConfig'). A sequence step gets the tag @seq:step:<n>@
-- and a parallel entry @map:key:<key>@; the tag is given to the child manager,
-- so it is not inherited by the grandchildren. A run identifier in a
-- configuration is the identifier of the run that configuration starts.
--
-- A batch runs its inputs on threads under a 'Control.Concurrent.QSem.QSem' of the configuration's
-- maximum concurrency and keeps the input order; a parallel map runs its
-- entries the same way, and its stream emits the chunks of every entry as they
-- arrive.
module LangChain.Core.Runnables.Base
  ( -- * The call interface
    invoke
  , batch
  , batchResults
  , batchWithConfigs
  , stream
  , transform
    -- * Building a runnable
  , mkRunnable
  , withName
  , defaultBatch
  , defaultStream
  , defaultTransform
    -- * The chain run of a call
  , startChainRun
  , withChainRun
  , streamWithChainRun
  , childConfig
    -- * Lambdas and generators
  , runnableLambda
  , LambdaResult (..)
  , runnableLambdaResult
  , runnableGenerator
    -- * Values
  , toValue
    -- * Sequences
  , RunnableSequence
  , runnableSequence
  , sequenceConcat
  , sequenceSteps
  , sequenceFirst
  , sequenceMiddle
  , sequenceLast
  , sequenceToValue
    -- * Each element of a list
  , runnableEach
    -- * Parallel maps
  , runnableParallel
    -- * Coercion
  , CoerceToRunnable (..)
  , coerceGenerator
    -- * Binding arguments and configuration
  , Binding
  , mkBinding
  , bound
  , bind
  , withConfig
  , bindingArgs
  , bindingConfig
  , bindingRunnable
    -- * Lifecycle listeners
  , Listeners (..)
  , noListeners
  , withListeners
    -- * The drawable graph of a runnable
  , runnableGraph
  , sequenceGraph
  , parallelGraph
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (modifyMVar, newMVar)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (Exception (..), SomeException (..), bracket_, evaluate, throwIO, try)
import Control.Monad (foldM, forM, forM_, when)
import Data.Aeson (FromJSON, Result (..), ToJSON, Value (..), fromJSON, object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Text (encodeToLazyText)
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Lazy as LazyText
import Data.Time.Clock (getCurrentTime)
import qualified Data.Vector as Vector
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , LlmResponse (..)
  , RunId (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Callbacks.Config
  ( ConfigPatch (..)
  , RunnableConfig (..)
  , configCallbackManager
  , configRecursionLimit
  , configsForBatch
  , defaultRunnableConfig
  , ensureConfig
  , mergeConfigs
  , patchConfig
  )
import LangChain.Core.Callbacks.Manager
  ( RunManager
  , StartOptions (..)
  , chainEnd
  , chainError
  , childManager
  , defaultStartOptions
  , freshRunId
  , onChainStart
  )
import LangChain.Core.Runnables.Graph.Types
  ( Edge (..)
  , Graph (..)
  , Node (..)
  , NodeData (..)
  , trimFirst
  , trimLast
  )
import LangChain.Core.Runnables.Iter (emptyStream, mapStream, streamOfList, streamToList)
import LangChain.Core.Runnables.Types
  ( BatchMode (..)
  , BatchResult (..)
  , Runnable (..)
  , RunnablesError (..)
  , ValueRunnable
  , batchResultEither
  )
import LangChain.Core.Runnables.Utils (AddChunks (..), accumulateChunks)
import LangChain.Core.Tracers.Schemas (Run (..), RunType (..))
import LangChain.Core.Tracers.Stream.Source (Stream (..))

-- The call interface ---------------------------------------------------------

-- | Complete an absent or partial configuration with the defaults of
-- 'ensureConfig'.
completeConfig :: Maybe RunnableConfig -> RunnableConfig
completeConfig = ensureConfig defaultRunnableConfig

-- | Invoke a runnable on one input.
--
-- An absent configuration is completed with the defaults of 'ensureConfig':
-- no tag, no metadata, no callback, the recursion limit of twenty-five and no
-- concurrency limit. The failure of the invoked code is raised unchanged.
invoke :: Runnable i o -> i -> Maybe RunnableConfig -> IO o
invoke runnable input config = runnableInvoke runnable input (completeConfig config)

-- | Batch a runnable over several inputs and return the outputs in input
-- order.
--
-- The configuration is copied for each input with 'configsForBatch', so its
-- run identifier applies to the first input only. Every input runs; then the
-- failure of the first failed input, in input order, is raised.
batch :: Runnable i o -> [i] -> Maybe RunnableConfig -> IO [o]
batch runnable inputs config = do
  results <- runnableBatch runnable (batchPairs inputs config) RaiseOnError
  traverse (either throwIO pure . batchResultEither) results

-- | Batch a runnable over several inputs and keep each failure at its
-- position, so one failed input leaves the others running.
batchResults :: Runnable i o -> [i] -> Maybe RunnableConfig -> IO [BatchResult o]
batchResults runnable inputs config =
  runnableBatch runnable (batchPairs inputs config) ReturnErrors

-- | Batch a runnable over inputs that each carry their own configuration.
--
-- This is the configuration-list form of Python's @batch@: each pair is one
-- input and its configuration, so the two lists cannot differ in length.
batchWithConfigs :: Runnable i o -> [(i, RunnableConfig)] -> BatchMode -> IO [BatchResult o]
batchWithConfigs runnable pairs =
  runnableBatch runnable [(input, completeConfig (Just config)) | (input, config) <- pairs]

-- | The inputs of a batch paired with the copies of one configuration.
batchPairs :: [i] -> Maybe RunnableConfig -> [(i, RunnableConfig)]
batchPairs inputs config =
  zip inputs (configsForBatch (completeConfig config) (length inputs))

-- | Stream the output of one input.
stream :: Runnable i o -> i -> Maybe RunnableConfig -> IO (Stream o)
stream runnable input config = runnableStream runnable input (completeConfig config)

-- | Transform a stream of inputs into a stream of outputs.
transform :: Runnable i o -> Stream i -> Maybe RunnableConfig -> IO (Stream o)
transform runnable source config = runnableTransform runnable source (completeConfig config)

-- Building a runnable --------------------------------------------------------

-- | Build a runnable from its name and its invoke, with the default batch,
-- stream and transform.
--
-- The invoke is used as given: it does not open a chain run by itself, so a
-- runnable that reports to callbacks calls 'withChainRun' in its invoke, as
-- 'runnableLambda' does.
mkRunnable :: AddChunks i => Text -> (i -> RunnableConfig -> IO o) -> Runnable i o
mkRunnable name call =
  Runnable
    { runnableName = name
    , runnableInvoke = call
    , runnableBatch = defaultBatch call
    , runnableStream = defaultStream call
    , runnableTransform = defaultTransform (defaultStream call)
    }

-- | Give a runnable a name: its runs are named after it unless the
-- configuration of the call carries a run name, which wins.
withName :: Text -> Runnable i o -> Runnable i o
withName name runnable =
  Runnable
    { runnableName = name
    , runnableInvoke = \input config -> runnableInvoke runnable input (named config)
    , runnableBatch = \pairs -> runnableBatch runnable [(input, named config) | (input, config) <- pairs]
    , runnableStream = \input config -> runnableStream runnable input (named config)
    , runnableTransform = \source config -> runnableTransform runnable source (named config)
    }
  where
    named config = config {rcRunName = rcRunName config <|> Just name}

-- | The default batch over an invoke.
--
-- A single input is invoked on the calling thread. Several inputs run on
-- threads, at most the maximum concurrency of the first configuration at once
-- ('Nothing' starts one thread per input); each output is forced inside its
-- thread and stored at the position of its input, so the order is the input
-- order whatever the finish order. 'ReturnErrors' keeps each failure at its
-- position; 'RaiseOnError' raises the failure of the first failed input in
-- input order once every input has run.
defaultBatch :: (i -> RunnableConfig -> IO o) -> [(i, RunnableConfig)] -> BatchMode -> IO [BatchResult o]
defaultBatch call pairs mode = do
  results <- case pairs of
    [] -> pure []
    [(input, config)] -> (: []) <$> attempt (input, config)
    ((_, first) : _) -> forConcurrentlyBounded (rcMaxConcurrency first) pairs attempt
  settleBatch mode results
  where
    attempt (input, config) = do
      outcome <- try (call input config >>= evaluate)
      pure (either BatchFailed BatchOk outcome)

-- | Apply the batch mode to the results of a batch.
settleBatch :: BatchMode -> [BatchResult o] -> IO [BatchResult o]
settleBatch ReturnErrors results = pure results
settleBatch RaiseOnError results =
  case [failure | BatchFailed failure <- results] of
    failure : _ -> throwIO failure
    [] -> pure results

-- | Run an action on every item on threads, at most @limit@ at once when a
-- limit is given, and return the results in item order.
forConcurrentlyBounded :: Maybe Int -> [a] -> (a -> IO b) -> IO [b]
forConcurrentlyBounded limit items action = case limit of
  Nothing -> forConcurrently items action
  Just bound' -> do
    semaphore <- newQSem (max 1 bound')
    forConcurrently items (bracket_ (waitQSem semaphore) (signalQSem semaphore) . action)

-- | The default stream over an invoke: one chunk holding the output.
defaultStream :: (i -> RunnableConfig -> IO o) -> i -> RunnableConfig -> IO (Stream o)
defaultStream call input config = do
  output <- call input config
  streamOfList [output]

-- | The default transform over a stream function.
--
-- On the first read it consumes the whole input stream, adds its chunks with
-- 'addChunks' while they are addable (keeping the later chunk when they are
-- not) and streams the accumulated input. An empty input stream gives an empty
-- output stream.
defaultTransform :: AddChunks i => (i -> RunnableConfig -> IO (Stream o)) -> Stream i -> RunnableConfig -> IO (Stream o)
defaultTransform streamFn source config =
  lazyStream $ do
    chunks <- streamToList source
    case accumulateChunks chunks of
      Nothing -> pure emptyStream
      Just input -> streamFn input config

-- | A stream that opens its source on the first read.
lazyStream :: IO (Stream a) -> IO (Stream a)
lazyStream open = do
  opened <- newIORef Nothing
  pure . Stream $ do
    current <- readIORef opened
    source <- case current of
      Just source -> pure source
      Nothing -> do
        source <- open
        writeIORef opened (Just source)
        pure source
    streamNext source

-- The chain run of a call ----------------------------------------------------

-- | Start the chain run of a configuration.
--
-- The callback manager is the one of the configuration. The run identifier of
-- the configuration, when there is one, is the identifier of this run, not of
-- its parent: the parent comes from the callbacks only. The run is named by the
-- run name of the configuration, or else by the given name.
startChainRun :: RunnableConfig -> Text -> Value -> IO RunManager
startChainRun config name inputs =
  onChainStart manager options (object ["name" .= runName]) inputs
  where
    manager = configCallbackManager config {rcRunId = Nothing}
    runName = fromMaybe name (rcRunName config)
    options =
      defaultStartOptions
        { startRunId = rcRunId config
        , startRunName = Just runName
        }

-- | Run a body under one chain run of the callbacks of a configuration.
--
-- The run starts with the given name and inputs; the body receives its run
-- manager, from which 'childConfig' builds the configuration of each nested
-- call. The forced output of the body is reported with 'chainEnd' through the
-- encoder; a failure is reported with 'chainError' and raised unchanged.
withChainRun :: RunnableConfig -> Text -> Value -> (a -> Value) -> (RunManager -> IO a) -> IO a
withChainRun config name inputs encode body = do
  run <- startChainRun config name inputs
  outcome <- try (body run >>= evaluate)
  case outcome of
    Right output -> do
      chainEnd run (encode output)
      pure output
    Left failure -> do
      chainError run (failure :: SomeException)
      throwIO failure

-- | Run a stream under one chain run of the callbacks of a configuration.
--
-- The run starts when the stream is opened. The chunks the stream yields are
-- added with 'addChunks', and the accumulated output is reported with
-- 'chainEnd' when the stream ends; a failure while opening or reading is
-- reported with 'chainError' and raised, and the stream then ends.
streamWithChainRun ::
  AddChunks o =>
  RunnableConfig ->
  Text ->
  Value ->
  (o -> Value) ->
  (RunManager -> IO (Stream o)) ->
  IO (Stream o)
streamWithChainRun config name inputs encode body = do
  run <- startChainRun config name inputs
  opened <- try (body run)
  case opened of
    Left failure -> do
      chainError run (failure :: SomeException)
      throwIO failure
    Right source -> do
      state <- newIORef (Just Nothing)
      pure . Stream $ do
        current <- readIORef state
        case current of
          Nothing -> pure Nothing
          Just accumulated -> do
            item <- try (streamNext source)
            case item of
              Left failure -> do
                writeIORef state Nothing
                chainError run (failure :: SomeException)
                throwIO failure
              Right Nothing -> do
                writeIORef state Nothing
                chainEnd run (maybe Null encode accumulated)
                pure Nothing
              Right (Just chunk) -> do
                let accumulated' = case accumulated of
                      Nothing -> chunk
                      Just acc -> fromMaybe chunk (addChunks acc chunk)
                writeIORef state (Just (Just accumulated'))
                pure (Just chunk)

-- | The configuration of a nested call: the configuration of the call with its
-- callbacks replaced by the child manager of the run, with an optional tag
-- that the child gets and does not pass on. The run name and the run
-- identifier are cleared, so the nested call starts its own run.
childConfig :: RunManager -> Maybe Text -> RunnableConfig -> RunnableConfig
childConfig run tag = patchConfig (callbacksPatch run tag)

-- | The patch that replaces the callbacks with a child manager.
callbacksPatch :: RunManager -> Maybe Text -> ConfigPatch
callbacksPatch run tag =
  ConfigPatch
    { patchCallbacks = Just (childManager run tag)
    , patchRecursionLimit = Nothing
    , patchMaxConcurrency = Nothing
    , patchRunName = Nothing
    , patchConfigurable = Map.empty
    }

-- | The JSON text of a value, for a message.
jsonText :: ToJSON a => a -> Text
jsonText = LazyText.toStrict . encodeToLazyText

-- Lambdas and generators -----------------------------------------------------

-- | What a lambda returns: a value; a runnable, which is invoked on the same
-- input with the recursion limit decreased by one; or the chunks of a
-- generator function, which are added up on invoke and yielded one by one on
-- stream.
data LambdaResult i o
  = -- | The output.
    LambdaValue o
  | -- | A runnable to invoke on the same input.
    LambdaRunnable (Runnable i o)
  | -- | The chunks of a generator function, in order.
    LambdaChunks [o]

-- | Wrap a function of the input and the configuration as a runnable named
-- @RunnableLambda@.
--
-- The function receives the input and the configuration of a child of the
-- lambda's run.
runnableLambda ::
  (ToJSON i, ToJSON o, AddChunks i, AddChunks o) =>
  (i -> RunnableConfig -> IO o) ->
  Runnable i o
runnableLambda function = runnableLambdaResult (\input config -> LambdaValue <$> function input config)

-- | Wrap a function that returns a 'LambdaResult' as a runnable named
-- @RunnableLambda@, following @RunnableLambda@ of @runnables/base.py@.
--
-- A returned runnable is invoked on the same input with the recursion limit
-- decreased by one; at a recursion limit of @0@ the call fails with
-- 'RecursionLimitReached'. Returned chunks are added with 'addChunks' on
-- invoke and yielded one by one on stream; no chunk fails with 'EmptyChunks'.
runnableLambdaResult ::
  (ToJSON i, ToJSON o, AddChunks i, AddChunks o) =>
  (i -> RunnableConfig -> IO (LambdaResult i o)) ->
  Runnable i o
runnableLambdaResult function =
  Runnable
    { runnableName = name
    , runnableInvoke = call
    , runnableBatch = defaultBatch call
    , runnableStream = streamIt
    , runnableTransform = defaultTransform streamIt
    }
  where
    name = "RunnableLambda"
    call input config =
      withChainRun config name (toJSON input) toJSON $ \run -> do
        result <- function input (childConfig run Nothing config)
        case result of
          LambdaValue output -> pure output
          LambdaRunnable inner -> do
            config' <- recursionConfig run input config
            runnableInvoke inner input config'
          LambdaChunks chunks ->
            maybe (throwIO (EmptyChunks name)) pure (accumulateChunks chunks)
    streamIt input config =
      streamWithChainRun config name (toJSON input) toJSON $ \run -> do
        result <- function input (childConfig run Nothing config)
        case result of
          LambdaValue output -> streamOfList [output]
          LambdaRunnable inner -> do
            config' <- recursionConfig run input config
            runnableStream inner input config'
          LambdaChunks chunks -> streamOfList chunks
    recursionConfig run input config = do
      let limit = configRecursionLimit config
      when (limit <= 0) $
        throwIO (RecursionLimitReached name (jsonText input))
      pure
        ( patchConfig
            (callbacksPatch run Nothing) {patchRecursionLimit = Just (limit - 1)}
            config
        )

-- | Wrap a stream function as a runnable named @RunnableGenerator@, following
-- @RunnableGenerator@ of @runnables/base.py@.
--
-- The function reads the input stream and returns the output stream; the
-- transform hands it the input stream as it is, so it can emit a chunk before
-- its input ends. The stream of one input gives the function a stream of that
-- input, and the invocation adds every output chunk with 'LangChain.Core.Runnables.Utils.addValues'; no chunk
-- fails with 'EmptyChunks'.
runnableGenerator :: (Stream Value -> RunnableConfig -> IO (Stream Value)) -> ValueRunnable
runnableGenerator generator =
  Runnable
    { runnableName = name
    , runnableInvoke = call
    , runnableBatch = defaultBatch call
    , runnableStream = \input config -> do
        source <- streamOfList [input]
        transformIt input source config
    , runnableTransform = transformIt Null
    }
  where
    name = "RunnableGenerator"
    transformIt reported source config =
      streamWithChainRun config name reported id $ \run ->
        generator source (childConfig run Nothing config)
    call input config =
      withChainRun config name input id $ \run -> do
        source <- streamOfList [input]
        output <- generator source (childConfig run Nothing config)
        chunks <- streamToList output
        maybe (throwIO (EmptyChunks name)) pure (accumulateChunks chunks)

-- Values ---------------------------------------------------------------------

-- | Convert a typed runnable into a runnable over JSON values.
--
-- The input value is parsed with the input type, a value that does not parse
-- failing with 'InputParse', and the output is encoded with the output type.
-- The name, the batch and the stream of the typed runnable are kept; the
-- transform adds the input values with 'LangChain.Core.Runnables.Utils.addValues' before parsing them.
toValue :: (FromJSON i, ToJSON o) => Runnable i o -> ValueRunnable
toValue runnable =
  Runnable
    { runnableName = runnableName runnable
    , runnableInvoke = \value config -> do
        input <- parseInput value
        toJSON <$> runnableInvoke runnable input config
    , runnableBatch = batchValues
    , runnableStream = streamValue
    , runnableTransform = defaultTransform streamValue
    }
  where
    parseInput value = case fromJSON value of
      Success input -> pure input
      Error message -> throwIO (InputParse (runnableName runnable) (Text.pack message))
    parseEither value = case fromJSON value of
      Success input -> Right input
      Error message -> Left (InputParse (runnableName runnable) (Text.pack message))
    streamValue value config = do
      input <- parseInput value
      mapStream toJSON <$> runnableStream runnable input config
    batchValues pairs mode =
      case traverse (\(value, config) -> (,config) <$> parseEither value) pairs of
        Right typed -> map (fmap toJSON) <$> runnableBatch runnable typed mode
        Left _ -> do
          let parsed = [(parseEither value, config) | (value, config) <- pairs]
          results <- runnableBatch runnable [(input, config) | (Right input, config) <- parsed] ReturnErrors
          settleBatch mode (mergeParsed parsed results)
    mergeParsed ((Left failure, _) : rest) results =
      BatchFailed (toException failure) : mergeParsed rest results
    mergeParsed ((Right _, _) : rest) (result : results) =
      fmap toJSON result : mergeParsed rest results
    mergeParsed _ _ = []

-- Sequences ------------------------------------------------------------------

-- | A sequence of value runnables: the output of one step is the input of the
-- next. A sequence has at least one step, so its first and last steps always
-- exist; composing two sequences with 'sequenceConcat' (or '<>') flattens
-- them into one.
newtype RunnableSequence = RunnableSequence (NonEmpty ValueRunnable)

-- | Composing sequences flattens them.
instance Semigroup RunnableSequence where
  (<>) = sequenceConcat

-- | Build a sequence from its steps, in the order they run.
runnableSequence :: NonEmpty ValueRunnable -> RunnableSequence
runnableSequence = RunnableSequence

-- | Compose two sequences into one: the first step is the first step of the
-- left sequence, the middle steps are the middle steps of the left followed by
-- the first and middle steps of the right, and the last step is the last step
-- of the right.
sequenceConcat :: RunnableSequence -> RunnableSequence -> RunnableSequence
sequenceConcat (RunnableSequence left) (RunnableSequence right) =
  RunnableSequence (left <> right)

-- | Every step of the sequence, in the order they run.
sequenceSteps :: RunnableSequence -> NonEmpty ValueRunnable
sequenceSteps (RunnableSequence steps) = steps

-- | The first step.
sequenceFirst :: RunnableSequence -> ValueRunnable
sequenceFirst = NonEmpty.head . sequenceSteps

-- | The steps between the first and the last; none for one or two steps.
sequenceMiddle :: RunnableSequence -> [ValueRunnable]
sequenceMiddle sequence' = case sequenceSteps sequence' of
  _ :| rest -> take (length rest - 1) rest

-- | The last step; the first step for a sequence of one step.
sequenceLast :: RunnableSequence -> ValueRunnable
sequenceLast = NonEmpty.last . sequenceSteps

-- | The runnable of a sequence, named @RunnableSequence@.
--
-- The invoke opens one run and invokes each step in order with the tag
-- @seq:step:<n>@, @n@ counted from one. The batch opens one run per input and
-- invokes the batch of each step on the outputs of the previous one; a failed
-- input keeps its failure and leaves the later steps, and with 'RaiseOnError'
-- the first failure of a step ends the batch. The stream pipes the transform of
-- each step into the next.
sequenceToValue :: RunnableSequence -> ValueRunnable
sequenceToValue sequence' =
  Runnable
    { runnableName = name
    , runnableInvoke = call
    , runnableBatch = batchSteps
    , runnableStream = \input config -> do
        source <- streamOfList [input]
        pipe input source config
    , runnableTransform = pipe Null
    }
  where
    name = "RunnableSequence"
    steps = zip [1 :: Int ..] (toList (sequenceSteps sequence'))
    stepTag n = Just ("seq:step:" <> Text.pack (show n))
    call input config =
      withChainRun config name input id $ \run ->
        foldM
          (\value (n, step) -> runnableInvoke step value (childConfig run (stepTag n) config))
          input
          steps
    pipe reported source config =
      streamWithChainRun config name reported id $ \run ->
        foldM
          (\current (n, step) -> runnableTransform step current (childConfig run (stepTag n) config))
          source
          steps
    batchSteps pairs mode = do
      runs <- forM pairs (\(input, config) -> startChainRun config name input)
      let initial = [Right input | (input, _) <- pairs]
      final <- runSteps runs (map snd pairs) mode initial steps
      -- With RaiseOnError a failed step ends the batch: every run fails, as
      -- the unfinished inputs never reach the last step.
      let firstFailure = case [failure | Left failure <- final] of
            failure : _ | mode == RaiseOnError -> Just failure
            _ -> Nothing
      forM_ (zip runs final) $ \(run, outcome) -> case (outcome, firstFailure) of
        (Right _, Just failure) -> chainError run failure
        (Right output, Nothing) -> chainEnd run output
        (Left failure, _) -> chainError run failure
      settleBatch mode (map (either BatchFailed BatchOk) final)
    runSteps _ _ _ states [] = pure states
    runSteps runs configs mode states ((n, step) : rest) = do
      let pending =
            [ (value, childConfig run (stepTag n) config)
            | (Right value, run, config) <- zip3 states runs configs
            ]
      results <- runnableBatch step pending ReturnErrors
      let states' = mergeStep states results
          failed = not (null [() | Left _ <- states'])
      case mode of
        RaiseOnError | failed -> pure states'
        _ -> runSteps runs configs mode states' rest
    mergeStep (Left failure : rest) results = Left failure : mergeStep rest results
    mergeStep (Right _ : rest) (result : results) = batchResultEither result : mergeStep rest results
    mergeStep _ _ = []

-- Each element of a list -----------------------------------------------------

-- | Apply a runnable to each element of a list, following @RunnableEach@ of
-- @runnables/base.py@.
--
-- The runnable is named @RunnableEach\<name\>@. Its invoke opens one run and
-- passes the elements to the batch of the bound runnable with a child
-- configuration, so the bound runnable's own batch and the concurrency limit
-- apply. An input that is not a list fails with 'NotASequence'.
runnableEach :: ValueRunnable -> ValueRunnable
runnableEach inner = mkRunnable name call
  where
    name = "RunnableEach<" <> runnableName inner <> ">"
    call input config =
      withChainRun config name input id $ \run -> case input of
        Array elements -> do
          let child = childConfig run Nothing config
              items = toList elements
          results <- runnableBatch inner (zip items (configsForBatch child (length items))) RaiseOnError
          Array . Vector.fromList <$> traverse (either throwIO pure . batchResultEither) results
        _ -> throwIO NotASequence

-- Parallel maps --------------------------------------------------------------

-- | A message from one entry of a parallel stream.
data EntryMessage
  = EntryChunk !Text !Value
  | EntryDone
  | EntryFailed !SomeException

-- | Run a map of runnables on one input and return the map of their outputs,
-- following @RunnableParallel@ of @runnables/base.py@.
--
-- The runnable is named @RunnableParallel\<k1,k2,...\>@. Its invoke opens one
-- run and runs every entry on the same input, concurrently under the maximum
-- concurrency of the configuration, each with the tag @map:key:<key>@; the
-- output map keeps the keys of the entries, and the failure of the first
-- failed entry, in entry order, is raised. An empty map returns the empty map.
-- Its stream runs every entry's stream on its own thread and emits each chunk
-- as soon as it arrives, as a map holding only the entry's key, so
-- 'LangChain.Core.Runnables.Utils.addValues' of the chunks rebuilds the final map.
runnableParallel :: [(Text, ValueRunnable)] -> ValueRunnable
runnableParallel entries =
  Runnable
    { runnableName = name
    , runnableInvoke = call
    , runnableBatch = defaultBatch call
    , runnableStream = streamIt
    , runnableTransform = defaultTransform streamIt
    }
  where
    name = "RunnableParallel<" <> Text.intercalate "," (map fst entries) <> ">"
    keyTag key = Just ("map:key:" <> key)
    call input config =
      withChainRun config name input id $ \run -> do
        outcomes <- forConcurrentlyBounded (rcMaxConcurrency config) entries $ \(key, entry) -> do
          outcome <- try (runnableInvoke entry input (childConfig run (keyTag key) config) >>= evaluate)
          pure (key, outcome)
        outputs <- forM outcomes $ \(key, outcome) -> case outcome of
          Right output -> pure (Key.fromText key, output)
          Left failure -> throwIO (failure :: SomeException)
        pure (Object (KeyMap.fromList outputs))
    streamIt input config =
      streamWithChainRun config name input id $ \run -> do
        channel <- newChan
        semaphore <- traverse (newQSem . max 1) (rcMaxConcurrency config)
        let guarded action = case semaphore of
              Nothing -> action
              Just sem -> bracket_ (waitQSem sem) (signalQSem sem) action
        threads <- forM entries $ \(key, entry) -> forkIO . guarded $ do
          outcome <- try $ do
            source <- runnableStream entry input (childConfig run (keyTag key) config)
            let loop = do
                  item <- streamNext source
                  case item of
                    Nothing -> pure ()
                    Just chunk -> writeChan channel (EntryChunk key chunk) >> loop
            loop
          writeChan channel (either EntryFailed (const EntryDone) outcome)
        remaining <- newIORef (length entries)
        pure (Stream (nextChunk channel remaining threads))
    nextChunk channel remaining threads = do
      left <- readIORef remaining
      if left <= 0
        then pure Nothing
        else do
          message <- readChan channel
          case message of
            EntryChunk key chunk -> pure (Just (object [Key.fromText key .= chunk]))
            EntryDone -> do
              modifyIORef' remaining (subtract 1)
              nextChunk channel remaining threads
            EntryFailed failure -> do
              writeIORef remaining 0
              mapM_ killThread (threads :: [ThreadId])
              throwIO failure

-- Coercion -------------------------------------------------------------------

-- | The values that coerce into a value runnable, following
-- @coerce_to_runnable@: a runnable, a callable and a map of runnables. A
-- generator function is coerced with 'coerceGenerator', because it is also a
-- callable.
class CoerceToRunnable a where
  -- | Coerce a value into a value runnable.
  coerceToRunnable :: a -> ValueRunnable

-- | A typed runnable is converted with 'toValue'.
instance (FromJSON i, ToJSON o) => CoerceToRunnable (Runnable i o) where
  coerceToRunnable = toValue

-- | A map of runnables becomes one parallel step.
instance CoerceToRunnable (Map Text ValueRunnable) where
  coerceToRunnable entries = runnableParallel (Map.toList entries)

-- | A function becomes a lambda.
instance (FromJSON i, ToJSON i, AddChunks i, ToJSON o) => CoerceToRunnable (i -> o) where
  coerceToRunnable function =
    toValue (runnableLambda (\input _ -> pure (toJSON (function input))) :: Runnable i Value)

-- | Coerce a generator function, which reads its input stream and returns its
-- output stream, into a generator runnable.
coerceGenerator :: (Stream Value -> IO (Stream Value)) -> ValueRunnable
coerceGenerator generator = runnableGenerator (\source _ -> generator source)

-- Binding --------------------------------------------------------------------

-- | A runnable with bound arguments and a bound configuration, following
-- @RunnableBinding@ of @runnables/base.py@.
--
-- The underlying runnable is built from the bound arguments, so every
-- invoke, batch, stream and transform receives them.
data Binding i o = Binding
  { bindingArgs :: !(Map Text Value)
  -- ^ The bound arguments.
  , bindingConfig :: !RunnableConfig
  -- ^ The bound configuration.
  , bindingBase :: Map Text Value -> Runnable i o
  -- ^ The underlying runnable built from the bound arguments.
  }

-- | A binding with no argument and the default configuration over a runnable
-- built from the bound arguments.
mkBinding :: (Map Text Value -> Runnable i o) -> Binding i o
mkBinding = Binding Map.empty defaultRunnableConfig

-- | A binding over a runnable that takes no argument.
bound :: Runnable i o -> Binding i o
bound runnable = mkBinding (const runnable)

-- | Bind arguments; a later value wins for a shared key.
bind :: Map Text Value -> Binding i o -> Binding i o
bind args binding = binding {bindingArgs = Map.union args (bindingArgs binding)}

-- | Bind a configuration, merged after the one already bound.
withConfig :: RunnableConfig -> Binding i o -> Binding i o
withConfig config binding =
  binding {bindingConfig = mergeBindingConfigs (bindingConfig binding) config}

-- | Merge two configurations, the later one winning.
--
-- Tags and metadata combine with 'mergeConfigs'. A scalar of the later
-- configuration wins when it is set, including a recursion limit of
-- twenty-five: every scalar of a configuration is optional, so an unset value
-- is 'Nothing' and needs no sentinel.
mergeBindingConfigs :: RunnableConfig -> RunnableConfig -> RunnableConfig
mergeBindingConfigs earlier later =
  (mergeConfigs [earlier, later])
    { rcRecursionLimit = rcRecursionLimit later <|> rcRecursionLimit earlier
    }

-- | The runnable of a binding: each call merges the bound configuration with
-- the configuration of the call (the call winning) and calls the underlying
-- runnable, which reports under its own name.
bindingRunnable :: Binding i o -> Runnable i o
bindingRunnable binding =
  Runnable
    { runnableName = runnableName inner
    , runnableInvoke = \input config -> runnableInvoke inner input (merged config)
    , runnableBatch = \pairs -> runnableBatch inner [(input, merged config) | (input, config) <- pairs]
    , runnableStream = \input config -> runnableStream inner input (merged config)
    , runnableTransform = \source config -> runnableTransform inner source (merged config)
    }
  where
    inner = bindingBase binding (bindingArgs binding)
    merged = mergeBindingConfigs (bindingConfig binding)

-- Lifecycle listeners --------------------------------------------------------

-- | The listeners of the start, the end and the failure of a run.
data Listeners = Listeners
  { listenerStart :: Maybe (Run -> IO ())
  -- ^ Called once with the run when it starts.
  , listenerEnd :: Maybe (Run -> IO ())
  -- ^ Called once with the run and its outputs when it ends.
  , listenerError :: Maybe (Run -> IO ())
  -- ^ Called once with the run and its error when it fails.
  }

-- | No listener.
noListeners :: Listeners
noListeners = Listeners Nothing Nothing Nothing

-- | Attach lifecycle listeners to a runnable, following @with_listeners@ and
-- @RootListenersTracer@ of Python.
--
-- Every call adds a fresh root-listener handler to the callbacks of its
-- configuration, next to the callbacks already there, and calls the runnable.
-- The handler treats the first run it sees, the runnable's own run, as the
-- root: the start listener fires once when it starts, and the end or the error
-- listener once when it ends. The runs of nested calls fire nothing. Because
-- the handler travels in the configuration, the listeners also fire when the
-- call runs inside a chain group.
withListeners :: Listeners -> Runnable i o -> Runnable i o
withListeners listeners runnable =
  Runnable
    { runnableName = runnableName runnable
    , runnableInvoke = \input config -> attach config >>= runnableInvoke runnable input
    , runnableBatch = \pairs mode -> do
        pairs' <- forM pairs (\(input, config) -> (input,) <$> attach config)
        runnableBatch runnable pairs' mode
    , runnableStream = \input config -> attach config >>= runnableStream runnable input
    , runnableTransform = \source config -> attach config >>= runnableTransform runnable source
    }
  where
    attach config = do
      handler <- rootListenerHandler listeners
      pure (mergeConfigs [config, defaultRunnableConfig {rcCallbacks = HandlerList [handler]}])

-- | The root-listener handler of one call.
--
-- The name is unique, because a callback manager keeps one handler per name.
rootListenerHandler :: Listeners -> IO CallbackHandler
rootListenerHandler listeners = do
  identifier <- freshRunId
  state <- newMVar (Nothing, False)
  let start meta kind serialized inputs = do
        fire <- modifyMVar state $ \current@(root, ended) -> case root of
          Just _ -> pure (current, Nothing)
          Nothing -> do
            now <- getCurrentTime
            let run =
                  Run
                    { runId = eventRunId meta
                    , runName = fromMaybe (serializedName serialized) (eventName meta)
                    , runType = kind
                    , runStartTime = now
                    , runEndTime = Nothing
                    , runInputs = inputs
                    , runOutputs = Nothing
                    , runError = Nothing
                    , runSerialized = Just serialized
                    , runTags = eventTags meta
                    , runExtra = metadataExtra (eventMetadata meta)
                    , runEvents = []
                    , runReferenceExampleId = Nothing
                    , runParentId = eventParentRunId meta
                    , runTraceId = eventRunId meta
                    , runDottedOrder = Nothing
                    , runChildRuns = []
                    }
            pure ((Just run, ended), Just run)
        forM_ fire (fireWith (listenerStart listeners))
      finish meta outcome = do
        fire <- modifyMVar state $ \current@(root, ended) -> case root of
          Just run
            | runId run == eventRunId meta && not ended -> do
                now <- getCurrentTime
                let run' = case outcome of
                      Right outputs -> run {runEndTime = Just now, runOutputs = Just outputs}
                      Left failure ->
                        run {runEndTime = Just now, runError = Just (failureText failure)}
                pure ((Just run', True), Just (run', outcome))
          _ -> pure (current, Nothing)
        forM_ fire $ \(run', outcome') -> case outcome' of
          Right _ -> fireWith (listenerEnd listeners) run'
          Left _ -> fireWith (listenerError listeners) run'
      onEvent = \case
        EvChainStart meta serialized inputs -> start meta RunTypeChain serialized inputs
        EvToolStart meta serialized text _ -> start meta RunTypeTool serialized (object ["input" .= text])
        EvLlmStart meta serialized prompts -> start meta RunTypeLlm serialized (object ["prompts" .= prompts])
        EvChatModelStart meta serialized _ prompts _ _ _ ->
          start meta RunTypeChatModel serialized (object ["prompts" .= concat prompts])
        EvRetrieverStart meta serialized query -> start meta RunTypeRetriever serialized (object ["query" .= query])
        EvChainEnd meta outputs -> finish meta (Right outputs)
        EvToolEnd meta output -> finish meta (Right output)
        EvLlmEnd meta response -> finish meta (Right (llmResponseRaw response))
        EvRetrieverEnd meta documents -> finish meta (Right (toJSON documents))
        EvChainError meta failure -> finish meta (Left failure)
        EvToolError meta failure -> finish meta (Left failure)
        EvLlmError meta failure _ -> finish meta (Left failure)
        EvRetrieverError meta failure -> finish meta (Left failure)
        _ -> pure ()
  pure
    CallbackHandler
      { handlerName = "RootListenersTracer:" <> unRunId identifier
      , handlerIgnore = defaultHandlerIgnore
      , handlerRaiseError = False
      , handlerOn = onEvent
      }
  where
    failureText (SomeException inner) = Text.pack (displayException inner)
    fireWith listener run = forM_ listener ($ run)
    serializedName = \case
      Object fields | Just (String name) <- KeyMap.lookup "name" fields -> name
      _ -> "unnamed"
    metadataExtra metadata
      | Map.null metadata = Map.empty
      | otherwise =
          Map.singleton
            "metadata"
            (Object (KeyMap.fromList [(Key.fromText key, value) | (key, value) <- Map.toList metadata]))

-- The drawable graph ---------------------------------------------------------

-- | The drawable graph of a leaf runnable: the three-node chain of the input
-- schema, the runnable and the output schema, named @\<name\>Input@,
-- @\<name\>@ and @\<name\>Output@, with two edges between them.
runnableGraph :: Runnable i o -> Graph
runnableGraph runnable =
  Graph
    { graphNodes =
        Map.fromList
          [ (input, Node input input (Just (NodeSchema input)) Nothing)
          , (name, Node name name (Just (NodeRunnable Null)) Nothing)
          , (output, Node output output (Just (NodeSchema output)) Nothing)
          ]
    , graphEdges = [Edge input name Nothing False, Edge name output Nothing False]
    }
  where
    name = runnableName runnable
    input = name <> "Input"
    output = name <> "Output"

-- | The drawable graph of a sequence: the chain of the input schema, the
-- steps @\<name\>_1@ to @\<name\>_n@ and the output schema, trimmed of its
-- schema nodes when each has a single edge to its neighbour.
sequenceGraph :: Text -> RunnableSequence -> Graph
sequenceGraph name sequence' =
  trimLast . trimFirst $
    Graph
      { graphNodes =
          Map.fromList $
            [ (input, Node input input (Just (NodeSchema input)) Nothing)
            , (output, Node output output (Just (NodeSchema output)) Nothing)
            ]
              <> [ (stepId i, Node (stepId i) (stepId i) (Just (NodeRunnable Null)) Nothing)
                 | i <- [1 .. count]
                 ]
      , graphEdges =
          [Edge input (stepId 1) Nothing False]
            <> [Edge (stepId i) (stepId (i + 1)) Nothing False | i <- [1 .. count - 1]]
            <> [Edge (stepId count) output Nothing False]
      }
  where
    input = name <> "Input"
    output = name <> "Output"
    stepId :: Int -> Text
    stepId i = name <> "_" <> Text.pack (show i)
    count = length (sequenceSteps sequence')

-- | The drawable graph of a parallel map: a shared input node
-- @Parallel\<k1,k2,...\>Input@, one node per entry key and a shared output
-- node @Parallel\<k1,k2,...\>Output@, trimmed of a schema node that has a
-- single edge.
parallelGraph :: [(Text, ValueRunnable)] -> Graph
parallelGraph entries =
  trimLast . trimFirst $
    Graph
      { graphNodes =
          Map.fromList $
            [ (input, Node input input (Just (NodeSchema input)) Nothing)
            , (output, Node output output (Just (NodeSchema output)) Nothing)
            ]
              <> [(key, Node key key (Just (NodeRunnable Null)) Nothing) | (key, _) <- entries]
      , graphEdges =
          [Edge input key Nothing False | (key, _) <- entries]
            <> [Edge key output Nothing False | (key, _) <- entries]
      }
  where
    name = "Parallel<" <> Text.intercalate "," (map fst entries) <> ">"
    input = name <> "Input"
    output = name <> "Output"
