-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The runnable steps of the graph engine and how to run them.
--
-- Holds 'Runnable', 'fromFunction', and 'invoke', which runs a step with a
-- configuration, filling in the defaults of an absent one; 'withChainRun',
-- which runs a body under one chain run of the callbacks of a configuration;
-- the 'ValueRunnable' of a runnable on generic values and 'toValue', which
-- converts a typed runnable to one, and the batching types 'BatchMode' and
-- 'BatchResult' with 'defaultBatch', 'batchResults' and 'batch', which run a
-- batch of values concurrently and keep the input order.
-- The configuration the runnables carry lives in 'LangChain.Core.Runnables.Config'.
{-# LANGUAGE RankNTypes #-}

module LangChain.Core.Runnables.Base
  ( -- * A runnable step
    Runnable (..)
  , fromFunction
  , invoke
  , -- * The chain run
    withChainRun
  , -- * The value runnable and batching
    ValueRunnable
  , toValue
  , BatchMode (..)
  , BatchResult (..)
  , defaultBatch
  , batchResults
  , batch
  , -- * The stream and the transform
    runnableStream
  , runnableTransform
  ) where

import Control.Concurrent.Async (async, wait)
import Control.Exception (throwIO, try)
import LangChain.Core.Runnables.Callbacks
  ( CallbackHandler
  , CallbackManager (..)
  , RunManager
  , RunId (..)
  , StartOptions (..)
  , chainEnd
  , chainError
  , childManager
  , defaultStartOptions
  , onChainStart
  )
import LangChain.Core.Runnables.Config
  (Error (..), RunnableConfig (..), configsForBatch, configCallbackManager)
import LangChain.Core.Runnables.Iter (Stream (..), streamOfList)
import LangChain.Core.Runnables.Utils (addValues)
import Data.Aeson (Value (..), FromJSON, fromJSON, Result (Success), ToJSON, toJSON, object, (.=))
import Data.Text (Text)

-- | One step of a graph: it takes a value and produces a value.
--
-- The 'run' field is the optional configuration the runnable was created with,
-- and 'invoke' runs the step with a configuration, filling in the defaults of an
-- absent one. Invoking returns the output of the step, or the error it raised.
-- The runnable is parameterized by 'c', the type of a callback, so the
-- configuration it runs with is concrete and a batch can copy it once per
-- input.
data Runnable i o c = Runnable
  { -- | The optional configuration the runnable was created with.
    run :: !(Maybe (RunnableConfig c))
  , -- | The step the runnable runs: it takes a value and a configuration and
    -- returns the output of the step on the right, or the error it raised on the
    -- left, unchanged. The 'invoke' wrapper fills in the defaults of an absent
    -- configuration before calling it.
    step :: !(i -> RunnableConfig c -> Either Error o)
  }

-- | Wrap a plain function as a 'Runnable'.
--
-- The runnable is created with no configuration and ignores the configuration it
-- is invoked with, so it runs the function on the input and returns its result.
fromFunction :: (i -> o) -> Runnable i o c
fromFunction function = Runnable Nothing (\input _config -> Right (function input))

-- | Run a 'Runnable' with a value and a configuration.
--
-- The value is passed to the runnable's step together with the configuration, and
-- the result is the output of the step on the right, or the error it raised on the
-- left, unchanged. The configuration is not merged with the runnable's stored one;
-- the configuration passed here is the one the step runs with.
invoke :: Runnable i o c -> RunnableConfig c -> i -> Either Error o
invoke runnable config input = case runnable of
  Runnable _ stepFn -> stepFn input config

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

-- | A 'Runnable' that takes and returns a 'Value'.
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
  Runnable (run runnable) step
  where
    step :: Value -> RunnableConfig () -> Either Error Value
    step input config = case fromJSON input of
      Success typedInput -> case invoke runnable config typedInput of
        Right output -> Right (toJSON output)
        Left err -> Left err
      -- The input is not a JSON value of the input type of the runnable.
      _ -> Left (Error "Cannot parse the input of the typed runnable.")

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

-- | Split a list into chunks of at most 'n' elements, keeping the order.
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
-- 'RaiseOnError' rethrows the first failure, in the order of the batch.
batchResults :: Runnable i o c -> RunnableConfig c -> BatchMode -> [i] -> IO [BatchResult o]
batchResults runnable config mode inputs = do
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
  results <- defaultBatch runnable (configsForBatch config inputs) inputs
  pure (foldBatchResults results)

-- | Stream a 'Runnable' with a value and a configuration.
--
-- The default stream is one chunk holding the result of the invoke: the value is
-- passed to the runnable's step with the configuration, and the output is yielded
-- as the single chunk of the stream. A step that fails raises the error it
-- raised, as 'batch' does with 'RaiseOnError'.
runnableStream :: Runnable i o c -> RunnableConfig c -> i -> IO (Stream o)
runnableStream runnable config input = case invoke runnable config input of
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
