-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The record of a runnable, its batch types and the failures of the
-- runnable layer.
--
-- A t'Runnable' is one record of 'IO' functions, following the @Runnable@ class
-- of @runnables/base.py@: invoke one input, batch several inputs, stream the
-- output of one input and transform a stream of inputs. Every field receives a
-- configuration that 'LangChain.Core.Runnables.Base.invoke' has already
-- completed with 'LangChain.Core.Callbacks.Config.ensureConfig'. A failure is an
-- exception: the invoke of a runnable raises the failure of the code it runs
-- unchanged, so a retry or a fallback can match on the real exception type.
--
-- This module imports no other module of the runnable layer; the call
-- interface and the combinators live in "LangChain.Core.Runnables.Base".
module LangChain.Core.Runnables.Types
  ( -- * The runnable record
    Runnable (..)
  , ValueRunnable
    -- * Batches
  , BatchMode (..)
  , BatchResult (..)
  , batchResultEither
    -- * Failures
  , RunnablesError (..)
  ) where

import Control.Exception (Exception (..), SomeException)
import Data.Aeson (Value)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Callbacks.Config (RunnableConfig)
import LangChain.Core.Tracers.Stream.Source (Stream)

-- | One unit of work that turns an input of type @i@ into an output of type
-- @o@.
--
-- The four call shapes of Python are four fields. A constructor gives the
-- invoke and takes the defaults of "LangChain.Core.Runnables.Base" for the
-- others, or overrides the ones it can do better, such as a generator that
-- streams before its input ends. Every field receives a completed
-- configuration; the public functions of "LangChain.Core.Runnables.Base"
-- complete an absent one.
data Runnable i o = Runnable
  { runnableName :: !Text
  -- ^ The name of the runnable, used as the name of its run when the
  -- configuration gives none.
  , runnableInvoke :: i -> RunnableConfig -> IO o
  -- ^ Invoke one input. A failure is raised as an exception.
  , runnableBatch :: [(i, RunnableConfig)] -> BatchMode -> IO [BatchResult o]
  -- ^ Invoke every input with its own configuration and return one result
  -- per input, in input order.
  , runnableStream :: i -> RunnableConfig -> IO (Stream o)
  -- ^ Stream the output of one input.
  , runnableTransform :: Stream i -> RunnableConfig -> IO (Stream o)
  -- ^ Transform a stream of inputs into a stream of outputs.
  }

-- | A runnable over JSON values. Sequences, parallel maps, branches and the
-- other combinators compose at this type; 'LangChain.Core.Runnables.Base.toValue'
-- converts a typed runnable into one.
type ValueRunnable = Runnable Value Value

-- | What a batch does with a failed input.
data BatchMode
  = -- | Run every input, then raise the failure of the first failed input in
    -- input order.
    RaiseOnError
  | -- | Run every input and keep each failure at its position.
    ReturnErrors
  deriving stock (Eq, Show)

-- | The result of one input of a batch.
data BatchResult o
  = -- | The output of the input.
    BatchOk o
  | -- | The failure the input raised.
    BatchFailed SomeException
  deriving stock (Show, Functor)

-- | The output of a batch result on the right, or its failure on the left.
batchResultEither :: BatchResult o -> Either SomeException o
batchResultEither = \case
  BatchOk output -> Right output
  BatchFailed failure -> Left failure

-- | The failures the runnable layer raises itself.
--
-- 'displayException' gives the text of the Python message where Python has
-- one, so a test can compare the text the Python tests compare.
data RunnablesError
  = -- | A generator or a lambda that is a generator function yielded no chunk,
    -- so its invocation has no output to return.
    EmptyChunks !Text
  | -- | Two chunks that the chunk @+@ cannot add.
    IncompatibleChunks !Text
  | -- | A branch built from fewer than two arguments.
    BranchArity
  | -- | A router input whose key has no runnable.
    UnknownRouterKey !Text
  | -- | A router batch in which one key has no runnable.
    UnknownRouterKeys
  | -- | A router input that is not a map with a text @key@.
    RouterInputShape
  | -- | An assignment or a pick on a value that is not a map.
    NotAMap
  | -- | A mapping over a value that is not a list.
    NotASequence
  | -- | A batch size that is not positive.
    BatchSize !Int
  | -- | A history configuration that lacks declared keys: the missing keys,
    -- the expected keys and the example input of the message.
    MissingHistoryKeys ![Text] ![Text] !Text
  | -- | A history input or output that holds no message.
    NotMessages !Text
  | -- | A fallback chain that ended without any stored failure.
    NoFailureLeft
  | -- | A fallback chain with an exception key on an input that is not a map.
    ExceptionKeyNeedsMap
  | -- | A lambda that returned a runnable when the recursion limit was
    -- reached: the name of the lambda and the input as JSON text.
    RecursionLimitReached !Text !Text
  | -- | An input that does not parse as the input type of a typed runnable.
    InputParse !Text !Text
  deriving stock (Eq, Show)

instance Exception RunnablesError where
  displayException = Text.unpack . runnablesErrorText

-- | The message of a runnable failure.
runnablesErrorText :: RunnablesError -> Text
runnablesErrorText = \case
  EmptyChunks name -> name <> " yielded no chunk, so it has no output."
  IncompatibleChunks message -> message
  BranchArity -> "RunnableBranch requires at least two branches"
  UnknownRouterKey key -> "No runnable associated with key '" <> key <> "'"
  UnknownRouterKeys -> "One or more keys do not have a corresponding runnable"
  RouterInputShape -> "The input of a router must be a map with a text key and an input."
  NotAMap -> "The input to RunnablePassthrough.assign() must be a dict."
  NotASequence -> "The input of RunnableEach must be a list."
  BatchSize size ->
    "Batch size must be a positive integer, got " <> Text.pack (show size) <> "."
  MissingHistoryKeys missing expected example ->
    "Missing keys "
      <> pyList missing
      <> " in config['configurable'] Expected keys are "
      <> pyList expected
      <> ".When using via .invoke() or .stream(), pass in a config; e.g., chain.invoke("
      <> example
      <> ", {'configurable': {"
      <> Text.intercalate ", " ["'" <> key <> "': '[your-value-here]'" | key <- missing]
      <> "}})"
  NotMessages message -> message
  NoFailureLeft -> "No error stored at end of fallbacks."
  ExceptionKeyNeedsMap ->
    "If 'exception_key' is specified then input must be a dictionary."
  RecursionLimitReached name input ->
    "Recursion limit reached when invoking " <> name <> " with input " <> input <> "."
  InputParse name message ->
    "The input of " <> name <> " does not parse: " <> message
  where
    pyList keys = "[" <> Text.intercalate ", " ["'" <> key <> "'" | key <- keys] <> "]"
