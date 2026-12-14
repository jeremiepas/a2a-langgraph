-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The umbrella of the runnable layer, following the @__all__@ of
-- @runnables/__init__.py@: the runnable record and its call interface, the
-- run configuration, the combinators (lambda, generator, sequence, parallel
-- map, each, binding), passthrough, assignment and picking, branches, routers,
-- retries, fallbacks, lifecycle listeners, the message history and the chunk
-- @+@.
--
-- Every call reads: the runnable, then the input, then the optional
-- configuration. The helpers a new combinator needs ('withChainRun',
-- 'LangChain.Core.Runnables.Base.childConfig', the default batch and stream)
-- stay in "LangChain.Core.Runnables.Base"; the drawable graph and its Mermaid
-- and ASCII exports stay in the @LangChain.Core.Runnables.Graph@ modules, and
-- the tee and batching helpers in "LangChain.Core.Runnables.Iter". The
-- configurable runnables and the PNG export of Python are not ported.
module LangChain.Core.Runnables
  ( -- * The runnable record
    Runnable (..)
  , ValueRunnable
  , BatchMode (..)
  , BatchResult (..)
  , RunnablesError (..)
    -- * The call interface
  , invoke
  , batch
  , batchResults
  , batchWithConfigs
  , stream
  , transform
  , runnableCall
  , toValue
  , withName
    -- * The run configuration
  , RunnableConfig (..)
  , defaultRunnableConfig
  , ensureConfig
    -- * Lambdas and generators
  , runnableLambda
  , LambdaResult (..)
  , runnableLambdaResult
  , runnableGenerator
    -- * Composition
  , RunnableSequence
  , runnableSequence
  , sequenceConcat
  , sequenceSteps
  , sequenceToValue
  , runnableParallel
  , runnableEach
  , CoerceToRunnable (..)
  , coerceGenerator
  , Binding
  , mkBinding
  , bound
  , bind
  , withConfig
  , bindingRunnable
    -- * Passthrough, assignment and picking
  , runnablePassthrough
  , passthroughTap
  , runnableAssign
  , RunnablePick (..)
  , runnablePick
  , pickRunnable
    -- * Branch and router
  , runnableBranch
  , BranchArm
  , branchCase
  , branchDefault
  , runnableBranchFrom
  , routerRunnable
    -- * Retry, fallbacks and listeners
  , withRetry
  , RetrySettings (..)
  , defaultRetrySettings
  , withFallbacks
  , FallbackSettings (..)
  , defaultFallbackSettings
  , Listeners (..)
  , noListeners
  , withListeners
    -- * Message history
  , MessageHistory (..)
  , inMemoryHistory
  , HistoryOptions (..)
  , defaultHistoryOptions
  , runnableWithMessageHistory
    -- * The drawable graph of a runnable
  , Graph
  , runnableGraph
    -- * Chunks and streams
  , addValues
  , AddChunks (..)
  , Stream (..)
  , streamOfList
  , streamToList
  ) where

import LangChain.Core.Callbacks.Config (RunnableConfig (..), defaultRunnableConfig, ensureConfig)
import LangChain.Core.Runnables.Base
import LangChain.Core.Runnables.Branch
import LangChain.Core.Runnables.Fallbacks (FallbackSettings (..), defaultFallbackSettings, withFallbacks)
import LangChain.Core.Runnables.Graph.Types (Graph)
import LangChain.Core.Runnables.History
import LangChain.Core.Runnables.Iter (Stream (..), streamOfList, streamToList)
import LangChain.Core.Runnables.Node (runnableCall)
import LangChain.Core.Runnables.Passthrough
import LangChain.Core.Runnables.Retry
import LangChain.Core.Runnables.Router
import LangChain.Core.Runnables.Types
import LangChain.Core.Runnables.Utils (AddChunks (..), addValues)
