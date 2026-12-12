-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The umbrella of the runnable layer, following @runnables/__init__.py@ of
-- @langchain_core@: the call interface, the combinators (sequence, parallel
-- map, lambda, generator, each, binding), passthrough, assignment and picking,
-- branches, routers, retries, fallbacks, lifecycle listeners, the message
-- history, the run configuration, the drawable graph with its Mermaid and ASCII
-- exports, and the iterator helpers of the stream path. The configurable
-- runnables and the PNG export of Python are not ported.
module LangChain.Core.Runnables
  ( -- * The call interface
    Runnable (..)
  , fromFunction
  , invoke
  , ValueRunnable
  , toValue
  , BatchMode (..)
  , BatchResult (..)
  , defaultBatch
  , batchResults
  , batch
  , runnableStream
  , runnableTransform
  , withChainRun
  , runnableCall
  , -- * The run configuration
    RunnableConfig (..)
  , defaultRunnableConfig
  , ensureConfig
  , configsForBatch
  , configCallbackManager
  , Error (..)
  , -- * Combinators
    RunnableSequence
  , runnableSequence
  , sequenceConcat
  , runnableParallel
  , runnableLambda
  , LambdaResult (..)
  , runnableGenerator
  , runnableEach
  , CoerceToRunnable (coerceToRunnable)
  , coerceGenerator
  , Binding
  , ConfigPatch (..)
  , emptyConfigPatch
  , bind
  , withConfig
  , -- * Passthrough, assignment and picking
    runnablePassthrough
  , passthroughTap
  , runnableAssign
  , runnablePick
  , -- * Branch and router
    BranchArm
  , branchCase
  , branchDefault
  , runnableBranch
  , routerRunnable
  , -- * Retry, fallbacks and listeners
    withRetry
  , RetrySettings (..)
  , defaultRetrySettings
  , withFallbacks
  , FallbackSettings (..)
  , defaultFallbackSettings
  , withListeners
  , RootListeners (..)
  , Run (..)
  , -- * Message history
    MessageHistory (..)
  , HistoryOptions (..)
  , defaultHistoryOptions
  , runnableWithMessageHistory
  , -- * The drawable graph
    Graph (..)
  , Node (..)
  , NodeData (..)
  , Edge (..)
  , CurveStyle (..)
  , NodeStyles (..)
  , defaultNodeStyles
  , emptyGraph
  , addNode
  , addEdge
  , extend
  , reid
  , firstNode
  , lastNode
  , trimFirst
  , trimLast
  , runnableGraph
  , MermaidOptions (..)
  , defaultMermaidOptions
  , drawMermaid
  , drawMermaidGraph
  , drawAscii
  , -- * Chunks and iterator helpers
    addValues
  , Stream (..)
  , streamOfList
  , batchIterate
  ) where

import LangChain.Core.Runnables.Base
import LangChain.Core.Runnables.Branch
import LangChain.Core.Runnables.Config
import LangChain.Core.Runnables.Fallbacks
import LangChain.Core.Runnables.Graph.Ascii
import LangChain.Core.Runnables.Graph.Mermaid
import LangChain.Core.Runnables.Graph.Types
import LangChain.Core.Runnables.History
import LangChain.Core.Runnables.Iter (Stream (..), batchIterate, streamOfList)
import LangChain.Core.Runnables.Node
import LangChain.Core.Runnables.Passthrough
import LangChain.Core.Runnables.Retry
import LangChain.Core.Runnables.Router
import LangChain.Core.Runnables.Utils (addValues)
