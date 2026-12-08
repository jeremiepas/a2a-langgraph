-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangChain <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The four old-to-current identifier tables and the operations that resolve a
-- legacy identifier to the one the reader builds.
module LangChain.Core.Load.Mapping
  ( IdMap (..)
  , serializableMapping
  , ogSerializableMapping
  , oldCoreNamespacesMapping
  , jsSerializableMapping
  , allMappings
  , resolveId
  , legacyIdsFor
  , withMapping
  ) where

import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import LangChain.Core.Load.Serializable (LCId)

-- | A table that translates an old identifier to the current one.
newtype IdMap = IdMap (Map.Map LCId LCId)
  deriving stock (Eq, Show)

-- | The ported rows of @SERIALIZABLE_MAPPING@: the messages, the generations,
-- the agent actions and the runnables this library ports.
--
-- The prompts, prompt values, documents, output parsers and partner packages of
-- the Python table are absent, so their identifiers are refused.
serializableMapping :: IdMap
serializableMapping =
  IdMap
    ( Map.fromList
        [ (["langchain", "schema", "messages", "AIMessage"], ["langchain_core", "messages", "ai", "AIMessage"])
        , (["langchain", "schema", "messages", "AIMessageChunk"], ["langchain_core", "messages", "ai", "AIMessageChunk"])
        , (["langchain", "schema", "messages", "BaseMessage"], ["langchain_core", "messages", "base", "BaseMessage"])
        , (["langchain", "schema", "messages", "BaseMessageChunk"], ["langchain_core", "messages", "base", "BaseMessageChunk"])
        , (["langchain", "schema", "messages", "ChatMessage"], ["langchain_core", "messages", "chat", "ChatMessage"])
        , (["langchain", "schema", "messages", "FunctionMessage"], ["langchain_core", "messages", "function", "FunctionMessage"])
        , (["langchain", "schema", "messages", "HumanMessage"], ["langchain_core", "messages", "human", "HumanMessage"])
        , (["langchain", "schema", "messages", "SystemMessage"], ["langchain_core", "messages", "system", "SystemMessage"])
        , (["langchain", "schema", "messages", "ToolMessage"], ["langchain_core", "messages", "tool", "ToolMessage"])
        , (["langchain", "schema", "messages", "RemoveMessage"], ["langchain_core", "messages", "modifier", "RemoveMessage"])
        , (["langchain", "schema", "messages", "ChatMessageChunk"], ["langchain_core", "messages", "chat", "ChatMessageChunk"])
        , (["langchain", "schema", "messages", "HumanMessageChunk"], ["langchain_core", "messages", "human", "HumanMessageChunk"])
        , (["langchain", "schema", "messages", "FunctionMessageChunk"], ["langchain_core", "messages", "function", "FunctionMessageChunk"])
        , (["langchain", "schema", "messages", "SystemMessageChunk"], ["langchain_core", "messages", "system", "SystemMessageChunk"])
        , (["langchain", "schema", "messages", "ToolMessageChunk"], ["langchain_core", "messages", "tool", "ToolMessageChunk"])
        , (["langchain", "schema", "agent", "AgentAction"], ["langchain_core", "agents", "AgentAction"])
        , (["langchain", "schema", "agent", "AgentFinish"], ["langchain_core", "agents", "AgentFinish"])
        , (["langchain", "schema", "agent", "AgentActionMessageLog"], ["langchain_core", "agents", "AgentActionMessageLog"])
        , (["langchain", "schema", "output", "ChatGeneration"], ["langchain_core", "outputs", "chat_generation", "ChatGeneration"])
        , (["langchain", "schema", "output", "Generation"], ["langchain_core", "outputs", "generation", "Generation"])
        , (["langchain", "schema", "output", "ChatGenerationChunk"], ["langchain_core", "outputs", "chat_generation", "ChatGenerationChunk"])
        , (["langchain", "schema", "output", "GenerationChunk"], ["langchain_core", "outputs", "generation", "GenerationChunk"])
        , (["langchain", "schema", "runnable", "DynamicRunnable"], ["langchain_core", "runnables", "configurable", "DynamicRunnable"])
        , (["langchain", "schema", "runnable", "RunnableBinding"], ["langchain_core", "runnables", "base", "RunnableBinding"])
        , (["langchain", "schema", "runnable", "RunnableBranch"], ["langchain_core", "runnables", "branch", "RunnableBranch"])
        , (["langchain", "schema", "runnable", "RunnableWithFallbacks"], ["langchain_core", "runnables", "fallbacks", "RunnableWithFallbacks"])
        , (["langchain", "schema", "runnable", "RunnableParallel"], ["langchain_core", "runnables", "base", "RunnableParallel"])
        , (["langchain", "schema", "runnable", "RunnableBindingBase"], ["langchain_core", "runnables", "base", "RunnableBindingBase"])
        , (["langchain", "schema", "runnable", "RouterRunnable"], ["langchain_core", "runnables", "router", "RouterRunnable"])
        , (["langchain", "schema", "runnable", "RunnablePassthrough"], ["langchain_core", "runnables", "passthrough", "RunnablePassthrough"])
        , (["langchain", "schema", "runnable", "RunnableSequence"], ["langchain_core", "runnables", "base", "RunnableSequence"])
        , (["langchain", "schema", "runnable", "RunnableEach"], ["langchain_core", "runnables", "base", "RunnableEach"])
        , (["langchain", "schema", "runnable", "RunnableEachBase"], ["langchain_core", "runnables", "base", "RunnableEachBase"])
        , (["langchain", "schema", "runnable", "RunnableConfigurableAlternatives"], ["langchain_core", "runnables", "configurable", "RunnableConfigurableAlternatives"])
        , (["langchain", "schema", "runnable", "RunnableConfigurableFields"], ["langchain_core", "runnables", "configurable", "RunnableConfigurableFields"])
        , (["langchain", "schema", "runnable", "RunnableWithMessageHistory"], ["langchain_core", "runnables", "history", "RunnableWithMessageHistory"])
        , (["langchain", "schema", "runnable", "RunnableAssign"], ["langchain_core", "runnables", "passthrough", "RunnableAssign"])
        , (["langchain", "schema", "runnable", "RunnablePick"], ["langchain_core", "runnables", "passthrough", "RunnablePick"])
        , (["langchain", "schema", "runnable", "RunnableRetry"], ["langchain_core", "runnables", "retry", "RunnableRetry"])
        ]
    )

-- | The ported rows of @_OG_SERIALIZABLE_MAPPING@: the old bare message
-- identifiers that map to the modern message modules.
ogSerializableMapping :: IdMap
ogSerializableMapping =
  IdMap
    ( Map.fromList
        [ (["langchain", "schema", "AIMessage"], ["langchain_core", "messages", "ai", "AIMessage"])
        , (["langchain", "schema", "ChatMessage"], ["langchain_core", "messages", "chat", "ChatMessage"])
        , (["langchain", "schema", "FunctionMessage"], ["langchain_core", "messages", "function", "FunctionMessage"])
        , (["langchain", "schema", "HumanMessage"], ["langchain_core", "messages", "human", "HumanMessage"])
        , (["langchain", "schema", "SystemMessage"], ["langchain_core", "messages", "system", "SystemMessage"])
        ]
    )

-- | The ported rows of @OLD_CORE_NAMESPACES_MAPPING@: the identifiers written
-- with the @langchain_core@ path that the current instances still declare.
--
-- A row whose target is a prompt, prompt value, document or output parser is
-- absent, so such an identifier is refused.
oldCoreNamespacesMapping :: IdMap
oldCoreNamespacesMapping =
  IdMap
    ( Map.fromList
        [ (["langchain_core", "messages", "ai", "AIMessage"], ["langchain_core", "messages", "ai", "AIMessage"])
        , (["langchain_core", "messages", "ai", "AIMessageChunk"], ["langchain_core", "messages", "ai", "AIMessageChunk"])
        , (["langchain_core", "messages", "base", "BaseMessage"], ["langchain_core", "messages", "base", "BaseMessage"])
        , (["langchain_core", "messages", "base", "BaseMessageChunk"], ["langchain_core", "messages", "base", "BaseMessageChunk"])
        , (["langchain_core", "messages", "chat", "ChatMessage"], ["langchain_core", "messages", "chat", "ChatMessage"])
        , (["langchain_core", "messages", "function", "FunctionMessage"], ["langchain_core", "messages", "function", "FunctionMessage"])
        , (["langchain_core", "messages", "human", "HumanMessage"], ["langchain_core", "messages", "human", "HumanMessage"])
        , (["langchain_core", "messages", "system", "SystemMessage"], ["langchain_core", "messages", "system", "SystemMessage"])
        , (["langchain_core", "messages", "tool", "ToolMessage"], ["langchain_core", "messages", "tool", "ToolMessage"])
        , (["langchain_core", "messages", "chat", "ChatMessageChunk"], ["langchain_core", "messages", "chat", "ChatMessageChunk"])
        , (["langchain_core", "messages", "human", "HumanMessageChunk"], ["langchain_core", "messages", "human", "HumanMessageChunk"])
        , (["langchain_core", "messages", "function", "FunctionMessageChunk"], ["langchain_core", "messages", "function", "FunctionMessageChunk"])
        , (["langchain_core", "messages", "system", "SystemMessageChunk"], ["langchain_core", "messages", "system", "SystemMessageChunk"])
        , (["langchain_core", "messages", "tool", "ToolMessageChunk"], ["langchain_core", "messages", "tool", "ToolMessageChunk"])
        , (["langchain_core", "agents", "AgentAction"], ["langchain_core", "agents", "AgentAction"])
        , (["langchain_core", "agents", "AgentFinish"], ["langchain_core", "agents", "AgentFinish"])
        , (["langchain_core", "agents", "AgentActionMessageLog"], ["langchain_core", "agents", "AgentActionMessageLog"])
        , (["langchain_core", "outputs", "chat_generation", "ChatGeneration"], ["langchain_core", "outputs", "chat_generation", "ChatGeneration"])
        , (["langchain_core", "outputs", "generation", "Generation"], ["langchain_core", "outputs", "generation", "Generation"])
        , (["langchain_core", "outputs", "chat_generation", "ChatGenerationChunk"], ["langchain_core", "outputs", "chat_generation", "ChatGenerationChunk"])
        , (["langchain_core", "outputs", "generation", "GenerationChunk"], ["langchain_core", "outputs", "generation", "GenerationChunk"])
        , (["langchain_core", "runnables", "configurable", "DynamicRunnable"], ["langchain_core", "runnables", "configurable", "DynamicRunnable"])
        , (["langchain_core", "runnables", "base", "RunnableBinding"], ["langchain_core", "runnables", "base", "RunnableBinding"])
        , (["langchain_core", "runnables", "branch", "RunnableBranch"], ["langchain_core", "runnables", "branch", "RunnableBranch"])
        , (["langchain_core", "runnables", "fallbacks", "RunnableWithFallbacks"], ["langchain_core", "runnables", "fallbacks", "RunnableWithFallbacks"])
        , (["langchain_core", "runnables", "base", "RunnableParallel"], ["langchain_core", "runnables", "base", "RunnableParallel"])
        , (["langchain_core", "runnables", "base", "RunnableBindingBase"], ["langchain_core", "runnables", "base", "RunnableBindingBase"])
        , (["langchain_core", "runnables", "router", "RouterRunnable"], ["langchain_core", "runnables", "router", "RouterRunnable"])
        , (["langchain_core", "runnables", "passthrough", "RunnablePassthrough"], ["langchain_core", "runnables", "passthrough", "RunnablePassthrough"])
        , (["langchain_core", "runnables", "base", "RunnableSequence"], ["langchain_core", "runnables", "base", "RunnableSequence"])
        , (["langchain_core", "runnables", "base", "RunnableEach"], ["langchain_core", "runnables", "base", "RunnableEach"])
        , (["langchain_core", "runnables", "base", "RunnableEachBase"], ["langchain_core", "runnables", "base", "RunnableEachBase"])
        , (["langchain_core", "runnables", "configurable", "RunnableConfigurableAlternatives"], ["langchain_core", "runnables", "configurable", "RunnableConfigurableAlternatives"])
        , (["langchain_core", "runnables", "configurable", "RunnableConfigurableFields"], ["langchain_core", "runnables", "configurable", "RunnableConfigurableFields"])
        , (["langchain_core", "runnables", "history", "RunnableWithMessageHistory"], ["langchain_core", "runnables", "history", "RunnableWithMessageHistory"])
        , (["langchain_core", "runnables", "passthrough", "RunnableAssign"], ["langchain_core", "runnables", "passthrough", "RunnableAssign"])
        , (["langchain_core", "runnables", "passthrough", "RunnablePick"], ["langchain_core", "runnables", "passthrough", "RunnablePick"])
        , (["langchain_core", "runnables", "retry", "RunnableRetry"], ["langchain_core", "runnables", "retry", "RunnableRetry"])
        ]
    )

-- | The ported rows of @_JS_SERIALIZABLE_MAPPING@: the message identifiers the
-- JavaScript package writes without the module segment.
jsSerializableMapping :: IdMap
jsSerializableMapping =
  IdMap
    ( Map.fromList
        [ (["langchain_core", "messages", "AIMessage"], ["langchain_core", "messages", "ai", "AIMessage"])
        , (["langchain_core", "messages", "AIMessageChunk"], ["langchain_core", "messages", "ai", "AIMessageChunk"])
        , (["langchain_core", "messages", "BaseMessage"], ["langchain_core", "messages", "base", "BaseMessage"])
        , (["langchain_core", "messages", "BaseMessageChunk"], ["langchain_core", "messages", "base", "BaseMessageChunk"])
        , (["langchain_core", "messages", "ChatMessage"], ["langchain_core", "messages", "chat", "ChatMessage"])
        , (["langchain_core", "messages", "ChatMessageChunk"], ["langchain_core", "messages", "chat", "ChatMessageChunk"])
        , (["langchain_core", "messages", "FunctionMessage"], ["langchain_core", "messages", "function", "FunctionMessage"])
        , (["langchain_core", "messages", "FunctionMessageChunk"], ["langchain_core", "messages", "function", "FunctionMessageChunk"])
        , (["langchain_core", "messages", "HumanMessage"], ["langchain_core", "messages", "human", "HumanMessage"])
        , (["langchain_core", "messages", "HumanMessageChunk"], ["langchain_core", "messages", "human", "HumanMessageChunk"])
        , (["langchain_core", "messages", "RemoveMessage"], ["langchain_core", "messages", "modifier", "RemoveMessage"])
        , (["langchain_core", "messages", "SystemMessage"], ["langchain_core", "messages", "system", "SystemMessage"])
        , (["langchain_core", "messages", "SystemMessageChunk"], ["langchain_core", "messages", "system", "SystemMessageChunk"])
        , (["langchain_core", "messages", "ToolMessage"], ["langchain_core", "messages", "tool", "ToolMessage"])
        , (["langchain_core", "messages", "ToolMessageChunk"], ["langchain_core", "messages", "tool", "ToolMessageChunk"])
        ]
    )

-- | The union of the four tables in the Python order @SERIALIZABLE_MAPPING@,
-- @OLD_CORE_NAMESPACES_MAPPING@, @_OG_SERIALIZABLE_MAPPING@ and
-- @_JS_SERIALIZABLE_MAPPING@.
--
-- A later table overrides an earlier key, so a caller resolves the same
-- identifier the Python reader does. The tables are listed latest-first for
-- the left-biased 'Map.unions'.
allMappings :: IdMap
allMappings =
  IdMap
    ( Map.unions
        [ unIdMap jsSerializableMapping
        , unIdMap ogSerializableMapping
        , unIdMap oldCoreNamespacesMapping
        , unIdMap serializableMapping
        ]
    )

-- | Translate an old identifier to the current one.
--
-- An identifier the table does not list is returned unchanged, as the Python
-- @ALL_SERIALIZABLE_MAPPINGS.get(mapping_key, mapping_key)@ does.
resolveId :: IdMap -> LCId -> LCId
resolveId (IdMap mapping) identifier =
  Map.findWithDefault identifier identifier mapping

-- | Every old identifier the table translates to the given current identifier.
--
-- This is the reverse of 'resolveId': it is how the reader accepts the legacy
-- keys of a type the registry lists, following
-- @_compute_allowed_class_paths@.
legacyIdsFor :: IdMap -> LCId -> Set LCId
legacyIdsFor (IdMap mapping) current =
  Set.fromList
    [ old
    | (old, target) <- Map.toList mapping
    , target == current
    ]

-- | Add a caller's old-to-current mapping.
--
-- A row for the same old identifier is overridden, so a caller's mapping takes
-- precedence over the ported tables, as @additional_import_mappings@ does.
withMapping :: LCId -> LCId -> IdMap -> IdMap
withMapping old current (IdMap mapping) =
  IdMap (Map.insert old current mapping)

-- | The rows of a table as a map, used to build the union.
unIdMap :: IdMap -> Map.Map LCId LCId
unIdMap (IdMap mapping) = mapping
