# Changelog

All notable changes to `a2a-langgraph` are listed here. Versions follow the
[Package Versioning Policy](https://pvp.haskell.org): `A.B.C.D`, where `A.B` changes when the API
breaks, `C` when something is added and `D` for a fix.

## Unreleased

- Add the task planner, the superstep loop, interrupts, replay and the state operations (`LangGraph.Pregel.*`).
- Pause the step of the runner when a task fails with an empty `GraphInterrupt`, as a breakpoint inside a subgraph does.
- Add the stream modes and the stream transformers (`LangGraph.Stream.*`, `LangGraph.Prebuilt.ToolCall`).

## 0.1.1.0

- Add the shared engine types, the run configuration, the retry policy and the cache key.
- Add channels, the channel declaration, checkpoint building and channel errors.
- Add the node layer: node input and output, the channel writes and sends, conditional edges (`LangGraph.Graph.Branch`), the functional API (`LangGraph.Func`: tasks, entrypoints and `Final`) and the node timeout (`LangGraph.Pregel.*`).
- Add the task runner, the background executor, the scratchpad, the managed values and graph validation (`LangGraph.Pregel.Runner`, `LangGraph.Pregel.Executor`, `LangGraph.Scratchpad`, `LangGraph.Managed.*`, `LangGraph.Pregel.Validate`). A submitted action (`submitAsync`) always runs unmasked, whatever the mask state of the caller.

## 0.1.0.0

- Add the event-stream and run-log streaming APIs in `LangChain.Core.Tracers.Stream` and `LangChain.Core.Utils.Uuid`.
- First version, extracted from two applications that each had their own copy of this code.
- Add `LangChain.Core.Runnables`: the runnable interface of `langchain-core` 1.8.6 (invoke, batch under a concurrency limit, stream and transform, reporting to the callbacks of the run configuration), its combinators and wrappers, the drawable graph and its Mermaid and ASCII exports.
- Add the checkpoint model, the saver interface and the in-memory saver.
- Add the long-term store, its in-memory implementation and its SQLite implementation.
- Add the A2A 1.0 protocol over JSON-RPC: the data model, the client, the WAI server and the in-memory task store.
- Add a checkpoint saver conformance suite.
- Add the SQLite checkpoint saver.
- Add the typed serializer (`LangGraph.Checkpoint.Serde.*`) and the task cache (`LangGraph.Cache.*`).
- Port the message layer of `langchain-core` 1.8.6.
- Add the chat model interface (`LangChain.Core.LanguageModels.*`): its result types, the response cache, the global settings, the rate limiter, the model profile and the scripted fake models.
- Add the embedding model interface, the fake embedding models and the in-memory vector store.
- Add the callback layer, the run configuration, the retry of a call and the fake chat models of `langchain-core` 1.8.6.
- Add the LangChain JSON serialization layer (`LangChain.Core.Load.*`).
- Add the tool framework: the tool and argument-schema types, the two response formats, the tool-error and validation-error policies, the construction, invocation, rendering and conversion helpers, the prompt rendering and the JSON-schema resolver (`LangChain.Core.Tools.*` and `LangChain.Core.Utils.*`).
- Add the typed chat model event stream, the compatibility bridge, the finish reasons and the gateway configuration.
- Add the tracer layer (`LangChain.Core.Tracers.*`): the run schema and context, the base tracer, the standard-out tracer, the run collector, the token and cost usage, the export tracer, the OpenTelemetry tracer and the evaluation tracer.
- Add the standard content-block layer of `langchain-core` 1.8.6: the block types, the provider translators and the translator registry (`LangChain.Core.Messages.Content.*`).
- Add the Haskell test modules for the content blocks (a2a-langgraph-core-content-blocks).

