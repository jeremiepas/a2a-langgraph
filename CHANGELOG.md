# Changelog

All notable changes to `a2a-langgraph` are listed here. Versions follow the
[Package Versioning Policy](https://pvp.haskell.org): `A.B.C.D`, where `A.B` changes when the API
breaks, `C` when something is added and `D` for a fix.

## Unreleased

- First version, extracted from two applications that each had their own copy of this code.
- Add the checkpoint model, the saver interface and the in-memory saver.
- Add the long-term store, its in-memory implementation and its SQLite implementation.
- Add the A2A 1.0 protocol over JSON-RPC: the data model, the client, the WAI server and the in-memory task store.
- Add a checkpoint saver conformance suite.
- Add the typed serializer (`LangGraph.Checkpoint.Serde.*`) and the task cache (`LangGraph.Cache.*`).
- Add the tool framework: the tool and argument-schema types, the two response formats, the tool-error and validation-error policies, the construction, invocation, rendering and conversion helpers, the prompt rendering and the JSON-schema resolver (`LangChain.Core.Tools.*` and `LangChain.Core.Utils.*`).
