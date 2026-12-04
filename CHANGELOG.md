# Changelog

All notable changes to `a2a-langgraph` are listed here. Versions follow the
[Package Versioning Policy](https://pvp.haskell.org): `A.B.C.D`, where `A.B` changes when the API
breaks, `C` when something is added and `D` for a fix.

## Unreleased

- First version, extracted from two applications that each had their own copy of this code.
- Add the checkpoint model, the saver interface and the in-memory saver.
- Add the long-term store, its in-memory implementation and its SQLite implementation.
- Add a checkpoint saver conformance suite.
