# a2a-langgraph

[![CI](https://github.com/jeremiepas/a2a-langgraph/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/a2a-langgraph/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/a2a-langgraph.svg)](https://hackage.haskell.org/package/a2a-langgraph)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

A port of the LangGraph agent graph engine, with agents served over A2A.

## Use it

Add the package to the `build-depends` of your cabal file:

```cabal
build-depends: a2a-langgraph ^>=0.1
```

## Example

Run the checkpoint conformance suite against the in-memory saver:

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Data.Text (Text)
import LangGraph.Checkpoint.Base (CheckpointSaver, checkpointSerdeConfig)
import LangGraph.Checkpoint.Conformance (conformanceSpec)
import LangGraph.Checkpoint.Conformance.Initializer (checkpointerTest)
import LangGraph.Checkpoint.Memory (memoryCheckpointSaver, newMemorySaver)
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ conformanceSpec $ checkpointerTest "InMemorySaver" newSaver
  where
    newSaver :: IO (CheckpointSaver Text)
    newSaver = memoryCheckpointSaver <$> newMemorySaver checkpointSerdeConfig
```

### Build a checkpoint

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Data.Map.Strict qualified as Map
import Data.Time (getCurrentTime)
import LangGraph.Checkpoint.Base
import LangGraph.Checkpoint.Id (newCheckpointId)

newCheckpoint :: IO (Checkpoint String)
newCheckpoint = do
  checkpointId <- newCheckpointId Nothing
  checkpointTimestamp <- getCurrentTime
  pure Checkpoint
    { checkpointVersion = 1
    , checkpointId
    , checkpointTimestamp
    , checkpointValues = Map.fromList [("msg", "hello")]
    , checkpointChannelVersions = Map.fromList [("msg", VersionInt 1)]
    , checkpointVersionsSeen = Map.empty
    , checkpointUpdatedChannels = Just ["msg"]
    }
```

The identifier sorts by time, so a saver can list or find the latest checkpoint by comparing
identifiers alone.

## Checkpoint saver conformance

`LangGraph.Checkpoint.Conformance` checks a checkpoint saver against the behaviour a LangGraph saver
must provide. It builds an hspec specification for a test tree and runs the same checks in a
validation run that returns a report, so a saver can be checked in CI and inspected from a program
without duplicating the checks.

### Register a saver

A saver is described by a `CheckpointerTest`: a name, an action that creates a fresh saver, the
capabilities it declares, the capabilities to skip, and an optional lifespan. `checkpointerTest`
starts the registration, `declaring` adds capabilities and `skipping` leaves some out.
`withLifespan` installs a lifespan that starts before the first group of checks and ends after the
last. A registration that declares no capability set gets the five base capabilities, and one
without a lifespan gets one that does nothing.

The suite knows nine capabilities. The base five are `put`, `put_writes`, `get_tuple`, `list` and
`delete_thread`; the extended four are `delete_for_runs`, `copy_thread`, `prune` and
`delta_channel_history`. `Capabilities` names them, renders them back to the names the Python
LangGraph suite uses, and rejects any other name. Detection reports the declared capabilities as
detected and the others as missing; a missing capability or one that is skipped is reported as not
implemented and its checks are not run.

| Capability | Set | Checks |
| --- | --- | ---: |
| `put` | base | 17 |
| `put_writes` | base | 10 |
| `get_tuple` | base | 11 |
| `list` | base | 16 |
| `delete_thread` | base | 5 |
| `delete_for_runs` | extended | 7 |
| `copy_thread` | extended | 8 |
| `prune` | extended | 8 |
| `delta_channel_history` | extended | 10 |

The checks cover the stored checkpoint, its channel values and versions, its metadata, its
namespaces, its pending writes and its parent link; listing with filters, cursors and limits;
deleting a thread or a run; copying a thread; pruning with `keep_latest` or `delete`; and replaying
the channel history up to a checkpoint.

## Using the SQLite checkpoint saver

Run the checkpoint conformance suite against the SQLite Saver:

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Data.Text (Text)
import LangGraph.Checkpoint.Base (CheckpointSaver, checkpointSerdeConfig)
import LangGraph.Checkpoint.Conformance (conformanceSpec)
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability
      ( CapDeleteThread
      , CapDeltaChannelHistory
      , CapGetTuple
      , CapList
      , CapPut
      , CapPutWrites
      )
  )
import LangGraph.Checkpoint.Conformance.Initializer (checkpointerTest, declaring)
import LangGraph.Checkpoint.Sqlite (newSqliteSaver, sqliteCheckpointSaver)
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ conformanceSpec $
  declaring
    [ CapPut
    , CapPutWrites
    , CapGetTuple
    , CapList
    , CapDeleteThread
    , CapDeltaChannelHistory
    ]
    (checkpointerTest "SqliteSaver" newSaver)
  where
    newSaver :: IO (CheckpointSaver Text)
    newSaver =
      sqliteCheckpointSaver <$> newSqliteSaver checkpointSerdeConfig "checkpoints.db"
```

`newSqliteSaver` creates a saver backed by a SQLite file. The `SqliteSaver` module also exports `newSqliteSaverFromConnection` and `withSqliteSaver`, which can be used when an existing connection is already available.  The SQLite saver implements all standard checkpoint capabilities – `put`, `put_writes`, `get_tuple`, `list`, `delete_thread`, and `delta_channel_history`.  Operations that finish on a write commit the transaction before returning.  Unsupported operations such as `delete_for_runs`, `copy_thread` and `prune` will return a `SaverUnsupported` error.

### Run the suite

`conformanceSpec` turns a registration into an hspec `Spec`. Each declared capability that is not
skipped gets one `describe` block and one fresh saver from the registration's action, so the checks
of a capability share a saver and no two capabilities share one. The lifespan starts once before
the first block and ends once after the last. A skipped capability has no block and creates no
saver. `conformanceSpecWith` runs the same suite with an explicit capability selection.

### Validate and report

`validate` runs the checks from a program. With no capability selection it considers all nine
capabilities; with a selection it runs only the selected ones. Either way the returned
`CapabilityReport` holds one `CapabilityResult` per capability, including entries that were not
detected, skipped or not selected; those entries create no saver and count as not implemented and
skipped. A result records whether the capability was detected, whether it passed, the number of
checks that passed, failed and skipped, and the failure messages.

`passedAllBase` and `passedAll` answer whether the five base capabilities passed and whether every
detected capability passed. `conformanceLevel` names one of four levels:

- `FULL`: every detected capability passed.
- `BASE+PARTIAL`: the five base capabilities passed, but a detected extended capability did not.
- `BASE`: at least one base capability passed, but the base set did not fully pass.
- `NONE`: nothing passed.

`renderReport` writes the text form: a base section, an extended section, one status per capability
(`passed`, `failed` with the number of failed checks, `skipped`, or `not implemented`) and the final
line `Result: <level> (<passed>/<detected>)`. `reportToJSON` writes the same values as JSON.

Progress can be reported while a run goes on. `quietProgress` writes nothing; `dotProgress` writes
`⊘ <name> (not implemented)` for a missing capability, one `.` per passing check and one `F` per
failing check, then a newline per capability; `verboseProgress` writes a line per check with `✓` or
`✗` and the check name, and indents the error of a failing check.

### Test data

`LangGraph.Checkpoint.Conformance.TestUtils` provides the builders the checks store:
`generateCheckpoint`, `generateConfig` and `generateMetadata`, plus `putTestCheckpoint` and
`putTestCheckpoints` for one or a grid of stored checkpoints and `buildDeltaChain` for the channel
history group. It also provides comparison helpers for a checkpoint and for a tuple; a failed
comparison names the field that differs, such as `channel_values` or `parent_config`.

The package's own test suite registers its in-memory saver as `InMemorySaver` and requires the
complete suite to pass: nine detected capabilities, all 92 checks passing and the conformance level
`FULL`.

## Checkpoints

The checkpoint layer records a graph's state so a run can resume, replay or fork. It lives in five
modules:

- `LangGraph.Checkpoint.Base`: the checkpoint record, its metadata, the tuple a saver returns, the
  run-configuration keys, the delta channel history type and the `CheckpointSaver` record.
- `LangGraph.Checkpoint.Id`: UUID version 6 checkpoint identifiers that sort by time.
- `LangGraph.Checkpoint.Memory`: the in-memory saver.
- `LangGraph.Checkpoint.Serde.Base`: the typed serializer core: type tags, typed values, errors, the
  allowlist and the encode/decode functions.
- `LangGraph.Checkpoint.Serde.Types`: delta snapshot values, `Send` and the reserved channel names.

### The record

A `Checkpoint v` has format version `1`, an identifier, an ISO 8601 timestamp, the values of its
channels, a version per channel, the versions each node has seen and an optional list of updated
channels. A `ChannelVersion` is an integer, a floating-point number or text. `CheckpointMetadata`
carries the source (`input`, `loop`, `update` or `fork`), the step, parent identifiers by namespace,
the run identifier, the delta counters and extra keys. On a write, the saver merges the
configuration's `metadata` and `configurable` values into it: existing keys win, reserved keys and
keys starting with `__` are skipped, and NUL is removed from text.

A `CheckpointTuple v` carries a checkpoint, the configuration that addresses it, its metadata, an
optional parent configuration and optional pending writes. A pending write is a task identifier, a
channel name and a value.

### Addressing a checkpoint

A `CheckpointConfig` names a `thread_id`, which is required; a `checkpoint_ns`, which is optional
and empty at the root; and a `checkpoint_id`, which is optional. Without an identifier a saver
returns the latest checkpoint in the thread and namespace; with one it returns that exact
checkpoint. `rootConfig`, `withCheckpointId` and `getCheckpointId` build and read these
configurations.

### The saver

`CheckpointSaver v` is one record of `IO` operations: get a tuple, list, put, put writes, delete a
thread, delete for runs, copy a thread, prune, next channel version and delta history. Every
operation returns an `Either SaverError`; a failure is a value and never an exception through the
interface. There is no asynchronous twin. `withAllowlist` derives a saver with a wider serializer
allowlist while sharing its storage; the original keeps its own allowlist.

### Reading, listing and writing

A get returns the tuple named by the thread, namespace and optional identifier, or nothing when the
thread or identifier is unknown. A list returns tuples newest first; its base configuration filters
by thread, namespace and identifier, its metadata filter keeps only the tuples whose metadata
matches every requested key, its `before` cursor excludes the named checkpoint and every later one,
and its limit caps the result. A put stores the checkpoint, its channel blobs and its parent link,
and returns the configuration that names the stored checkpoint. The put-writes operation stores the
intermediate writes with their task path and index, keeps `__error__`, `__scheduled__`, `__interrupt__`
and `__resume__` apart, and ignores a repeated write. A checkpoint is read with its writes ordered by
task path, then task identifier, then index, so a write without a task path replays first.

`LangGraph.Checkpoint.Memory` provides `newMemorySaver` and `memoryCheckpointSaver`. It stores
checkpoints by thread, namespace and identifier, channel values as blobs by channel and version, and
pending writes by checkpoint and task. A blob written with the empty marker, or a channel version
without a blob, is omitted when the checkpoint is read.

### Maintenance and versions

A delete removes every namespace of a thread, a delete-for-runs removes the checkpoints and writes
of the given run identifiers, a copy carries a whole chain to another thread, and a prune keeps the
latest checkpoint and its writes or removes the thread. Threads that are not named keep their data.
The default next version is `1` when there is none and the current version plus `1` for an integer
or floating-point current version; text is an unsupported operation. The in-memory saver returns a
49-character string of a 32-digit integer, a dot and a 16-digit fraction, so its string order is the
version order.

### Identifiers

`newCheckpointId` returns a 36-character lowercase UUID version 6 string, with an optional 14-bit
clock sequence, a random node and the RFC 4122 variant. The time field is the number of
100-nanosecond intervals since 1582-10-15; a process-global guard makes each identifier compare
greater than the previous one. `newCheckpointIdAt` takes a fixed time for tests.

### Delta channels

A `DeltaSnapshot v` wraps the value a delta channel stores at a snapshot, and `Send a` carries a
node name and an argument. The reserved channel names are `__error__`, `__scheduled__`,
`__interrupt__`, `__resume__` and `__pregel_tasks`. A `DeltaChannelHistory v` returns the writes of a
channel and an optional seed. The history walk follows the parent chain, excludes the target
checkpoint's own writes, returns writes oldest first and stops at the nearest ancestor that stores
the channel; a plain value stored before the delta channel works as a seed. Writes order by task
path, then task identifier, then index, so a write without a task path comes first and parallel
tasks replay in path order.

## Build and test

The compiler and cabal are pinned with [devenv](https://devenv.sh):

```bash
devenv shell -- lib-ci      # build, tests, cabal check, docs, and a build from the source tarball
devenv shell -- lib-test    # the tests only
```

Without devenv, a GHC listed in `tested-with` and `cabal test` are enough.

## Versions and releases

Versions follow the [Package Versioning Policy](https://pvp.haskell.org). Each release is a tag
`v<version>`, a GitHub release with the source tarball, and the same tarball on
[Hackage](https://hackage.haskell.org/package/a2a-langgraph). See [CHANGELOG.md](CHANGELOG.md).

## Contributing

Issues and pull requests are welcome: see [CONTRIBUTING.md](CONTRIBUTING.md). To report a
vulnerability, see [SECURITY.md](SECURITY.md).

## License

[MIT](LICENSE)
