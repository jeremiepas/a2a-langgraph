# a2a-langgraph

[![CI](https://github.com/jeremiepas/a2a-langgraph/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/a2a-langgraph/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/a2a-langgraph.svg)](https://hackage.haskell.org/package/a2a-langgraph)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fjeremiepas%2Fa2a-langgraph%2Fbadges%2Fhackage-avionix.json)](https://hackage.avionix.space/package/a2a-langgraph)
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

## Channels

The channel layer holds the state of a graph run: one channel per field of the state, each collecting
the values a step writes to its field and applying them to the channel's current value. A channel
reports whether it changed, its current value, and the stored form that the checkpoint layer persists,
so a run can be resumed, replayed or forked. The channel layer is a port of the channels of `langgraph`,
following `langgraph/channels` and `langgraph/pregel`. It lives in twelve modules:

- `LangGraph.Channels.Base`: the `Channel` class, its three associated types and its operations, and
  the default availability, copy, consume and finish.
- `LangGraph.Channels`: the umbrella that re-exports the base class and the ten channel kinds.
- `LangGraph.Channels.LastValue`: the last-value channel and its after-finish variant.
- `LangGraph.Channels.Topic`: the topic channel that collects the values of a step.
- `LangGraph.Channels.BinaryOperatorAggregate`: the binary-operator aggregate channel.
- `LangGraph.Channels.EphemeralValue`: the ephemeral-value channel.
- `LangGraph.Channels.AnyValue`: the any-value channel.
- `LangGraph.Channels.UntrackedValue`: the untracked-value channel.
- `LangGraph.Channels.NamedBarrierValue`: the named-barrier value channel and its after-finish
  variant.
- `LangGraph.Channels.Delta`: the delta channel, its replay and its snapshot cadence.
- `LangGraph.Channels.Declare`: the declaration of the channels of a typed state.
- `LangGraph.Channels.Checkpoint`: building a checkpoint from channels and restoring channels from a
  checkpoint.

The channel errors, and the loop errors a channel or the loop raises, are in `LangGraph.Errors`, which
re-exports the shared `GraphError` of `LangGraph.Types` rather than defining a second error type.

### The channel interface

`Channel` is one class with three associated types: the value a channel reads, the update a step
writes, and the stored form that the checkpoint persists. Its operations are: `channelUpdate`, which
takes the sequence of all the writes a channel received in one step and returns whether the channel
changed; `channelRead`, which returns the current value; `channelAvailable`, which reports whether the
channel is available; `channelStored`, which takes the stored form; `channelRestore`, which restores a
channel from a stored form; `channelCopy`, which copies a channel; `channelConsume`, which consumes the
channel; and `channelFinish`, which finishes it. The order of the updates in the sequence is
arbitrary, and an empty sequence is always accepted. An update returns whether the channel changed and
reports an invalid update as an error. A read fails with an empty-channel error when the channel was
never updated or was cleared. The default stored form of an empty channel is absent, the default
consume and finish report no change, and restoring a channel from its stored form gives a channel with
the same value and the same configuration.

### The last-value channel

A last-value channel holds at most one value per step. An empty sequence leaves it unchanged, one
write stores that value, and more than one write in the same step fails with an invalid update error
whose message starts with `At key '<name>': Can receive only one value per step.` and carries the code
`INVALID_CONCURRENT_GRAPH_UPDATE`. A fresh channel is unavailable, and its stored form is its value, or
absent when empty. A copy of a channel holds an independent value: updating the copy leaves the original
unchanged.

### The last-value-after-finish channel

A last-value-after-finish channel holds a value but is available only after finish. An update stores
the last value and clears the finished flag. A read fails until finish is called, and fails again once
the value has been consumed. Finish sets the finished flag and reports a change only when a value is
present and the channel is not already finished. Consume reports a change and clears both the value and
the flag only when the channel is finished. The stored form is the pair of the value and the finished
flag, or absent when there is no value.

### The topic channel

A topic channel collects the values of a step. An update is a sequence of writes, each write a list of
values; the channel concatenates the writes, which flattens one level, so the writes `["a"]` and
`["b"]` contribute `a` and `b`, and the write `["c", "d"]` contributes `c` and `d`. Without
accumulation, an update replaces the previous step's values and reports a change when the previous
step's values were not empty; with accumulation, values are appended across steps. A read returns the
collected values as a fresh list and fails when there are none. An empty update clears a
non-accumulating channel and reports whether it cleared anything. The stored form is the list of
values.

### The binary-operator aggregate channel

A binary-operator aggregate channel folds each new value into the current value with a
caller-supplied operator. A channel restored from an absent stored form starts at the empty value of
its type when the type has one — `0` for an integer, `[]` for a list, `{}` for a map, a set for a set —
and is unavailable when the type has no empty value. When the type has no empty value, the first update
becomes the value instead of being folded. An empty sequence reports no change. An overwrite in the
sequence replaces the accumulated value, drops the writes before it and ignores the writes after it;
two overwrites in one step fail with an invalid update error whose message says `Can receive only one
Overwrite value per super-step.` and carries the code `INVALID_CONCURRENT_GRAPH_UPDATE`.

### The ephemeral-value channel

An ephemeral-value channel keeps the value of the step immediately preceding and clears it on the next
update. With the guard enabled, which is the default, more than one write in one step fails with an
invalid update error whose message names the guard; with the guard disabled, the last value of the
sequence is stored. An update with an empty sequence clears a present value and reports a change, and
reports no change when the channel is already empty. The stored form is the value, or absent.

### The any-value channel

An any-value channel stores the last value received and assumes that all values of one step are equal.
It accepts any number of values per step without a guard, storing the last one. An update with an empty
sequence clears a present value and reports a change, and reports no change when the channel is already
empty. It is unavailable before its first update, and its stored form is its value, or absent.

### The untracked-value channel

An untracked-value channel stores the last value received and is never checkpointed. With the guard
enabled, which is the default, more than one write in one step fails with an invalid update error whose
message names the guard; with the guard disabled, the last value is stored. Its stored form is always
absent, so a channel restored from a checkpoint is empty. An empty sequence reports no change.

### The named-barrier value channel

A named-barrier value channel waits for a set of named values before making the channel available. An
update records each value that belongs to the declared names and fails with an invalid update error
when a value is not one of the names, naming the key, the value and the names. A read returns the unit
value only when every name has been seen. Consume clears the seen names and reports a change only when
every name was seen. The stored form is the set of seen names. The after-finish variant becomes readable
only after finish, reports a change from finish only when every name was seen and the channel was not
already finished, and clears both the names and the finished flag on consume; its stored form is the pair
of the seen names and the finished flag.

### The delta channel

A delta channel stores only a marker in checkpoints and rebuilds its value by replaying writes through
a caller-supplied reducer. The reducer receives the current value and the whole batch of one step's
writes in a single call. A channel restored from an absent stored form or from `Nothing` starts at the
empty value of its value type; a snapshot blob restores its value, and a plain value is used as-is. An
update calls the reducer with the current value and the list of writes, replaces the value with a single
overwrite in the batch, fails with an invalid update error when two overwrites are in one batch, and
reports no change on an empty sequence. The stored form is always absent; a snapshot is written by the
checkpoint builder, not by the channel. The snapshot frequency defaults to `100`, and a frequency that
is not positive is rejected.

### Delta snapshot cadence and counters

Which delta channels need a snapshot is decided from two counters per channel: the number of updates
since the last snapshot and the number of supersteps since the last snapshot. A delta channel
snapshots when either its update counter reaches its snapshot frequency or its superstep counter
reaches `5000`. A channel that has no channel version was never written on the branch and must not
snapshot. The counters advance by one superstep for every delta channel of the checkpoint and by one
update for each channel the step wrote, and are reset to `(0, 0)` for each channel that snapshots. A
delta channel that a step's writes set with an overwrite is added to the snapshot set, as is a delta
channel touched by the pending writes of a checkpoint that a new branch starts from.

### Channel errors and error codes

Channel failures are reported as typed errors, following `ErrorCode`, `create_error_message` and
`InvalidUpdateError` of `langgraph/errors.py`, and the empty-channel error that the same file
re-exports. The error codes are the five Python values `GRAPH_RECURSION_LIMIT`,
`INVALID_CONCURRENT_GRAPH_UPDATE`, `INVALID_GRAPH_NODE_RETURN_VALUE`, `MULTIPLE_SUBGRAPHS` and
`INVALID_CHAT_HISTORY`. An invalid update carries a message; when the message is built from a code it
ends with a line of the form
`For troubleshooting, visit: https://docs.langchain.com/oss/python/langgraph/errors/<CODE>`. An empty
channel is reported as its own error value, distinct from an invalid update, so a caller can tell
"never written" from "written wrongly".

### Errors raised by the loop

`LangGraph.Errors` provides the other error values of `langgraph/errors.py` that a channel or the loop
raises, as one Haskell error type that wraps the shared `GraphError` of `LangGraph.Types` and re-exports
it rather than defining a second recursion, interrupt, timeout or invalid-update error. The additional
cases are: an empty input; a drained run with its reason, whose message is `Graph drained: <reason>`; a
task that the executor cannot find; an unknown interrupt with a match reason (`not_pending`, `empty_map`
or `ambiguous`), the interrupt identifiers of the answer and the identifiers still pending; a command
addressed to a parent graph; a node cancelled because its body cancelled itself, carrying the node name;
and a channel that cannot restore its stored form, carrying the channel name and the serializer error.
The `NodeError` value of the same file carries the failed node's name and its exception, for an error
handler that receives it.

### Empty checkpoint and checkpoint built from channels

A checkpoint can be built from live channels. An empty checkpoint has format version `4`, a time-sorting
identifier generated with clock sequence `-2`, the current time, and empty channel values, channel
versions and versions seen. A checkpoint built from channels keeps the previous channel versions, takes
each channel's stored form and omits the absent ones, writes a delta snapshot for every delta channel in
the snapshot set, bumps the version of a snapshotted channel whose version has not moved since the last
stored checkpoint, carries the updated channel names sorted, and uses the given identifier or a
time-sorting one built with the step as clock sequence. A copy has the same checkpoint fields; because
Haskell values are immutable, the copy can be changed without affecting the original. The exit-mode task
identifier embeds the zero-padded superstep in the first group of a valid identifier, and the late
variant starts with `ffffffff` and embeds the superstep in its second and third groups.

### Snapshot bumps and versions seen

Versions seen is kept consistent when a snapshot bumps a channel without a write. When a snapshot-only
bump advances a channel from an old version to a new one, every node that had seen the old version is
recorded as having seen the new one, so the bump does not re-fire `interrupt_before` or rerun
subscribers. The library keeps, under the reserved versions-seen key, the new version and the version
the node really read, and can return the versions seen as the nodes read them: the bumped channel's
entry goes back to the version the node really read, or disappears when it never read one.

### Restoring channels from a checkpoint

Channels are restored from a checkpoint. Every channel whose stored form is present in the checkpoint
is restored from it, and a channel with no stored form is restored from the absent form. A delta channel
or a binary-operator aggregate that has a channel version but no stored form is rebuilt from its delta
history: a delta channel by restoring the nearest seed and replaying the writes oldest first through
`replay_writes`, a binary-operator aggregate by applying the writes one at a time so a second overwrite
is not rejected. All the channels that need a history are fetched in one call to the saver. When a
channel needs a history and no saver or no configuration was passed, the restore fails before any
channel is built, with an error that names the channels.

### Declaring the channels of a typed state

The channels of a typed state are declared explicitly, because a Haskell record has no runtime annotation
to read. A declaration binds three types: the state record that a node reads, the record of channel
values that holds the live channels, and the record of updates that a node writes, with one field per
channel. Each field names its channel kind, gives the channel's initial value, reads and writes the
channel in the channel record, and places the channel's value in the state record; a field with an empty
channel places the declared initial value in the state record while the channel stays unavailable. The
declaration applies one step's updates by extracting each declared field's optional update, calling that
channel's update once with the whole list, and reporting whether any channel changed; it assembles the
state record from the channels; it delegates availability, consume, finish and copy to each channel; and
it turns the channel record into a checkpoint map and back. Nothing in the declaration is read from a
runtime annotation or a type name, so a field that the declaration does not name cannot be updated or
checkpointed.

## Serialization

The serializer writes a value as a type tag and a payload of bytes and reads it back only for a
declared type. `LangGraph.Checkpoint.Serde.Base` holds the core the checkpoint layer already uses;
this change adds the richer encoding, the allowlist, the event hooks and the AES layer:

- `LangGraph.Checkpoint.Serde.JsonPlus`: the default serializer. It covers the value types of the
  Python `jsonplus` serializer and is the one to use for a graph.
- `LangGraph.Checkpoint.Serde.Allowlist`: collects the type tags reachable from a state record and
  its channels and builds a serializer allowlist from them.
- `LangGraph.Checkpoint.Serde.Encrypted`: the AES-GCM serializer.
- `LangGraph.Checkpoint.Serde.EventHooks`: the listener registry and the events a read emits.

### The typed serializer

`dumpsTyped` writes a value as a `TypedValue`: the tag of its type and its payload. `loadsTyped`
reads a `TypedValue` at the type the caller asks for, and only at that type. A `ByteString` is
written under the reserved `bytes` tag and read back unchanged; `Nothing` is written under the
reserved `null` tag with an empty payload.

The default instances cover booleans, integers, floating-point numbers, text, bytes, lists, maps,
sets, sequences, tuples, dates, times, time zones, UUIDs, decimal numbers, records and enums. A
value written and read back at the same type is equal to the original, including a map whose keys
are tuples and a record whose fields are themselves records.

A tag the serializer does not recognize is an error and never a fallback. An unknown wire encoding
is an `UnknownEncoding`, an unknown type tag is an `UnknownTypeTag`, and a payload that cannot be
decoded is a `DecodeFailed` that carries the tag and a short reason. A truncated payload, a field of
the wrong type or a record whose constructor rejects its fields yields no partial value and no raw
payload.

### Declaring a state type

A caller makes its own state type serializable by defining a `SerdeType` instance: a stable tag, an
encoder and a decoder, and the tags its fields reach. Writing needs no further registration; reading
also needs the tag in the serializer allowlist. A declaration exposes its field tags through
`serdeTags` so the allowlist can collect them.

### The allowlist

The serializer decodes only types declared for the graph. Its `SerdeConfig` carries the set of tags
a read may decode; a tag outside the set is a `BlockedType` and the payload is never used to
construct a value. The built-in safe tags (`null`, `bytes` and the primitive value tags) are always
allowed, and `withAllowedTags` adds the graph's own tags.

`collectSerdeTags` walks a state record and the value and update types of its channels, recursing
through `Maybe`, lists, sequences, sets, maps and tuples. It includes the tag of each record or enum
it meets and stops at `Any` and literal types. `buildSerdeAllowlist` unions the collected tags with
the built-in safe tags and returns a `SerdeConfig` that can be used directly as an allowlist.

### Event hooks

`LangGraph.Checkpoint.Serde.EventHooks` holds a registry of listeners. Registering a listener returns
an action that unregisters it. Every allowlist decision emits one `SerdeEvent` with a
`SerdeEventKind`, a module and a name, and, for a method decision, the method name: `TypeBlocked` for
a tag outside the allowlist, `TypeUnregistered` for a declared tag outside the graph allowlist, and
`MethodBlocked` for a refused method. A type in the built-in safe set or in the allowlist emits no
event. The IO-facing `Serde` record and `loadsTypedIO` emit the events the pure decoder returns. A
listener that throws is caught and written to standard error; the other listeners still receive the
event and the read returns its normal result.

### Encryption

`LangGraph.Checkpoint.Serde.Encrypted` implements the encrypted serializer with AES in GCM mode,
named `aes`. The cipher is built by `newAesCipher` from an `AESKey`: `mkAESKey` builds a key from an
explicit argument and `aesCipherFromEnv` from the `LANGGRAPH_AES_KEY` environment variable. A key
must be 16, 24 or 32 bytes long; a missing or wrong-length key is a `SerdeConfigError` before any
value is written.

`encryptedDumpsTyped` writes the inner type tag followed by `+aes` and a payload of a 12-byte nonce,
a 16-byte authentication tag and the ciphertext. `encryptedLoadsTyped` reads it back, and a tag
without `+` is delegated to the inner serializer, so a plain value still reads. A value whose cipher
is unknown is an `UnsupportedCipher`, and a payload shorter than the 28-byte nonce and tag, a bad
authentication tag or altered ciphertext is a `DecryptionFailed`; no ciphertext, plaintext or default
value is returned on failure. `encryptedWithAllowlist` returns a new encrypted serializer that shares
the cipher and merges the tag into the inner allowlist, and the original keeps its old allowlist.

## Serialization to JSON

The checkpoint serializer in the section above writes a value as a type tag and a payload of bytes.
The modules of `LangChain.Core.Load` write a LangChain object as a JSON document that a Python
LangChain program reads back, and read such a document into a typed Haskell value. One rule keeps
the two worlds safe: on read, only the identifiers the caller declared are ever built, and every
secret comes from the caller rather than from the payload.

The change is six modules. `LangChain.Core.Load` re-exports the public names of the other five so a
caller can import one module; `LangChain.Core.Load.Serializable` holds the `LCSerializable`
declaration a type implements and the writer `toSerialized`, together with the `Loaded` value a
typed read recovers and the `LoadError` a refusal returns; `LangChain.Core.Load.Dump` holds the
`Dumpable` class and `dumps` that render a value as JSON text; `LangChain.Core.Load.Load` holds the
reader `loads` and `loadAs`, the `Registry` of allowed identifiers and the `LoadPolicy` that tunes a
read; `LangChain.Core.Load.Mapping` translates an old identifier to the current one before
construction; and `LangChain.Core.Load.Validation` holds the escaping that keeps a user dictionary
from being read as an object and the Jinja2 template refusal.

### The wire format

A serializable object is written as a JSON object with four keys. `lc` is the integer `1`, `type`
is the text `"constructor"`, `id` is the identifier as a list of text segments and `kwargs` is the
object of constructor arguments. The identifier is the type's namespace followed by its type name,
so a `Point` in the `["my", "app"]` namespace carries `["my", "app", "Point"]`.

A field is written when it is required, and when it is optional only if its value is truthy or
differs from the type's declared default; a field that holds a secret is written even though it is
optional. Each field named in the type's secret map is replaced by the marker
`{"lc": 1, "type": "secret", "id": [<secret id>]}`, whose text never contains the secret value. A
type that does not opt in, and any value that is neither such an object nor JSON itself, is written
as `{"lc": 1, "type": "not_implemented", "id": <identifier>, "repr": <text or null>}`, which is
never an error. A plain dictionary that looks like the object format — one that carries an `lc` key
or whose only key is `__lc_escaped__` — is wrapped as `{"__lc_escaped__": <the dictionary>}`, so it
survives a round trip as plain data and is never built into an object on read.

### Writing a value

`LangChain.Core.Load.Dump` carries the `Dumpable` class, with instances for the JSON `Value`, for
lists and maps, and for the primitives that make up a payload. `dumpd` writes a `Dumpable` to a
`Value` and `dumps` writes it to text; the text form takes a `DumpsOptions` that turns on
two-space or four-space pretty printing. `dumps` accepts no caller-supplied default encoder, so a
value that is neither JSON nor serializable always takes the `not_implemented` form and is never
replaced by a caller's fallback.

### Declaring a serializable type

A Haskell type takes part by implementing the `LCSerializable` declaration of
`LangChain.Core.Load.Serializable`. The declaration gives the identifier, the secret map, the extra
attributes that are added to the constructor arguments after the fields, the constructor arguments
the value writes, and a decoder that rebuilds the value from those arguments. `lcNamespace` supplies
the namespace every identifier of the type shares, and `toSerialized` returns the JSON object the
wire format expects. A type that implements only `lcId` writes the `not_implemented` form, so an
opt-out is the default and opting in is explicit.

A caller builds the identifiers a read may construct as a `Registry` from
`LangChain.Core.Load.Load`, either from the types it permits with `registryFromTypes`, or with
the ready-made `messagesRegistry` for the modern message types or `coreRegistry` for the ported core
types; an empty registry refuses every object.

### Reading with an allowlist

`LangChain.Core.Load.Load` reads a JSON document back with `loads`, and reads it at a specific type
with `loadAs`. The reader walks a constructor, a secret marker, a not-implemented object, a plain
dictionary, a list or a scalar, and builds an object only when its identifier is in the allowed
`Registry`. An identifier that is not declared is refused with a `LoadError` that names it, and the
reader never imports a name, resolves a path or returns the raw payload; the first segment of the
identifier must be a namespace in the allowed set, so a root identifier such as `["langchain"]` is
never built. Before construction the reader translates an old identifier to the current one with the
mapping table of `LangChain.Core.Load.Mapping`, and calls the caller's validator with the identifier
and the constructor arguments first, so a validator can refuse a payload before anything is built.

A read is a `LoadError` on any refusal. `LCIdentifierNotAllowed` names a refused identifier,
`LCTooDeep` reports a value nested more than `200` levels deep, `LCNotSerializable` reports a
not-implemented object the caller did not ask to ignore, and `LCJsonError` reports a document that is
not valid JSON. A caller tunes the read through a `LoadPolicy`: `withSecrets` supplies the map a
secret marker is resolved against, `withMaxDepth` changes the depth limit,
`withIgnoreUnserializableFields` turns a not-implemented object into `null`, and `withValidator`
supplies the check that runs before construction. `defaultPolicy` refuses a `template_format` of
`"jinja2"` and allows `"f-string"`; the `messagesPolicy` and `corePolicy` pair a ready-made registry
with those defaults.

### Secrets

A secret marker is resolved by looking its secret id up in the map `withSecrets` supplies; an id
that is absent becomes `null`. The reader reads a secret value from no payload, from no environment
and from no other source, so a marker with an id the caller did not pass is always `null`.

### Old identifiers and caller mappings

The mapping table of `LangChain.Core.Load.Mapping` translates the identifiers a caller might still
write — the messages, generations, agent actions and runnables this library ports — to the ones the
current instances declare: `serializableMapping`, `ogSerializableMapping`, `oldCoreNamespacesMapping`
and `jsSerializableMapping`, kept to the rows of the ported types. `resolveId` performs the
translation and `legacyIdsFor` inverts it, and `withMapping` adds a caller's own translation. An
entry is present only when the type is ported, so an identifier whose current type is not ported is
refused even with the most permissive registry.

## Caches

The cache layer stores serialized values under a namespace and a key, in process memory or in a
SQLite file. It lives in three modules:

- `LangGraph.Cache.Base`: the namespace, full key, error and `Cache` contract.
- `LangGraph.Cache.Memory`: the in-memory cache.
- `LangGraph.Cache.Sqlite`: the SQLite cache.

### The cache contract

A `Namespace` is a list of text segments, and a `FullKey` pairs a `Namespace` with a text key. A
`Cache v` holds `cacheGet`, `cacheSet` and `cacheClear`, each returning an `Either CacheError`.

`cacheSet` takes an optional time to live in seconds; a write with no time to live never expires,
and a time to live of `n` seconds expires the entry `n` seconds after the write. `cacheGet` takes a
list of full keys and returns a map keyed by the full key that holds only the entries that exist and
have not expired; an empty list returns an empty map, and an expired entry is removed from the store
when the read finds it. `cacheClear` with no namespace removes every entry, and with a list of
namespaces removes only those namespaces.

A stored value is written through the configured serializer and read back through the same
serializer. A stored payload the serializer cannot decode is a `CacheDecodeError` that names the full
key and the serializer error; it is never silently dropped as if the key were absent.

### The in-memory cache

`newInMemoryCache` keeps its entries in process memory and is safe to use from several threads. Two
namespaces with the same key hold different values, and clearing one namespace leaves the other
untouched. Each value is written through the serializer at write time, so changing the caller's value
afterwards does not change the stored entry. A serializer that blocks the stored type makes the read
fail with its `BlockedType` error rather than return a value.

### The SQLite cache

`openSqliteCache` opens a cache in a file at a caller-supplied path, and `sqliteClose` closes it. It
creates the `cache` table when it opens a new file and stores each entry with its namespace, key,
expiry, encoding and serialized value. Closing the cache and opening a new one at the same path
returns the entries written before. The namespace is stored as a JSON array, so a segment that
contains a comma keeps its place. The get, set and clear operations have the same semantics as the
in-memory cache, including deleting an expired row during the read that finds it. A SQLite failure is
a `CacheBackendError`, and a stored value that does not decode is a `CacheDecodeError`; no exception
escapes the interface.

## Long-term store

The store keeps JSON objects by namespace and key, separately from the checkpoint layer, and lives in
six modules:

- `LangGraph.Store.Base`: the item and search result, the namespace rules, the operation types, the
  `Store` record and its get, search, put, delete and listing wrappers.
- `LangGraph.Store.Base.Embed`: the embedding function, cosine similarity and the index paths that
  turn a value into texts.
- `LangGraph.Store.Filter`: the filter language.
- `LangGraph.Store.Memory`: the in-memory store.
- `LangGraph.Store.Sqlite`: the SQLite store, its set-up, its TTL sweep and its background sweeper.
- `LangGraph.Store.Sqlite.Schema`: the migrations, the namespace predicates and the SQL form of a
  filter.

### Items and namespaces

An `Item` has a namespace path, a key unique inside that namespace, a value that is a JSON object, a
creation time and an update time. A read returns the same namespace, key and value that were written.
A `SearchItem` carries the same five fields plus an optional score; the score is absent from a result
produced without a query.

A namespace is a list of labels. Every operation rejects a label that is empty, contains a period or
contains a NUL. A put also rejects an empty namespace and a namespace whose first label is
`langgraph`; a get, a search, a delete and a listing accept it in any position, and a search or a
listing accepts the empty prefix. A listing pattern accepts `*` as a wildcard that matches
exactly one label. `validateLabels`, `validatePutTarget` and `validateOp` enforce these rules and
report a `StoreError`. A batch validates the namespace of every operation before it executes any of
them, so a batch that holds one invalid operation changes nothing.

### Reading and writing

A get returns the item stored at a namespace and key, or nothing when no item is stored there. A key
is visible only inside its own namespace. A put inserts or replaces the item at a namespace and key,
so a second put at the same place replaces the value; a delete removes the item and every vector
stored for it.

The store interface accepts a list of get, search, list-namespaces and put operations and returns one
result per operation at the same position: a get gives an item or nothing, a search and a listing
give a list, and a put gives nothing. When two puts of one batch address the same namespace and key,
the last one wins. `storeGet`, `storeSearch`, `storePut`, `storeDelete` and `storeListNamespaces`
wrap the operations; `storeSupportsTTL` and `storeTTLConfig` report the time-to-live behaviour.

### Searching

A search returns the items whose namespace starts with the given prefix, comparing whole labels, so
the prefix `("a",)` matches `("a",)` and `("a", "b")` but not `("ab",)`. The empty prefix matches every
namespace. The search keeps only the items that match its filter, skips the first `offset` items and
holds at most `limit` items; the default limit is `10` and the default offset is `0`. The order is
stable, so concatenating pages of one size reproduces the full listing. With an index configuration
and a query the search ranks by score (see below); without a query the result has no score.

A filter maps a key to a value or to a map of operators, and an item matches when all its entries
match. A plain value compares equal to the item's value under that key, a nested map compares field
by field, and an array compares element by element with the same length. The operators are `$eq`,
`$ne`, `$gt`, `$gte`, `$lt` and `$lte`; the ordering operators compare numbers as floating-point
numbers, and an unknown operator fails with the filter error. `filterFromValue` builds a filter,
`matchesFilter` tests one, and `filterToSql` translates it for the SQLite store.

### Listing namespaces

A namespace listing returns the namespaces that hold at least one item, filtered by a prefix that
matches from the start and a suffix that matches from the end, both compared on whole labels, where
`*` matches exactly one label. `max_depth` truncates every result to that many labels and removes the
duplicates; without it the full paths are kept. The result is sorted, then the first `offset` items
are removed and at most `limit` are kept; the default limit is `100` and the default offset is `0`. An
empty store gives an empty list.

### Time to live

A store that supports time to live accepts a TTL in minutes on a put, either for one item or as a
default in its `TTLConfig`; an item without a TTL never expires. A store that does not support TTL
refuses an explicit TTL and leaves the item unchanged. On a read or a search that refreshes, the
expiry of a returned item that has a TTL moves to the current time plus its TTL in minutes;
refreshing is off unless the TTL configuration asks for it.

### Index, text paths and ranking

A store may be created with an `IndexConfig` carrying the number of dimensions of its vectors, an
embedding function that turns a list of texts into a list of vectors, and the field paths to index.
Without an index configuration semantic search is off, a query behaves like a search without a
query, and the `index` argument of a put is ignored. The default field is `$`, the whole value. The
embedding function is given one text per vector it returns, and the store fails when the number of
returned vectors differs from the number of texts.

An index path is split on periods and supports the array forms `[0]`, `[-1]` and `[*]`, the wildcard
`*` and the multi-field form `{field1,field2}`. It returns one text per match: a string, number or
boolean as its text form, a list or an object as compact JSON with its keys sorted, and nothing for a
null, a missing field or an invalid index. An empty path or `$` returns the whole value as one JSON
text. `tokenizePath` splits a path, `getTextAtPath` returns its texts, `ensureEmbeddings` checks the
vector count and `cosineSimilarity` scores two vectors.

With an index configuration and a query, a search embeds the query, compares it to the vectors of the
candidate items by cosine similarity, keeps the best score of each item, sorts the items by
descending score, applies the offset and the limit, and sets the score on each result. A put with the
index disabled stores no vector for the item, and a put that updates an indexed value replaces its
vectors. An empty query behaves like a search without a query.

### The in-memory store

`newMemoryStore` builds a `MemoryStore` that keeps its items and vectors in memory, keyed by namespace
and key, and loses them when the process exits. It answers get, put, delete, search and list
namespaces exactly like the interface, and it refuses time to live because it does not support it. In
a search with a query, an item without a vector fills the remaining room after the scored items and
carries no score. A new store is empty.

### The SQLite store

`sqliteSetup` creates the `store` table with the columns `prefix`, `key`, `value`, `created_at`,
`updated_at`, `expires_at` and `ttl_minutes`, a primary key on `prefix` and `key`, an index on
`prefix` and an index on `expires_at` where it is not null, and records the applied migrations in
`store_migrations`. With an index configuration it also creates `store_vectors` with `prefix`, `key`,
`field_name`, `embedding`, `created_at` and `updated_at`, a primary key on the first three, a cascade
delete from `store`, and records the applied vector migrations in `vector_migrations`. The set-up
runs before the first operation and does nothing on a second call.

The SQLite store scopes a search and a listing by whole namespace labels: the prefix `("foo",)`
matches `("foo",)` and `("foo", "child")` but not `("foobar",)`, `("foobar", "baz")` or `("foo2",)`.
Matching is case sensitive, and a label that contains a `LIKE` or `GLOB` metacharacter is matched
literally, so `("user_1",)` does not match `("userX1",)`. A listing suffix matches whole trailing
labels, so the suffix `("alice",)` does not match `("uid", "users", "malice")`, and `*` matches
exactly one label. An empty prefix matches every namespace.

The store writes an expiry time and the TTL in minutes for each item that has a TTL. `sqliteSweepTTL`
deletes the items whose expiry is in the past and returns how many it deleted. `startTTLSweeper`
starts a background sweeper that deletes expired items at an interval, `5` minutes by default, and
keeps running until `stopTTLSweeper` stops it; a store without a TTL configuration has no sweeper. A
read or a search with refresh enabled moves the expiry of the returned items that have a TTL to the
current time plus their TTL.

With an index configuration and a query, the SQLite store embeds the query, compares it to the
stored vectors by cosine similarity, keeps the best score of each item, sorts by descending score,
then applies the filter, the offset and the limit and sets the score on each result. It stores one
vector of 32-bit floats per indexed text, stores no vector for an item put with the index disabled,
and deletes the vectors of an item when the item is deleted. Only items that have at least one vector
appear in a search with a query.

## Types and run configuration

The core types and the run configuration of the graph engine live in five modules:

- `LangGraph.Types`: the core value types of a run, the stream modes, `Command`, `Send`, the state
  snapshot and the superstep tasks.
- `LangGraph.Types.Config`: the run configuration, with its merge, ensure and patch semantics, and
  its recursion limit, store and stream-writer access.
- `LangGraph.Retry`: the retry policy and the classification of a failure as retryable or not.
- `LangGraph.Cache.Key`: the cache policy and the key under which a node's output is cached.
- `LangGraph.Interrupt`: the interrupt that pauses a run and the value used to resume it.

### Stream modes

The mode of a stream selects which events reach the caller while the run executes. `values` emits
the state after each step, including interrupts; `updates` emits the node or task names and the
updates they return after each step; `checkpoints` emits an event when a checkpoint is created;
`tasks` emits events when tasks start and finish, with their results and errors; `debug` emits the
`checkpoints` and `tasks` events for debugging; `messages` emits LLM messages token-by-token with
metadata; `custom` emits custom data written with `StreamWriter` from inside nodes or tasks; and
`tools` emits events when tool calls start, stream partial output, finish or fail.

### Commands and sends

A `Command` redirects the run to a specific node: it carries the name of the node to run and the
value to pass to it, so a node's output can be aimed at the next node instead of following the graph's
normal edges. A `Send` is the same idea at the checkpoint layer: it pairs a node name with an
argument, and is the value stored in the `__pregel_tasks` channel so the runtime knows which nodes
to call in the next superstep. The node name and the argument of a `Command` match those of the
`Send` it is serialized to.

### Interrupts

An interrupt pauses a run at a node and hands a value to the caller, so a human or another system can
react. The interrupt value is written to the `__interrupt__` channel, and to resume the caller
provides a value, which is written to the `__resume__` channel; the run then continues from the
paused node with the value made available to it.

### Retry

A retry policy decides how often a node may be retried after it fails, and the failure classification
decides whether a given failure is retryable at all. The policy carries the maximum number of attempts
and the delay between attempts. When a node fails, the runtime classifies the failure; only a
retryable failure is retried, up to the maximum number of attempts, and a non-retryable failure or an
exhausted retry count stops the run.

### Cache policy and keys

A cache policy decides whether a node's output is cached and for how long. The cache key is derived
from the node's input only: the input is frozen into its canonical form and CBOR-encoded. The node
name is the namespace of the cache entry, so the same input under different nodes addresses
different entries, and the full key pairs the namespace with the cache key.

### Run configuration

The run configuration describes how a run is executed and is combined with the defaults by three
semantics: `merge` overlays the caller's values on the defaults so a missing key falls back to its
default, `ensure` fills a missing key with a default without overwriting a key that is present, and
`patch` applies a partial update that replaces only the keys it names. The configuration carries
tags, metadata and configurable values, the recursion limit (by default 10007, read from
`LANGGRAPH_DEFAULT_RECURSION_LIMIT`), the run name and identifier, the maximum concurrency, a
durability setting that controls when writes are persisted, the store, and the stream writer.

### State snapshot and tasks

The state snapshot is the graph's state at a point in the run, and the superstep tasks are the tasks
scheduled for the next step. The tasks are stored in the `__pregel_tasks` channel, and a snapshot
with its tasks describes where the run is and what it will do next, so a run can be resumed, replayed
or forked from a checkpoint that stores both.

## Nodes, branches and the functional API

A node is a function from its input and the run configuration to an `IO` result, not a framework
`Runnable` object. The layer is a port of `langgraph/pregel/_read.py`, `_write.py` and `_call.py`,
`langgraph/graph/_branch.py`, `langgraph/func/__init__.py` and `langgraph/_internal/_timeout.py`. It
lives in eight modules:

- `LangGraph.Pregel.Node`: `NodeBody`, `NodeResult`, `NodeChannels` and the `Node` record.
- `LangGraph.Pregel.Read`: `ChannelRead` and `readChannel`.
- `LangGraph.Pregel.Write`: the writer entries, `assembleWrites` and `doWrite`.
- `LangGraph.Pregel.Call`: the task, its future and the injected `Call`.
- `LangGraph.Pregel.Timeout`: `TimeoutValue` and `coerceTimeoutPolicy`.
- `LangGraph.Graph.Branch`: the conditional edge, its path map and `runBranch`.
- `LangGraph.Func`: `newEntrypoint` and the entrypoint's `Final` result.
- `LangGraph.Pregel`: the umbrella that re-exports the five `LangGraph.Pregel.*` modules above;
  `LangGraph.Graph.Branch` and `LangGraph.Func` are imported on their own.

### Nodes

A `Node` declares the channels it reads, the channels that trigger it, an optional input mapper, its
writers, its retry policies, its cache policy, its timeout policy, its tags and metadata, an optional
error-handler node and the subgraphs it calls directly. A node that reads one channel receives that
channel's value; a node that reads several receives a map from channel name to value, and the mapper
sees that assembled input before the body runs. The body receives the run configuration as an
argument; no ambient process-wide context is read.

A node runs in the next step when a channel in its trigger list is written. A channel that is read
but not listed as a trigger is available to the node without scheduling it, and a node whose trigger
channels are all empty does not run.

A body returns a state update, a `Command`, or a list that mixes both. A list is applied in order,
each element contributing its writes, and is never written as one opaque value; a command applies its
update and routes to its goto target in the same step.

### Reading and writing channels

`readChannel` reads one channel or a list of channels from the current state. One channel gives its
value and a list gives a map from channel name to value. It takes an optional mapper and a fresh flag
that reads the values written in the current step instead of the previous checkpoint. With no read
function configured it fails with an error that says the graph has no read function, and never
returns an empty value.

A writer entry names a target channel and carries either a fixed value or the node's result, with an
optional mapper. A mapper that returns the skip marker, and a `None` value when the entry asks to skip
`None`, write nothing. A spread entry expands the node's result into several channel writes. Writing
never changes the node's result, so a node without a writer leaves the graph unchanged.

A `Send` is written to the reserved `__pregel_tasks` channel, so the loop schedules its target once
per send; two sends to the same node in one step run it twice. A direct write to the reserved
channel is an invalid-update error that names it, and so is a `Send` whose target is `END`.

### Conditional edges

A conditional edge is a routing function that reads the state, as the source node left it, and
returns one destination or a list of destinations. A path map given as a map translates each returned
key to a node name; a path map given as a list maps each name to itself; with no path map the
returned value is the node name. A returned `Send` passes through unchanged and a list routes to every
destination.

A key that is absent from a given path map is an error that names the key, and nothing is scheduled.
A returned `None` or `START` is an error that says the branch did not return a valid destination, and
a `Send` to `END` is an invalid-update error.

### Tasks and entrypoints

A task is described from a function with an optional name, retry policies, cache policy and timeout
policy. Calling it from an entrypoint or a node returns a future at once, and resolving the future
returns the result; a task may call another task. Without a name the function's name is used, and a
supplied name is the one reported in the stream. A call outside an entrypoint or a graph fails with a
`CallError` rather than run the function unrecorded.

Each task result is saved under the task's identity, so a run resumed from a checkpoint reuses the
saved result and does not call the body again, including a falsy result such as `False`, `0` or the
empty list. A task with a cache policy also stores its result in the graph cache under its namespace
and input key, and `clearCache` on that namespace makes the next call run the task again without
touching the saved checkpoint writes.

`newEntrypoint` turns a one-argument function into a graph. The function receives its input and may
receive the previous return value of the same thread, the run configuration and the runtime. Its
return value is saved as the graph's state and returned to the caller. Without a checkpointer the
previous value is absent on every invocation. `checkedEntrypoint` refuses a generator function and a
function with no parameter, from the shape the caller declares; `newEntrypoint` skips that check. `Final` returns one value to the caller and saves another for the next invocation, so
`previous` receives the saved value, not the returned one.

### Node timeout

`coerceTimeoutPolicy` normalizes a timeout given as a number of seconds, a time span or an existing
policy: absent stays absent, a scalar becomes the run timeout, an existing policy is returned
unchanged once it is checked, and a run or idle timeout of zero or less is an `InvalidUpdateError`
(`run_timeout must be greater than 0` or `idle_timeout must be greater than 0`). The timeout applies
to each attempt of a node, a task or an entrypoint; an expired attempt fails with a `NodeTimeoutError`
that carries the node name, the timeout that expired and its kind (run or idle), which a retry policy
can accept. Until the loop sends progress signals, the idle timeout bounds an attempt like the run
timeout.

## Task execution, managed values and validation

The task-execution layer runs the tasks of one step of the graph, keeps the per-task counters, offers
the values that depend on the step, and refuses a malformed graph before a run. It follows
`langgraph/pregel/_runner.py`, `_executor.py`, `_validate.py`, `langgraph/_internal/_future.py`,
`_scratchpad.py` and `langgraph/managed/`. It lives in seven modules, imported on their own:

- `LangGraph.Pregel.Runner`: the executable task, the tick options and the runner.
- `LangGraph.Pregel.Executor`: the scoped background executor.
- `LangGraph.Concurrency`: the handle of a running action, waiting, cancelling and chaining.
- `LangGraph.Scratchpad`: the per-task counters and resume values.
- `LangGraph.Managed.Base`: the managed value specification and its registry.
- `LangGraph.Managed.IsLastStep`: `IsLastStep` and `RemainingSteps`.
- `LangGraph.Pregel.Validate`: the checks of a graph before a run.

The concurrency is structured concurrency over `async`; no second future type is exposed, and the
Python `asyncio`, `concurrent.futures` and `contextvars` machinery is not ported.

### Running the tasks of a step

The runner starts every task of a step at the same time and hands control back to the caller as each
task finishes, so the order in which the tasks finish does not have to be the order in which they
started. A step ends only after every task has finished or has been cancelled. Two nodes that sleep
for 1 and 2 seconds in the same step take less than 3 seconds, not the 3 their sleeps add up to.

Each task runs under its own retry policy, independently of its siblings, through the `runWithRetry`
of `LangGraph.Retry`. Before a retry the attempt discards the writes of the failed attempt and resets
the interrupt counter, and only the writes of the successful attempt are committed. A node that
retries twice does not make its sibling run again.

The runner accepts a timeout for the whole step. When it expires the runner cancels the tasks still
running, waits for them and raises a timeout failure, an `IOException` of type `TimeExpired` with the
message `Timed out` (the Python `TimeoutError`); the writes of the tasks that finished before the
deadline are kept. When tasks of the step interrupted before the deadline, their interrupt is raised
instead, as in Python.

`tick` is exception-safe: if the thread running it is cancelled, an outer timeout fires, or the write
function or the yield callback throws, every task the tick started is cancelled and awaited before the
exception propagates, so cancelling a run does not wait for the nodes of the step to return.

### Committing writes

A task's writes go to the checkpoint write function when that task finishes, whether it succeeded or
failed. A task that produced only control writes records a no-writes marker, a cancelled or failed task
records an error write after the writes it already had, and each record is kept under the task's own
identifier. A task cancelled because a sibling failed or the step timed out is recorded too. A task that succeeded
before a sibling failed keeps its writes: after two nodes where one writes `2` and the other raises, the
pending writes of the checkpoint hold the write `("value", 2)` and the error write, each under its own
task.

### Failures and interrupts

The first failure stops the other tasks. A failure that is neither an interrupt nor another bubble-up
signal makes the runner cancel the tasks still running, wait for their cancellation and re-raise that
first failure. A failure that a node error handler has taken over does not stop the other tasks: the
runner records the failed node on `__error_source_node__`, starts the handler task built by
`runnerScheduleErrorHandler` in the same step, and does not re-raise the failure. A failure of the
handler node itself is not taken over.

An interrupt is not a failure. It never cancels the siblings of its task. When several tasks of a step
interrupt, the runner waits for the others to finish, collects all the interrupts into one interrupt and
persists each interrupt value together with the resume writes of its task. Two parallel tasks that
interrupt with `"a"` and `"b"` pause the step with both interrupts; the caller answers them one after
the other, and a node after the step runs only when both answers have been applied.

### The background executor

`withBackgroundExecutor` opens a scope in which actions are submitted with `SubmitFlags`. When the scope
exits it cancels every task flagged for cancellation on exit, waits for every submitted task and
re-raises the first failure of a task flagged for re-raising. A cancelled task is not a failure, and a
task that raises an interrupt or another bubble-up signal is never re-raised on exit. When the body of
the scope already fails, the executor still cancels and waits, but the body's failure wins and no second
failure is raised. When the scope is ended by an asynchronous exception, or one arrives while it waits on
exit, every submitted task is cancelled, flagged or not. An optional concurrency limit bounds how many
actions run at once.

### Handles and chaining

An `AsyncHandle` stands for a running action and can be waited on or cancelled. `chainAsync` links a
source to a destination: the destination receives the source's result or its failure, and cancelling a
destination that is still pending cancels the source. `waitAny` returns the first handle to finish, and a
wait reports a cancellation as its own case rather than as an ordinary failure.

### The scratchpad

Each task has a `PregelScratchpad` with the current step, the stop step, a call counter, an interrupt
counter, a subgraph counter, the resume values and a null-resume reader. The call counter and the
interrupt counter start at `0` and grow by `1` per call and per interrupt, so a task that makes three
calls and two interrupts reads `0`, `1`, `2` and `0`, `1`. The null-resume reader returns the next
unconsumed resume value, or the default it is given when none is left. (Matching a resume value to an
interrupt identifier before the positional value is done by `interrupt` in `LangGraph.Interrupt`, not by
the scratchpad.) `newTaskScratchpad` gives a child task its own
counters and an empty resume list, while its null-resume read goes through the parent, so a nested task
can consume a single-value resume.

A node that calls `interrupt("First interrupt")` and then `interrupt("Second interrupt")` resumes in call
order: the caller answers with `Command(resume="step1")` and then `Command(resume="step2")`, the first
two runs pause on the first and the second interrupt, and the third returns
`{"steps": ["step1", "step2"]}`.

### Managed values

A managed value is a specification with a `get` function from the scratchpad to a value. A state field
declared with such a specification is registered in the managed mapping, not as a channel, and a node
may read it although it is no channel. (The declaration of a state field, plain, optional or required,
belongs to the state graph builder.) The library provides two:

- `IsLastStep` is true exactly when the current step equals the stop step minus one.
- `RemainingSteps` is the stop step minus the current step.

With stop `5`, `IsLastStep` is true at step `4` and false at step `3`, and `RemainingSteps` is `3` at
step `2` and `1` at step `4`.

### Validating a graph

`validateGraph` checks a graph before a run and reports a `ValidationError`. It refuses a channel, a
managed value or a node whose name is reserved, with the messages `Channel name '<name>' is reserved`,
`Managed name '<name>' is reserved` and `Node name '<name>' is reserved`; the reserved names are the
Python `RESERVED` set plus `__start__`. It refuses a node that reads a channel that does not exist, with
`Node <name> reads channel '<chan>' not in known channels: '<sorted>'`, and a trigger that names a
channel that does not exist, with `Subscribed channel '<chan>' not in known channels: '<sorted>'`; the
known channels are sorted and truncated to 100 characters. The checks run in the Python order: reserved
channel and managed names, then node by node its name and its reads, then the triggers, the input, the
output and stream channels and the interrupt nodes. It refuses an input channel that no node subscribes to (`Input channel
<name> is not subscribed to by any node`) and an output or stream channel that does not exist. A node
name in `interrupt_before` or `interrupt_after` must be a node, unless it is the wildcard `*`; an unknown
one is refused with `Node <name> not in nodes`.

`validateKeys` checks a set of keys against the channels: a key that does not name a channel is refused
with `Key <key> not in channels`, and an absent key list is accepted.

## The superstep loop and the state operations

The loop plans the tasks of each step, runs them, applies their writes to the channels, saves a
checkpoint and repeats until no task remains. Around it, a compiled graph runs, streams, reports its
state, lists its history and takes updates. The layer follows `langgraph/pregel/_algo.py`, `_loop.py`,
`_io.py`, `_task_status.py`, `debug.py`, `main.py` and `langgraph/_internal/_replay.py`. It lives in
nine modules, imported on their own:

- `LangGraph.Pregel.Constants`: the reserved names, the push and pull markers, the namespace
  separators and the null task identifier.
- `LangGraph.Pregel.IO`: the mapping of an input to writes and of the writes of a step to chunks.
- `LangGraph.Pregel.Algo`: the task planner, the task identifiers and the application of writes.
- `LangGraph.Pregel.TaskStatus`: the status of the tasks of a checkpoint, read from its pending writes.
- `LangGraph.Pregel.Debug`: the `task`, `task_result` and `checkpoint` events.
- `LangGraph.Pregel.Replay`: the replay and fork state.
- `LangGraph.Pregel.Start`: how a run starts (empty, fresh, resume or replay).
- `LangGraph.Pregel.Loop`: the loop handle, its start, its tick and its durability modes.
- `LangGraph.Pregel.Graph`: the compiled graph and its public operations.

### Names and constants

`START` is `__start__`, `END` is `__end__`, the hidden tag is `langsmith:hidden` and the null task
identifier is `00000000-0000-0000-0000-000000000000`. A write to a reserved name or to the task channel
`__pregel_tasks` is never applied as a channel write.

### Tasks of a step

A step holds two kinds of task. Each pending `Send` of the task channel becomes a push task. Each node
with a subscribed channel whose version is greater than the version the node last saw in `versions_seen`
becomes a pull task. A node whose trigger channels are all available but whose versions did not change
is not scheduled, and a graph in which no channel has a version yet holds no pull task. The plan may
be narrowed by the channels updated in the previous step and the channel-to-nodes trigger map; the
narrowed plan gives the same tasks as the full scan. Two nodes in a chain, `one` reading `input` and
writing `inbox` and `two` reading `inbox` and writing `output`, run one per step, so the input `2`
gives `3` and then `4`.

A task identifier is a UUID-shaped text computed from the checkpoint identifier, the task's checkpoint
namespace, the step, the node name and the trigger names or the index of the `Send`. The same graph
position planned twice against the same checkpoint gets the same identifier, so the pending writes of a
failed run go back to the same task on the resume; a different step or node gets a different one. The
namespace of a task is the parent namespace, the node name and the identifier.

### Applying the writes

All the writes of a step are applied in one transition. The engine records the version of every channel
a task read in that task's `versions_seen`, consumes the non-reserved channels the tasks triggered on,
groups the writes per channel and updates each channel once with all its writes, gives every available
channel that was not written the empty update, and, when no updated channel triggers a node any more,
finishes every channel. A write to a channel the graph does not declare is ignored with a warning. An
update that changes a channel moves it to the next version the saver returns. A channel counts as updated
only when its update changed it and it is available afterwards, so a channel that stays unavailable, or
that the update left unchanged, does not count, and the channels are finished as soon as no changed
channel triggers a node. Two tasks that write `2` and `3` to an additive channel holding
`1` leave it at `6` in one version transition.

### Input and output

With one input channel the whole input is written to it. With several, the input is a map; a key that
names no input channel is skipped with a warning, and an input that is not a map is refused. A `Command`
input becomes a task-channel write or a `branch:to:<node>` write for its `goto`, a resume write, and the
writes of its `update`, all under the null task identifier; a `Command` addressed to the parent graph is
refused at the root. The loop stores all of them as pending writes of the null task and applies the
null-task writes before the first step, so the `update` of a resume reaches the state and a `goto` starts
its node. A `Send` becomes a push task of the next step; the pending `Send` packets are saved with the
checkpoint, under the task channel name, so a paused run keeps them.

A `values` chunk is produced only when an output channel changed, and holds the output channels. An
`updates` chunk groups the writes of each task under the task name: a `return` write is the value, a task
with only control writes reads `null`, and repeated writes to one channel are a list of
`{"channel": value}` entries. A hidden task, a task whose first write is an error and a task whose first
write is an interrupt are left out, and a task served from the cache adds
`{"__metadata__": {"cached": true}}`. Streaming the chain above with `updates` yields
`{"one": {"inbox": 3}}` and then `{"two": {"output": 4}}`.

### Starting, ticking and stopping

The loop loads the latest checkpoint of the thread, or the one a checkpoint identifier addresses, or
starts from an empty one. It is a resume when a checkpoint exists and the input is absent, is a
`Command` or repeats the previous run identifier; otherwise the input is applied and an input checkpoint
is saved. A resume marks every current channel version as seen by `__interrupt__`, so a paused node is
not triggered again by a version it already read. A second invocation on the same thread continues its
state: with an additive `total`, the inputs `2` and `3` give `2` and `5`, and `total` ends at `7`, while a
new thread given `5` ends at `5`.

One tick plans the tasks, stops at a before-breakpoint, emits the task events, runs the tasks without
writes, applies the writes, clears the pending writes, saves a checkpoint with source `loop` and checks
the after-breakpoints. The run stops when a step holds no task. The stop step is the first step plus the
recursion limit plus one, and the recursion error is raised after the last saved checkpoint has been
streamed; a limit below `1` is refused before the run starts. A chain of 100 nodes needs the limit `100`
and returns `102` for the input `2`.

The durability mode decides when the checkpoint is saved. `sync` waits for the save before the next step,
`async` lets it run beside the next step, and `exit` saves only when the run exits and keeps the writes in
memory until then; when the run exits, whether it ended, paused or failed, it saves that checkpoint and the
pending writes kept in memory against it. A three-node chain compiled with `interrupt_after="*"` keeps 3
checkpoints after one invocation with `sync` or `async` and 1 with `exit`, then 4 and 2, then 5 and 3; the
node that starts the chain carries the hidden tag, so `*` skips it.

The tasks of a step run together through the runner, each under the retry policies of its node, and a
node with a cache policy is served from the cache of the run options when it holds the entry. A task is
committed as it finishes, so a failing task does not keep its siblings from being recorded.

### Failures and resumes

When a task fails, the writes of the tasks that finished stay in the pending writes of the checkpoint
beside the error write of the failed task, and no new loop checkpoint is saved. On the next invocation of
the thread the engine hands the writes back to the finished tasks, reruns only the unfinished ones and
applies the old and the new writes. After two tasks where one writes `{"value": 2}` and the other raises,
the first is called once and the resumed run returns `value = 6`.

### Interrupts

A breakpoint list names the nodes to pause before or after, and `*` means every task without the hidden
tag. A before-breakpoint pauses after the step is planned and before any task runs; an after-breakpoint
pauses after the checkpoint of the step is saved. A breakpoint fires only when a channel version advanced
since the last `__interrupt__` version seen. A paused run is resumed with `Command(resume=...)`.

A node that calls the interrupt action records the interrupt on its task, persists it as an `__interrupt__`
write and in the resume slot of its scratchpad, and pauses the run. A resume value is read from the
`__resume__` writes of the task, first by slot and then by interrupt identifier, so a node that interrupts
in a loop gets one answer per call and pauses again at the next question. When several interrupts wait
for an answer, a resume without an interrupt identifier is refused with an error that asks for it, and a
resume given as a map from identifier to value answers the interrupts it names; the tasks of a step that
interrupt together give all their interrupts in one graph interrupt. A resume value that is a JSON
object is an answer unless all its keys are identifiers of waiting interrupts. A resume value is never
`null`.

### Invoke and stream

`invoke` runs a graph to the end and returns the values of the output channels for the mode `values`, or
the list of chunks for any other mode, with the interrupts when the run paused. `stream` returns the
chunks of one or several modes in the order the events happen, once the run has ended; `streamTo` hands
each chunk to a sink as the run advances. Invoking the chain with `2` returns `4`.

### State, history and updates

`getState` reports the state of a thread. Without a checkpoint identifier the snapshot is live: its values
include the output of the tasks that finished, `next` names only the tasks left to run and `interrupts`
lists only the questions still waiting. With a checkpoint identifier the snapshot describes the step as it
was: the values at its start, every task of the step and every interrupt it raised. A task's result is its
`return` write or its writes to the output channels, a repeated write to one channel is
`{"$writes": [...]}`, a task without an output write reads as unfinished, and its recorded error is the
task error. In the failed-step graph the live snapshot has `values = {"value": 3}` and `next = ("two",)`,
and the snapshot at its checkpoint has `values = {"value": 1}` and `next = ("one", "two")`.

`getStateHistory` lists the checkpoints of a thread newest first, each as a snapshot with its own
configuration, parent configuration and metadata. It accepts a metadata filter, a `before` configuration
and a limit, and reads every tuple before it returns.

`updateState` writes values as if a node had written them. `as_node` names the node; when it is omitted
the engine infers the last node that advanced the state and refuses the update as ambiguous when two did.
`bulkUpdateState` requires `as_node` on every update of a superstep, and an unknown node is refused. The
update runs the writers of the node, applies their writes and saves an `update` checkpoint whose parent is
the checkpoint the caller addressed, so invoking the returned configuration continues from the new branch.

### Subgraphs, replay and forks

A task whose node is a compiled graph runs it as a nested loop. Its checkpoint namespace is the parent
namespace, the node name and the task identifier joined by `|` and `:`, and each call of the same subgraph
task gets a distinct level. The task state of a snapshot carries the subgraph configuration or, with
`subgraphs=True`, the subgraph's own snapshot, and a streamed chunk carries the namespace of its graph:
empty for the parent and the node path for a child.

A run addressed at a checkpoint identifier re-executes the tasks after that checkpoint and leaves the tasks
whose writes are already saved on it. It drops the cached resume writes of that checkpoint, so an
interrupt fires again, and saves a `fork` checkpoint before the replay writes anything, so the original
branch keeps its checkpoints. A subgraph loads the checkpoint it had before the replayed point on the first
visit of its namespace and its latest checkpoint on the next ones. Two updates made from the same
checkpoint start two branches that do not mix.

### Debug events

A run streamed in `debug` mode produces three events. A `task` event carries the identifier, the node name,
the input, the trigger names and the user metadata of the task with the framework keys removed; a hidden
task produces none. A `task_result` event carries the identifier, the name, the error, the result writes of
the output channels and the interrupts. A `checkpoint` event carries the values, `next`, the configuration,
the parent configuration, the metadata and the tasks with their writes, and it matches the history entry
at the same position.

## Runnables

The runnable layer is the `Runnable` interface of `langchain-core` 1.8.6: one unit of work that can be
invoked on one input, batched under a concurrency limit, streamed and transformed, that reports to the
callbacks of its run configuration, and that composes with sequences, parallel maps, lambdas,
generators, passthrough, branches, routers, retries, fallbacks, lifecycle listeners and message
history, plus the drawable graph of a composition and its Mermaid and ASCII exports. The umbrella
`LangChain.Core.Runnables` re-exports the call interface and the combinators; the modules are:

- `LangChain.Core.Runnables.Types`: the `Runnable` record, `ValueRunnable`, `BatchMode`, `BatchResult`
  and the `RunnablesError` failures.
- `LangChain.Core.Runnables.Base`: `invoke`, `batch`, `stream` and `transform`, the chain run of a call
  (`withChainRun`, `childConfig`), lambdas, generators, sequences, parallel maps, `runnableEach`,
  coercion, binding and the lifecycle listeners.
- `LangChain.Core.Runnables.Passthrough`, `.Branch`, `.Router`, `.Retry`, `.Fallbacks` and `.History`:
  the wrappers named after their Python classes.
- `LangChain.Core.Runnables.Graph.Types`, `.Graph.Mermaid` and `.Graph.Ascii`: the drawable graph and
  its exports.
- `LangChain.Core.Runnables.Iter`: the tee and the batching helpers of the stream path.
- `LangChain.Core.Runnables.Utils`: the chunk `+` (`addValues`, `AddChunks`) and two text helpers.
- `LangChain.Core.Runnables.Node`: `runnableCall`, the adapter a graph-engine node body calls.

The run configuration is the `RunnableConfig` of `LangChain.Core.Callbacks.Config`, and the callback
manager, the retry loop and the `Run` record are the ones of the callbacks and tracers layers; the
runnable layer does not redefine them.

### Calling a runnable

A `Runnable i o` is one record of `IO` functions. Every call reads the runnable, then the input, then
an optional configuration, which `ensureConfig` completes, so a call always sees tags, metadata,
callbacks, the recursion limit of `25` and no concurrency limit unless the caller sets one. A failure
is an exception and reaches the caller unchanged, so a retry or a fallback matches on the real
exception type.

```haskell
import LangChain.Core.Runnables

addOne :: Runnable Int Int
addOne = runnableLambda (\x _config -> pure (x + 1))

main :: IO ()
main = do
  print =<< invoke addOne 1 Nothing                                        -- 2
  print =<< batch addOne [1, 2, 3] (Just defaultRunnableConfig {rcMaxConcurrency = Just 2})
```

`batch` runs its inputs on threads, at most the maximum concurrency of the configuration at once,
and returns the outputs in input order; it raises the failure of the first failed input once every
input has run. `batchResults` keeps each failure at its position instead. A configuration is copied
for each input, and its run identifier applies to the first input only.

`stream` yields the output of one input as chunks; the default is one chunk. `transform` turns a
stream of inputs into a stream of outputs; the default adds the input chunks with `addChunks` (the
`AddableDict` `+` for JSON values) and streams the result. A generator overrides it and emits each
chunk before its input ends.

### Callbacks

Every combinator opens one chain run on the callback manager of its configuration, named after the
configuration's run name or the runnable, reports the output or the failure, and gives each nested
call a configuration whose callbacks are a child manager of that run. A sequence step gets the tag
`seq:step:<n>`, a parallel entry `map:key:<key>`, a branch condition `condition:<n>`, a branch body
`branch:<n>` or `branch:default`, and a retry attempt after the first `retry:attempt:<n>`; a tag is
given to the child only and is not inherited further. A run identifier in a configuration is the
identifier of the run that configuration starts.

### Combinators

Composition happens at `ValueRunnable = Runnable Value Value`; `toValue` converts a typed runnable,
parsing its input and encoding its output. `runnableSequence` takes a non-empty list of steps and
`<>` flattens two sequences into one; `sequenceToValue` runs them in order, batches each step over
all inputs and pipes the transform of each step into the next. `runnableParallel` runs its entries
concurrently on the same input and returns the map of their outputs; its stream emits one-key chunks
as each entry produces them. `runnableLambda` and `runnableLambdaResult` wrap a function, which may
return a further runnable (invoked with the recursion limit lowered by one) or the chunks of a
generator function. `runnableGenerator` wraps a stream function. `runnableEach` applies a runnable to
each element of a list through that runnable's own batch. `bind` and `withConfig` build a `Binding`
whose arguments and configuration are merged into every call, the later value winning.

`runnablePassthrough` returns its input and `passthroughTap` calls an `IO` side function first;
`runnableAssign` merges the output of a parallel map into a map input, the new keys winning; a pick
returns one key or the map of several. Both fail on an input that is not a map with
`The input to RunnablePassthrough.assign() must be a dict.` `runnableBranch` evaluates its conditions
in order and runs the body of the first that holds, or the default; `runnableBranchFrom` takes the
Python argument list and refuses fewer than two with `RunnableBranch requires at least two branches`.
`routerRunnable` selects a runnable by the `key` of a map input and fails on an unknown key with
`No runnable associated with key '<key>'`.

### Retry, fallbacks, listeners and history

`withRetry` retries a failing call under the `RetrySettings` of `LangChain.Core.Callbacks.Retry`: a
predicate on the exception, a maximum of attempts and an exponential wait. `withFallbacks` tries a
runnable then its fallbacks in order, moves on only for a handled failure, raises the first handled
failure when all fail, and with an exception key passes the last failure to the next attempt; its
stream moves to the next runnable when one fails before its first chunk. `withListeners` calls a
start, end and error listener once with the `Run` of the wrapped runnable, also inside a chain group.
`runnableWithMessageHistory` reads a conversation from a `MessageHistory` before the call and appends
the new input and output messages after a successful one; the store comes from a factory that
receives the `session_id` configurable value.

### The graph

`Graph`, `Node` and `Edge` follow `graph.py`: adding an identifier twice fails with
`Node with id <id> already exists`, `firstNode` and `lastNode` are the single node without an incoming
(or outgoing) edge, and the trims remove them only when another candidate exists. `drawMermaid`
follows `graph_mermaid.py` line for line, with the frontmatter, the node shapes, the escaping, the
subgraphs and the three `classDef` lines. `drawAscii` draws three-line boxes on a layered layout with
`*` edges and `.` conditional edges; it is written without `grandalf` and reproduces the Python
drawings of a chain.

### Not ported

The configurable fields and alternatives, the schema introspection, the PNG export, the async twins
and `as_tool` are not ported; the design of the change gives the reason for each.

## Messages

The message layer gives the library the values that chat models, tools and graphs exchange: the
message types and their JSON form, the tool calls and usage metadata a model returns, the chunks a
streaming model yields and the merge that turns chunks into a message, and the utilities that
convert, filter, merge and trim a conversation. It is a port of the message layer of
`langchain-core` 1.8.6, following `langchain_core.messages` and `langchain_core.utils`. It lives in
the modules under `LangChain.Core.Messages`:

- `LangChain.Core.Messages.Base`: the `Content` of a message, the `BaseMessage` record, the
  `{type, data}` JSON writer and reader, and the identifier helpers.
- `LangChain.Core.Messages.Human`: the human message and its chunk.
- `LangChain.Core.Messages.System`: the system message and its chunk.
- `LangChain.Core.Messages.AI`: the AI message and chunk, its tool calls, invalid tool calls and
  usage.
- `LangChain.Core.Messages.Tool`: the tool call, its chunk, the invalid tool call, the tool message
  and its chunk, and the tool parsers.
- `LangChain.Core.Messages.Chat`: the role-tagged chat message and its chunk.
- `LangChain.Core.Messages.Function`: the function message and its chunk.
- `LangChain.Core.Messages.Modifier`: the remove message.
- `LangChain.Core.Messages.Notification`: the agent-harness notification metadata.
- `LangChain.Core.Messages.Types`: the `Message` and `MessageChunk` sums, the `Role`, the
  `MessageStatus` and the generic accessors.
- `LangChain.Core.Messages.Merge`: the merge rules for nested data and lists.
- `LangChain.Core.Messages.Usage`: the usage metadata and the recursive integer operation.
- `LangChain.Core.Messages.Utils`: the conversion from input forms, the dictionary reader, the
  buffer string, the filters, the run merge, the trimming, the OpenAI format and the approximate
  token counter.

The umbrella `LangChain.Core.Messages` re-exports the modules and the reconciliation names the state
graph and the streaming layer switch on by import.

### The message record and its JSON form

Every message is a record with the fields of the Python `BaseMessage`: the content, the additional
data, the response metadata, the message type, an optional name and an optional identifier. The
additional data and the response metadata default to an empty object, and the identifier accepts a
number and stores it as text. The content is either a text or an ordered list of content blocks, and
it is readable as one text with `messageText`, which returns a text unchanged and joins the string
elements and the `text` of the `text` blocks of a list, ignoring every other block.

A message is written as a JSON object with a `type` key holding the message type and a `data` key
holding every field, and that object reads back into an equal message. `messageToJson` and
`messageFromJson` write and read that form, and `messageToObject` and `messagesToObject` write one
message or a list of messages to a value. A human message with content `Hi`, identifier `m1` and name
`bob` is, in that form,

```json
{"type": "human", "data": {"content": "Hi", "additional_kwargs": {}, "response_metadata": {}, "type": "human", "name": "bob", "id": "m1"}}
```

An identifier that is absent when a message is built is filled with one. `ensureId` generates a
version 4 UUID, and `lcAutoPrefix` and `lcIdPrefix` name the `lc_` and `lc_run-` prefixes an
identifier may carry, so a generated identifier starts with `lc_`.

### The message types and their names

The library provides the message types of the Python `human`, `system`, `ai`, `chat`, `function` and
`modifier` modules, each with the type name that identifies it in JSON: `human`, `system`, `ai`,
`chat`, `function` and `remove`. A chat message carries a required role, a function message a
required name, and a remove message the identifier of the message to remove, an empty content, and a
constructor that refuses a content. Each message type also has a chunk variant whose type name takes
the `MessageChunk` suffix, so a streaming model yields a `HumanMessageChunk`, an `AIMessageChunk` and
so on through the `SystemMessageChunk`, `ChatMessageChunk`, `FunctionMessageChunk` and
`ToolMessageChunk` variants.

`LangChain.Core.Messages.Types` holds the `Message` and `MessageChunk` sums that unify the types, the
`Role`, the `MessageStatus` of a tool message, and the generic accessors that read the identifier,
name, content, role, tool calls, tool-call identifier and status from any message. The role
constructors kept for callers are `Human`, `Assistant`, `System` and `Tool`.

### Tool calls on an AI message

A `ToolCall` is a tool name, a JSON argument object and an optional identifier, and its factory sets
the `type` marker to `tool_call`. An `InvalidToolCall` carries a name, raw argument text, an optional
identifier and an optional error text. An `AIMessage` holds a `tool_calls` list and an
`invalid_tool_calls` list. A tool call given as a plain object is completed with the `type` marker.

When an AI message carries no explicit tool calls but its additional data holds raw provider calls
under `additional_kwargs["tool_calls"]`, `defaultToolParser` reads the OpenAI `function` shape: a
call whose `function.arguments` is valid JSON becomes a tool call with the parsed argument object,
and a call whose arguments are not valid JSON becomes an invalid call that keeps the raw argument
text and no error text. `defaultToolChunkParser` applies the same split to a chunk.

### The tool message that answers a call

A `ToolMessage` answers a tool call. It carries the `tool_call_id` of the call it answers, a content,
an optional artifact that is not sent to the model, and a status of either `success` or `error` that
defaults to `success`; `ToolMessageChunk` carries the same fields for a stream. A content that is a
tuple becomes a list, a content that is neither text nor a list is converted to text, and a list
element that is neither text nor an object is converted to text. A call identifier given as a number
or a UUID is stored as text.

### Usage metadata

`UsageMetadata` is a record with the required `input_tokens`, `output_tokens` and `total_tokens`
counts and optional `input_token_details` and `output_token_details` objects. The input details hold
the `audio`, `cache_creation` and `cache_read` counts plus any provider-specific integer key, and the
output details hold the `audio` and `reasoning` counts plus any provider-specific integer key. The
details may omit any key and need not sum to the full count. The record has a JSON writer and reader,
so a provider answer such as `{"input_tokens": 350, "output_tokens": 240, "total_tokens": 590}` with
its detail objects reads into the three counts and the detail maps.

### Adding and subtracting usage

`addUsage` and `subtractUsage` combine two usages. Adding two absent usages gives zero for the three
required counts, and adding one absent usage to a present one returns the present usage unchanged.
Adding two present usages adds the three counts and recursively adds every matching integer in the
detail objects, keeping a key that only one side holds. Subtracting applies the same recursion with
`max(left - right, 0)`, so no count becomes negative.

`dictIntOp` implements the recursive operation. It accepts only integers and nested objects, keeps a
key that only one side holds, fails on any other value type, and fails when it goes deeper than its
maximum depth of 100 levels.

### Tool call chunks and their merge into a tool call

A `ToolCallChunk` is a record with an optional name, optional raw argument text, an optional
identifier and an optional index, and its factory sets the `type` marker to `tool_call_chunk`. An
`AIMessageChunk` holds a list of tool call chunks. When two chunks have the same index that is not
absent, adding them concatenates their text fields; a chunk without a matching index stays separate.

An AI message chunk parses each of its tool call chunks into a tool call: the raw arguments are read
as partial JSON into an object, a missing argument text becomes an empty object, and a chunk whose
arguments do not parse or do not give an object becomes an invalid tool call. A chunk whose
`chunk_position` is `last` is treated as the end of the stream, after which the chunks may be read as
complete tool calls.

### Adding message chunks

`addMessageChunk` adds two chunks of the same type, or one chunk and a list of chunks of that type,
and produces one chunk of that type. The contents merge with `mergeContent`: two texts concatenate; a
text followed by a list becomes a list that starts with the text; two lists merge element by element;
a list followed by a text appends the text to the list's last text element, or adds a new element
when the last element is not text; an empty text changes nothing. The additional data and the
response metadata merge with the dictionary rules.

A chat chunk refuses another chat chunk with a different role, a function chunk another function
chunk with a different name, and a tool chunk another tool chunk with a different call identifier. A
tool chunk also merges its artifact and has status `error` when either side is `error`. Adding a
value that is not a chunk fails with a type error.

### Adding AI message chunks

`addAIMessageChunks` adds AI message chunks. The content, additional data and response metadata merge
as for any chunk, and the tool call chunks merge with the list rules, so fragments with the same
index join. The usage metadata is the recursive sum of every chunk that has it.

The identifier is chosen by preference: a provider-assigned identifier that starts with neither
`lc_` nor `lc_run-` wins immediately, then an identifier that starts with `lc_run-`, then any other
identifier, and an absent identifier loses to any present one. The `chunk_position` is `last` when
any added chunk has it, and absent otherwise.

### The merge rules for nested data and lists

`mergeDicts` merges two objects. It adds a missing key from the right side, replaces a left null with
a non-null right value, ignores a right null, and fails when the two values have different types.
Two texts concatenate, with the special keys `index`, `id`, `output_version` and `model_provider`
preserved rather than concatenated: an `index` that starts with `lc_` is kept, and `id`,
`output_version` and `model_provider` are kept when both sides agree. Two objects merge recursively,
two lists merge with `mergeLists`, an equal value is kept, two different booleans fail, and two
integers add except that `index`, `created` and `timestamp` take the right value. Any other type
fails.

`mergeLists` treats an absent list as empty. An element that has an integer index, or a text index
that starts with `lc_`, merges into the earlier element with that index when their identifiers are
compatible, that is absent, empty or equal; every other element is appended. A non-standard element
merges its `value` into the earlier standard element as `extras`, or into the earlier non-standard
element as `value`.

`mergeObj` merges two single objects. It returns the present one when the other is absent, fails on
different types, concatenates two texts, merges two objects or two lists, returns two equal objects,
and otherwise fails.

### Converting input forms to messages

`toMessages`, `convertToMessage` and the `MessageLike` input type convert the accepted message-like
forms. A message passes through unchanged, a text becomes a human message, and a two-element sequence
becomes a message of the named role with the second element as content. An object is read from its
`role` key, or its `type` key when there is no role, and from its `content`, which defaults to empty.

The role names map to messages: `human` and `user` give a human message, `ai` and `assistant` an AI
message, `system` a system message, `developer` a system message with `__openai_role__` set to
`developer` in its additional data, `function` a function message, `tool` a tool message and `remove`
a remove message. An object in the serializable constructor envelope is read structurally and routed
by an allowlist of the message class names. An object tool call in the OpenAI `function` shape becomes
a tool call with its argument text parsed as JSON. An unknown role fails with an error naming the
accepted roles.

### Messages from dictionaries and a chunk to a message

A message is written to a dictionary as an object with a `type` key and a `data` key, and a list of
messages to a list of such objects. `messagesFromJson` reads a dictionary and dispatches on its
`type` over the six message types, the six chunk types and the remove message, and fails with an
error naming the unexpected type otherwise.

`messageChunkToMessage` converts a chunk to its message. A value that is not a chunk is returned
unchanged. Otherwise the result is the parent message type with the chunk's fields, without the
chunk's type and, for an AI chunk, without its tool call chunks and chunk position; the parsed tool
calls are kept.

### The buffer string of a conversation

`getBufferString` renders a list of messages as one text. In the default prefix form each message is
rendered as its role prefix, a colon, a space and its text, joined by a separator that defaults to a
newline. The prefixes default to `Human`, `AI`, `System`, `Function` and `Tool` and are configurable.
A chat message uses its own role as the prefix. An AI message with tool calls appends the text of its
tool calls after its text, and an AI message with a legacy function call and no tool calls appends
that function call. Any other message type fails with an error.

The XML form wraps each message in `<message type="role">content</message>`, escapes the text and the
attribute values, renders an AI message with tool calls as a nested `<content>` and one
`<tool_call>` per call, and abbreviates a call identifier longer than 64 characters to its first 64
characters followed by `...`. An unrecognised format fails naming the two supported formats.

### Filtering messages

`filterMessages` accepts include and exclude lists of names, types and identifiers, where a type is
either the type name or the message type itself. A message is excluded when it matches an exclude
name, type or identifier. With no include condition a message is included unless excluded; with an
include condition it is included only when it matches one.

The tool-call filter is either all or a list of call identifiers. All removes every AI message that
has tool calls and every tool message. A list removes the matching calls from an AI message, removes
the AI message when no call remains, removes the matching provider `tool_use` blocks from its
content, and removes the tool messages that answer those calls. Filtering does not change the input
messages.

### Merging consecutive messages of one type

`mergeMessageRuns` merges consecutive messages of the same type. A run of two or more messages of the
same type becomes one message, but a tool message is never merged with another tool message. When
both contents are non-empty texts, the separator, which defaults to a newline, is inserted between
them; when at least one content is a list, the merged content is a list. The response metadata of a
later message is cleared before merging, so the first message's response metadata is kept. Tool calls
are concatenated and the first message's identifier is kept. The input messages are not changed.

### Trimming messages to a token budget

`trimMessages` trims a conversation to a maximum token count. The token counter may be a function
over the whole list, a function over one message, a model that counts a list of messages, or the
shortcut `approximate`. The strategy is either `first`, which keeps the first messages within the
budget, or `last`, which keeps the last messages within the budget and is the default.

An `end_on` type or list of types drops every message after the last occurrence of that type under
`last`, and every message after the accepted prefix under `first`. A `start_on` type or list of types
drops every message before the first occurrence of that type under `last`. `include_system` keeps a
system message at index 0 under `last`. `allow_partial` splits the first message that does not fit,
keeping its first part under `first` and its last part under `last`, using a caller-supplied text
splitter that defaults to splitting on newlines. `start_on` and `include_system` are refused with
`first`. An unknown strategy or token counter shortcut fails with an error.

### Conversion to the OpenAI message format

`convertToOpenAIMessages` converts one message to one OpenAI message object and a sequence to a list
of them. The role is `assistant` for an AI message, `user` for a human message, `tool` for a tool
message, `function` for a function message, the chat role for a chat message, and for a system message
its `__openai_role__` when present and `system` otherwise. The name is copied when present.

An AI message's tool calls become `function` objects with the arguments written as JSON text. A tool
message's call identifier is copied, and a refusal in the additional data is copied. The identifier
is copied only when requested. The content follows `text_format` `string`, which keeps a text, joins
all-text blocks with a newline and otherwise keeps the blocks, or `block`, which wraps a text in one
text block. An empty content is an empty text under `string` and an empty list under `block`. An
unrecognised text format fails naming the two supported formats.

### The approximate token counter

`countTokensApproximately` approximates the token count of messages. For each message it counts the
characters of the content, the role and optionally the name, adds the text of an AI message's tool
calls when the content is not a list, adds a tool message's call identifier, divides by the
characters per token (4 by default) and rounds up, then adds the extra tokens per message (3 by
default). A list content counts text blocks by their `text`, an image block or an image URL block
costs a fixed number of tokens (85 by default) instead of its characters, and any other block counts
the text of its value. An empty list counts 0. When tools are given, their JSON schemas are counted
too.

When usage scaling is requested and every AI message names the same model provider, the count up to
the most recent AI message that has a total token count is scaled by that total over the approximate
count, clamped between 1.0 and 1.25. The result is a whole number.

### Notification metadata on a message

`NotificationMetadata` marks a message as added by the agent harness. `addNotificationMetadata`
returns a copy with the same identifier and content, sets `lc_source` in the additional data to the
source, and sets `lc_data` to a copy of the data when data is given. Marking removes an earlier
`lc_source` and `lc_data`.

`getNotificationMetadata` returns the source and a copy of the data when `lc_source` is text, leaves
out data that is not an object, and returns nothing when `lc_source` is absent or not text. The
metadata survives the dictionary round trip.

## Content blocks and translators

The message layer stores a message's content as a text or an ordered list of blocks. The
content-blocks change adds the blocks the providers understand and the translators that map the
library's blocks to the JSON each provider's API expects. A block the message layer does not
interpret stays a non-standard block, so an unknown provider block survives a round trip. The change
lives in the modules under `LangChain.Core.Messages.Content`:

- `LangChain.Core.Messages.Content`: the block sum and its text and non-standard arms, the
  text-block, citation and annotation records, the block index, and the JSON form the
  readers and writers use.
- `LangChain.Core.Messages.Content.Translate`: the translator interface that maps a block to and
  from a provider's JSON form.
- `LangChain.Core.Messages.Content.Registry`: the translator registry that holds one translator per
  provider, keyed by the provider's name.
- `LangChain.Core.Messages.Content.Normalize`: the normalisation of a message's content blocks.
- `LangChain.Core.Messages.Content.OpenAI`: the OpenAI translator.
- `LangChain.Core.Messages.Content.Anthropic`: the Anthropic translator.
- `LangChain.Core.Messages.Content.Bedrock`: the Bedrock translator.
- `LangChain.Core.Messages.Content.BedrockConverse`: the Bedrock Converse translator.
- `LangChain.Core.Messages.Content.GoogleGenAI`: the Google GenAI translator.
- `LangChain.Core.Messages.Content.GoogleVertexAI`: the Google Vertex AI translator.
- `LangChain.Core.Messages.Content.Groq`: the Groq translator.
- `LangChain.Core.Messages.Content.LangChainV0`: the LangChain v0 translator.

### The block sum and its arms

The `ContentBlock` sum in `LangChain.Core.Messages.Content` has the text and the non-standard arms
the message layer needs. A block the message layer does not interpret stays a non-standard block, so
an unknown provider block survives a round trip. The provider translators recognise the arms of a
message by the `type` marker a block's JSON carries: an image block, an image URL block, a thinking
or reasoning block, and a tool-call block. Each translator reads and writes the fields its provider's
JSON needs from and to a non-standard block.

### Block factories and the data-block predicate

A text block is built from its text and its optional annotations, identifier and index by the `TextBlock`
constructor and the `TextContentBlock` fields, and its JSON writer `contentBlockToValue` marks it with
`type` `text`. A block is read back with `contentBlockFromValue`, which keeps a bare string or a
`text` object as a text block and every other value as a non-standard block. The list-level readers
and writers `blocksFromValue` and `blocksToValue` read and write a content list the same way.

A reasoning block is built by `reasoningContentBlock` in `LangChain.Core.Messages.Utils`: it holds
the thinking text and marks it with `type` `reasoning`. The message layer adds it to the fallback
parse from `additional_kwargs["reasoning_content"]` when the content does not already carry a
reasoning block.

`isDataBlock` reports whether a block's JSON object carries data, so a caller can tell a known data
block from one the layer keeps as data. It is defined in `LangChain.Core.LanguageModels.ChatModels`
over a block's JSON fields, not over a `ContentBlock`, and it is used when the layer formats blocks
for tracing.

### The translator interface and the registry

`LangChain.Core.Messages.Content.Translate` defines the translator that maps the library's blocks to
and from a provider's JSON form. A translator reads a block through the block's JSON writer and writes
it through the block's JSON reader, and it recognises its own blocks by their `type` marker, so a
block the translator does not recognise stays non-standard. The `TranslatorRegistry` holds one
translator per provider, keyed by the provider's name, and a caller asks the registry for a provider
to get its translator.

### The OpenAI translator

`LangChain.Core.Messages.Content.OpenAI` maps the library's blocks to the OpenAI message content
form. Its blocks are an image block and a tool-call block: the text block carries the text, the
annotations and the metadata, the image block carries an image URL and its optional `detail` level,
and the tool-call block carries the tool name, the JSON argument object, the `id` and the `type`
marker.

### The Anthropic translator

`LangChain.Core.Messages.Content.Anthropic` maps the library's blocks to the Anthropic message
content form. Its blocks are a thinking block and a tool-use block: the text block carries the text,
the annotations and the metadata, the thinking block carries the thinking text with the `thinking`
marker, and the tool-use block carries the tool name, the JSON argument object, the `id` and the
`type` marker.

### The Bedrock translator

`LangChain.Core.Messages.Content.Bedrock` maps the library's blocks to the Bedrock message content
form. Its blocks are a text block and a thinking block: the text block carries the text, the
annotations and the metadata, and the thinking block carries the thinking text with the Bedrock
thinking marker.

### The Bedrock Converse translator

`LangChain.Core.Messages.Content.BedrockConverse` maps the library's blocks to the Bedrock Converse
message content form. It handles the same arms the Bedrock translator uses, rewritten for the
Converse request shape, which nests the thinking and tool-use blocks under their own objects.

### The Google GenAI translator

`LangChain.Core.Messages.Content.GoogleGenAI` maps the library's blocks to the Google GenAI message
content form. Its blocks are a thinking block and a tool-calling block: the text block carries the
text, the annotations and the metadata, the thinking block carries the thinking text, and the
tool-calling block carries the tool declarations the model is asked to call.

### The Google Vertex AI translator

`LangChain.Core.Messages.Content.GoogleVertexAI` maps the library's blocks to the Google Vertex AI
message content form. It handles the same arms the Google GenAI translator does, rewritten for the
Vertex AI request shape.

### The Groq translator

`LangChain.Core.Messages.Content.Groq` maps the library's blocks to the Groq message content form.
It handles the same arms the Anthropic translator does, rewritten for the Groq request shape.

### The LangChain v0 translator

`LangChain.Core.Messages.Content.LangChainV0` maps the library's blocks to the LangChain v0 message
form, the format the message layer used before the content blocks. Its blocks are the text block and
the reasoning block, so a message without the provider arms still converts.

### Normalising content blocks

`LangChain.Core.Messages.Content.Normalize` normalises a message's content blocks. It reads the
content as its JSON value and rewrites the legacy data blocks into standard blocks, so a message
read from the old format converts to the new one.

## Embeddings and vector stores

The embedding layer ports the embedding and vector-store half of LangChain `core`: an embedding model
abstraction, two fake models for tests, the vector helpers the searches share and an in-memory
vector store that ranks stored documents by cosine similarity. The vector store is independent of the
long-term store above: it keeps one vector per identifier instead of JSON items per namespace. The
layer lives in six modules:

- `LangChain.Core.Embeddings`: the embedding model interface.
- `LangChain.Core.Embeddings.Fake`: two fake models for tests, one pseudo-random and one
  deterministic.
- `LangChain.Core.Embeddings.VectorStore`: the entry point that brings the layer under one import.
- `LangChain.Core.Embeddings.VectorStore.Types`: the document, the stored entry and the in-memory
  store record.
- `LangChain.Core.Embeddings.VectorStore.InMemory`: adding, getting, deleting and searching, and
  saving and loading the store.
- `LangChain.Core.Embeddings.VectorStore.Utils`: the row-wise cosine similarity of two matrices and
  the maximal marginal relevance selection.

### The embedding interface

An `Embeddings` model holds two operations, both in `IO`. `embedDocuments` takes a list of texts and
returns one vector per text, in the same order as the texts, and `embedQuery` takes one text and
returns a single vector, not a list of vectors. A vector is a list of `Double` whose length is the
dimension of the model, so a model of dimension 3 answers two texts with two vectors of 3 numbers and
a query with one vector of 3. The two operations may use different implementations for documents and
queries, so a query vector is not required to equal the vector of the same text embedded as a
document. A model returns exactly one vector per text it is given, and `embeddingFunction` presents
the document operation in the plain function form, a list of texts to a list of vectors.

### The fake models

Both fake models of `LangChain.Core.Embeddings.Fake` are for tests, and both are created from a
vector size: every vector they return holds exactly that many coordinates.

`fakeEmbeddingModel` draws a new pseudo-random vector on every call, so the same text is no promise
of the same vector on two calls. It answers a list of texts with one vector per text and a query with
one vector.

`deterministicEmbeddingModel` derives a seed from the text instead: the SHA-256 hash of the UTF-8
text, read as an unsigned big-endian integer, modulo 100,000,000. The same text gives the same vector
on every call, for a query and for a document alike, and two texts that differ give different
vectors. `deterministicSeed` is that derivation on its own.

### The in-memory store

`newInMemoryVectorStore` creates a store with an embedding model and keeps one `VectorEntry` per
identifier. An entry holds the identifier, the vector of its text, the document text and the metadata
object, and the store record exposes the model it was created with, so a search embeds its query with
that model's query operation. A `Document` is an identifier, a text and a metadata object; a metadata
object is a JSON value, and a document without one is stored with empty metadata.

### Adding documents, texts and metadata

`addDocuments` embeds the texts of all its documents in one call to the model, then stores the
entries and returns the identifiers in document order. Adding a document whose identifier already
exists replaces its entry rather than adding a second one.

An identifier list given to the add is used in document order and wins over the identifier each
document carries; an empty identifier list behaves like no list, and then the identifier of the
document is used, with a fresh random version 4 UUID for a document that carries none. A metadata
list holds one object per text, and a text without metadata is stored with empty metadata. Both
counts fail closed: when a non-empty identifier list has another length than the documents, or a
non-empty metadata list another length than the texts, or the model returns another number of vectors
than it was given texts, the operation fails with a `StoreError` — `StoreVectorCountMismatch` for the
vector count — and the store is unchanged.

`addTexts` takes bare texts with an optional metadata list and an optional identifier list and runs
the same rules, and `fromTexts` creates a store from texts: the smallest way to build one for a test.

### Getting and deleting by identifier

`getByIds` returns, for a list of identifiers, the documents that exist, in the order of the requested
identifiers and skipping the identifiers that do not exist. Each returned document carries the stored
identifier, text and metadata, and a repeated identifier returns its document again.

`deleteByIds` deletes every requested identifier that exists, ignores the identifiers that do not,
and leaves the store unchanged when no list is given or the list is empty.

### Similarity search

The four searches read the store and change nothing. `similaritySearch` and
`similaritySearchWithScore` take a query text, which the model's query operation embeds;
`similaritySearchByVector` and `similaritySearchWithScoreByVector` take a query vector and never call
the model, so they also work with a model whose query operation fails. Each search keeps the
documents its filter accepts, scores them by cosine similarity with the query vector, sorts by
descending score — documents with equal scores come in ascending identifier order — and returns the
first `k` documents. `k` defaults to 4: a search returns nothing when `k` is zero or when the store
is empty, and every document when `k` is larger than the number of documents.

`similaritySearchWithScore` pairs every returned document with its score, the cosine similarity
between the query vector and the document's vector. A score lies between -1 and 1, an identical text
scores 1, and the order and the scores are the same as those of the search without scores.

A filter is a predicate on a document with its identifier, text and metadata, and every search takes
one. It applies before the scores and before the `k`, so a document the filter refuses is never
scored or returned, and a filter that matches nothing returns nothing. With the texts `foo` and
`bar` added with the metadata objects whose `id` is 1 and 2, the filter that asks for `id` 1 returns
only `foo`.

Scoring goes through the row-wise cosine helper below, so it has its limits: a stored document whose
vector is all zeros scores 0, because the cosine of a zero vector is not a number, and a search whose
query vector is all zeros fails, because then every score is not a number.

### Maximal marginal relevance

`maxMarginalRelevanceSearch` and `maxMarginalRelevanceSearchByVector` trade relevance for diversity.
Both first take the best `min(fetch_k, matching documents)` candidates by similarity search with the
filter — the text form embeds its query first, the vector form never calls the model — then select at
most `k` of them with the maximal marginal relevance rule and return them in selection order, which
is not the score order. `k` defaults to 4, `fetch_k` to 20 and `lambda_mult` to 0.5. A search returns
every candidate when `k` is larger than the number of candidates, and nothing when `k` is zero or
negative. With the texts `foo`, `foo`, `fou` and `foy`, the first result for the query `foo` is
`foo` and the second is not the duplicate: the identical text adds nothing over what is already
selected, so a different text is more useful.

### The vector helpers

`LangChain.Core.Embeddings.VectorStore.Utils` holds the two pure helpers of the searches.

`cosineSimilarityMatrix` computes the row-wise cosine similarity of two matrices of equal width: `n`
rows against `k` rows give `n * k` scores, each the dot product of the two rows divided by the
product of their lengths. A score that is not finite becomes 0, and when every score is not a number,
as with a zero vector, the helper fails with `CosineAllNaN`; a width mismatch fails with
`CosineDimensionMismatch`. A matrix without rows gives a matrix with one empty row, and a finite
score lies between -1 and 1 and does not depend on the scale of the vectors.

`maximalMarginalRelevance` selects indices into a list of candidate vectors: the first is the
candidate with the highest cosine similarity to the query, and each next maximizes
`lambda_mult * similarity(query, candidate)` minus `(1 - lambda_mult)` times the similarity to the
closest document already selected, where equal scores pick the lowest index. It returns no indices
when `k` or the number of candidates is zero or negative, and every candidate when `k` exceeds the
candidate count. For the query `[1, 0]` against the candidates `[1, 0]`, `[1, 0]` and `[0, 1]`, the
selection with `lambda_mult` 0.1 is the indices `[0, 2, 1]`.

### Saving and loading

`dumpStore` writes a store to a JSON file: one object keyed by identifier, whose entries hold the
fields `id`, `vector`, `text` and `metadata` of the stored entries. It creates the parent
directories of the path when they are missing and writes the file pretty-printed with two spaces.
`loadStore` reads such a file back with a supplied embedding model and restores the identifiers,
vectors, texts and metadata without calling the model, so a store that is saved and loaded answers
the same searches with the same model. A file that does not parse, or that does not have the saved
shape, fails with a `StoreJsonError` or a `StoreLoadError`.

## Tools

The tool framework lets a caller describe a tool, run it against a model's arguments and convert it
to the form the OpenAI function-calling API expects. It ports `langchain_core.tools` and lives in
the modules under `LangChain.Core.Tools`, with the JSON-schema helpers under `LangChain.Core.Utils`:

- `LangChain.Core.Tools.Base`: the tool and its arguments, the response formats, the tool-run
  context, the result, the tool exception and the tool-error and validation-error policies.
- `LangChain.Core.Tools`: the umbrella that re-exports the core types plus the construction,
  invocation, rendering and conversion functions.
- The `LangChain.Core.Utils` modules: the JSON-schema resolver and the function-calling conversions.

### The tool and its schema

A tool carries a name, a description, an argument schema, a separate tool-call schema, a response
format, the injected arguments and the error policies, and a call that runs it. The model sees only
the `properties` of the argument schema, and the tool-call schema leaves out the arguments the model
does not supply. An `ArgSpec` declares an argument by name, JSON type, required flag and optional
description; `argsSchema` builds the object schema (a `title`, a `type` of `object`, a `properties`
object, a `required` list and the tool description) and titles each property with its argument name,
`toolArgs` exposes the `properties` object, and `toolCallSchema` exposes the schema minus the
injected arguments, falling back to the tool description when the schema has none. An `InjectedArg`
(whose marker covers the injected tool-call identifier `tool_call_id`) is never seen by the model, is
removed from every schema and is supplied by the caller; the callbacks `run_manager` and `callbacks`
are excluded from every declared schema too.

### Building and calling

A tool is built from a callable, a name, an optional description and an optional schema. The
description comes from the explicit description, then the schema description, and a tool with neither
fails. With a schema the tool is structured and accepts any number of arguments; without one it is
simple and accepts a single argument named `tool_input`. `simpleTool` and `structuredTool` build a
simple and a structured tool, `simpleToolFromFunction` and `structuredToolFromFunction` build them
from a callable, and `tool` and `toolWith` build either one, with `toolWith` taking an explicit schema
that wins over inference and an `infer_schema` flag that forces a simple tool. `invokeTool` runs a
tool from a text, an argument object or a tool call, validating the arguments against the schema
first; a simple tool accepts exactly one argument or fails, naming the tool and its arguments.

### Results, messages and response formats

The run reports a `ToolFailure`, a success or a handled tool error. In the `Content` format the
call's value is the message content; in `ContentAndArtifact` the call must return a pair whose first
element is the content and second the artifact, and a value that is not a pair fails, naming the
expected pair and the type returned. A call with an identifier becomes a `ToolMessage` carrying the
call identifier, the tool name, the content, the optional artifact and a status of success or error;
a call without an identifier returns its normalised content as a plain value. The normalisation keeps
text and a list of valid content blocks, materialises a tuple as a list and turns any other value
into its JSON text.

### Error handling

A tool applies its `handle_tool_error` policy to a `ToolException`: it re-raises the exception when
the policy is off, uses its message (or the fixed text `Tool execution error`) when the policy is
`true`, the given text when the policy is text, and a function's result when the policy is a
function. A handled tool error becomes an error tool message when the call has an identifier, and
every other exception propagates. The tool applies its `handle_validation_error` policy the same way
to a validation error raised while checking the arguments, returning `Tool input validation error`
when the policy is `true`, the given text or a function result otherwise, and marking the run as an
error; every other exception propagates. The policies are `ToolErrorRaise`, `ToolErrorMessage`,
`ToolErrorText` and `ToolErrorHandler`, and `ValidationErrorRaise`, `ValidationErrorDefault`,
`ValidationErrorText` and `ValidationErrorHandler`.

### Injected arguments and rendering

An injected argument is supplied by the caller through the tool run and is never taken from the model
arguments. When a tool declares the injected tool-call identifier, the run takes it from the call,
fails when the call is not a full tool call and overwrites any value the model supplied for it.
`renderTextDescription` renders a tool as `<name> - <description>`, and `renderTextDescriptionAndArgs`
appends `, args: <properties>`, where the schema is the tool's `properties` object.

### OpenAI conversion and JSON schema

`convertToOpenAIFunction` produces the OpenAI function with `name`, and `description` and `parameters`
when they exist: the parameters are the schema with its references inlined, its `definitions` or
`$defs` removed and its titles dropped except those describing a property, and with `strict` every
object of the parameters also sets `additionalProperties` to `false`; a tool without a schema gets a
single required string parameter named `__arg1`. `convertToOpenAITool` wraps the function as
`{"type": "function", "function": <function>}`, passes an already-formatted provider tool through
unchanged and turns a custom simple tool into `{"type": "custom", ...}`. `convertToJsonSchema` returns
the schema form, with the name as its `title` and the parameters merged at the top level.
`dereferenceRefs` resolves a schema's `$ref` values before it is sent to a provider: a pure reference
is inlined, a mixed reference merges the extra keys on top of the target, a cycle keeps only the
non-reference keys of the repeated reference, and an explicit skip list walks every key and inlines
every reference; a reference that cannot be resolved fails with `ReferenceMissing` or
`ReferenceNotFragment`.


## Agent2Agent protocol

The library also speaks version 1.0 of the [Agent2Agent](https://a2a-protocol.org) (A2A) protocol
over its JSON-RPC binding. The protocol layer does not depend on the graph engine: the data model,
the client, the WAI server and the in-memory task store work in any program that depends on this
package.

The protocol is in the modules under `Network.A2A`: five public modules and three internal helpers:

- `Network.A2A.Types`: the data model and its JSON encoding.
- `Network.A2A.JsonRpc`: the JSON-RPC envelope, the error codes and the protocol version.
- `Network.A2A.TaskStore`: the task store interface and its in-memory implementation.
- `Network.A2A.Client`: discovery of the agent card and the calls a client makes.
- `Network.A2A.Server`: the WAI application and the agent handler it runs.
- `Network.A2A.Internal.Json`, `Network.A2A.Internal.Sse` and `Network.A2A.Internal.Streams`: the
  encoding helpers, the event-stream parser and the fan-out to subscribers.

### The data model

A `Task` is an identifier, an optional context identifier, a `TaskStatus`, zero or more `Artifact`s,
zero or more history `Message`s and optional metadata. A `TaskStatus` couples a `TaskState` with an
optional message and an optional timestamp. `isTerminal` reports that completed, failed, canceled
and rejected never change again; `isInterrupted` reports that input-required and auth-required wait
for the client. `taskStateName` gives the protocol name of a state, and `taskText` joins the text
of a task's artifacts.

A `Message` has an identifier, optional context and task identifiers, a `Role`, one or more
`Part`s, optional metadata, extension URIs and referenced task identifiers. A `Part` holds exactly
one of a text, raw bytes, a URL or a JSON value through `PartContent`, plus optional metadata,
filename and media type. `textPart`, `dataPart`, `urlPart` and `rawPart` build the four kinds;
`partsText`, `messageText`, `newMessage` and `newId` are the conveniences around them. An
`Artifact` has an identifier, an optional name and description, one or more parts, optional
metadata and extension URIs; `artifactOf` builds one.

`TaskStatusUpdateEvent` and `TaskArtifactUpdateEvent` report a change of a task to its subscribers;
an artifact update carries the `append` and `lastChunk` flags, and an absent flag reads as false.
`StreamResponse` is exactly one of a task, a message, a status update or an artifact update.

The parameters of the six core methods have a record each: `SendMessageRequest` and its
`SendMessageConfiguration` for `SendMessage` and `SendStreamingMessage`, `GetTaskRequest`,
`CancelTaskRequest`, `SubscribeToTaskRequest`, `ListTasksRequest` and `ListTasksResponse`.
`SendMessageResponse` is exactly one of a task and a message. `sendRequest`, `defaultConfiguration`
and `defaultListTasksRequest` build the common cases: the default configuration waits for the task
with the whole history, and the default listing asks for 50 tasks a page without their artifacts.

An `AgentCard` describes an agent: its name, description, ordered `AgentInterface`s, optional
provider, version, optional documentation URL, `AgentCapabilities`, security schemes and
requirements as JSON, default input and output media types, `AgentSkill`s, signatures as JSON and
an optional icon URL. An interface is a URL, a protocol binding, an optional tenant and a protocol
version; a skill is an identifier, a name, a description, tags, examples, input and output media
types and security requirements. `noCapabilities` is the capability set of an agent that declares
no optional feature, and a capability that is absent reads as not supported.

### JSON encoding

The encoding follows the protocol rather than the protocol buffer definition. Every field name is
camelCase, so `messageId`, `contextId`, `taskId`, `referenceTaskIds`, `defaultInputModes` and
`lastChunk` are the keys that are read and written. An enumeration is its protocol name, a
timestamp is an ISO 8601 UTC string of the form `YYYY-MM-DDTHH:mm:ss.sssZ`, and raw bytes are a
base64 string. Both the standard and the URL-safe alphabets are read, with or without padding; the
library writes the standard alphabet.

A field that is absent decodes to the default of its type: an empty text, an empty list, false for
a flag, and no value for an optional message or scalar. A field the library does not know is
ignored, so a newer peer can add one. A field the protocol marks as required must be present; its
absence fails the decode with the invalid-parameters error.

### The JSON-RPC envelope and its errors

`RpcRequest` is the version string `2.0`, an identifier that is a text, a number or null, a method
name and optional parameters. `RpcResponse` is the version `2.0`, the identifier of the call it
answers and exactly one of a result and an error. An identifier is echoed as it was sent, including
null, so a client can pair an answer with its call. A document whose `jsonrpc` member is not `2.0`
is refused as an invalid request.

The envelope carries the method names of the protocol: `SendMessage`, `SendStreamingMessage`,
`GetTask`, `ListTasks`, `CancelTask`, `SubscribeToTask`, `CreateTaskPushNotificationConfig`,
`GetTaskPushNotificationConfig`, `ListTaskPushNotificationConfigs`,
`DeleteTaskPushNotificationConfig` and `GetExtendedAgentCard`.

`A2AError` names the errors of JSON-RPC and of the protocol. `errorCode` gives the number of an
error, `errorFromCode` reads an error back from its number, `errorReason` gives the reason a
protocol error carries and `standardMessage` the message it uses when nothing more precise is
known. The five standard errors are `-32700` for invalid JSON, `-32600` for an invalid request,
`-32601` for an unknown method, `-32602` for invalid parameters and `-32603` for an internal error.
The nine protocol errors are `-32001` for a task not found, `-32002` for a task not cancelable,
`-32003` for push notifications not supported, `-32004` for an unsupported operation, `-32005` for
a content type not supported, `-32006` for an invalid agent response, `-32007` for an extended
agent card not configured, `-32008` for an extension the client did not declare and `-32009` for a
version not supported.

`rpcError` builds the error object of an error with a message, and `rpcErrorWith` adds the metadata
a server knows, such as the task identifier. A protocol error carries the `ErrorInfo` detail with
its reason and the domain `a2a-protocol.org`; `invalidParams` builds the `BadRequest` detail whose
field violations name the fields that failed. The other standard errors carry no data. `errorOf`
reads the error of an error object back.

### The protocol version

`protocolVersion` is `1.0` and `protocolBinding` is `JSONRPC`. A server reads the requested version
from the `A2A-Version` request header and, when the header is absent, from the request parameter of
the same name. When both are absent or empty the version is `0.3`. Only the major and the minor
number are compared, so `1.0.1` is the version `1.0`, and every version other than `1.0` is
answered with `VersionNotSupportedError` (`-32009`), including `0.3` and a value that is not a
version. A client sends `A2A-Version: 1.0` on every request it makes. `ProtocolVersion`,
`parseVersion` and `negotiate` hold this rule.

### The client

`Client` is built over a caller-supplied `http-client` `Manager` and a base URL. `fetchAgentCard`
reads the card at `<base URL>/.well-known/agent-card.json`; `clientFromCard` builds a client from a
card already read, and `newClient` fetches and builds in one step. `Endpoint` is the interface the
client selected and `ClientError` the failures it reports.

The client uses the first interface of the card whose protocol binding is `JSONRPC` and whose major
and minor version are `1.0`, and copies the tenant of that interface into every request,
omitting it when the interface has no tenant. It reports a card it cannot fetch, a card with no
interface it can speak and a card it cannot decode as distinct errors, and it refuses a streaming
call on a card that does not declare streaming without opening a connection.

`sendMessage` sends a message and returns the task the agent created or the direct message it
answered. It waits for a terminal or interrupted state unless the configuration asks to return
immediately, and returns a server error with its code and detail. `sendStreamingMessage` and
`subscribeToTask` read a server-sent event stream and hand every event to a caller-supplied
callback in order; the parser reassembles an event split across chunks and reads several events
that arrive in one chunk. `getTask` takes an optional history length, `listTasks` takes the filter
and the page of the request, and `cancelTask` returns the task the server answers with.

The client reports five distinct failures, so a caller can tell a network fault from a refused
task: a failure to reach the server, an HTTP status other than a success, an answer it cannot
decode, a JSON-RPC error and a truncated event stream.

### The server

`newServer` builds a `Server` from a `ServerConfig`, which holds the agent card, the JSON-RPC path
and the body bound `serverMaxRequestBytes` (1 048 576 bytes by default). `serverApplication` is the
WAI application. `AgentHandler` is the function the server calls once per incoming message, in a
thread of its own, with the task, the message, an `AgentJob` to publish status and artifact
updates and observe a cancellation, and it answers with an `AgentOutcome`.

The application answers `GET /.well-known/agent-card.json` with the card as `application/json`, an
`ETag` derived from the card's version and a `Cache-Control` max age of 3600 seconds, and answers
304 with no body when the request carries that `ETag` in `If-None-Match`. It answers a method other
than `GET` on that path with 405. It answers a `POST` to its JSON-RPC path as a JSON-RPC 2.0
endpoint: the six core methods are dispatched, the four push notification methods answer `-32003`,
an unknown task answers `-32001`, undecodable parameters `-32602`, an unknown method `-32601` and a
document that is not a JSON-RPC 2.0 request `-32600`. A body that is not JSON gives `-32700`; every
JSON-RPC error is an HTTP 200 answer holding the error object and the identifier of the call, or
null when it could not be read. A body above the bound is answered with 413 and is not processed.
Another path gives 404 and another method on the JSON-RPC path gives 405.

The server owns every state transition and every write to the task store. It creates a task in
`TASK_STATE_SUBMITTED`, moves it to `TASK_STATE_WORKING` before the handler runs, appends the
incoming message and every message the handler publishes to the history in order, and stops at the
first terminal state. A message that names an unknown task gives `-32001`, a message whose context
identifier disagrees with its task gives `-32602`, a message for a terminal task gives `-32004`, a
message naming only a context identifier opens a new task in that context, and a message naming a
task continues it, from an interrupted state back to `TASK_STATE_WORKING`. An exception escaping
the handler ends the task in `TASK_STATE_FAILED` with a status message rather than failing the
call.

A send that does not ask to return immediately waits for a terminal or interrupted state and
answers with the task as it then is; with `returnImmediately` it answers as soon as the task exists
and the handler continues in the background. The flag has no effect on a direct answer. A
streaming send and a subscription answer with `text/event-stream`, each event a `data:` field
holding one JSON-RPC answer. The stream of a send begins with the task, or with the single message
of a direct answer, and closes at the terminal state; a subscription begins with the current task
and closes at the first terminal state. Several subscribers of one task each receive every event
in the same order, and closing one does not affect another. A subscription to an unknown task gives
`-32001` and to a terminal task `-32004`, both as a JSON answer and not as a stream.

`CancelTask` moves a submitted or working task to `TASK_STATE_CANCELED`, publishes that status to
its subscribers and makes the cancellation visible to the handler; a terminal task, including one
already canceled, gives `-32002` and an unknown task `-32001`. `ListTasks` filters on the context
identifier, the state and the status timestamp (at or after the given time), sorts from the most
recent status timestamp to the oldest, and takes a page size between 1 and 100, defaulting to 50. A
page size outside that range or a token the server did not issue gives `-32602`. The answer always
carries `nextPageToken`, empty on the last page, and `totalSize`, the number of tasks that match
before paging. Without `includeArtifacts` the `artifacts` member is absent rather than empty; a
history length of 0 omits `history`, a length of N keeps the last N messages and an absent length
keeps all of them. `trimTask` applies the same trimming to a task.

The server refuses an operation whose capability the card does not declare:
`SendStreamingMessage` and `SubscribeToTask` give `-32004` when streaming is false or absent, the
four push notification methods give `-32003` when push notifications are false or absent, and
`GetExtendedAgentCard` gives `-32004` when the extended agent card is false or absent and `-32007`
when it is declared but none is configured. A request must also name, in its `A2A-Extensions`
header, every extension the card declares with `required` true, or it gives `-32008`; the header is
a comma-separated list of URIs and the spaces around a URI are ignored. These checks run before the
handler is called, so a refused call creates no task.

### The task store

`TaskStore` is a record of operations over `IO`: put a task, inserting it or replacing the task of
the same identifier; get a task by identifier; list a page of tasks through a `TaskFilter`; and
delete a task. A listing returns the matching tasks from the most recently updated to the oldest,
the total number that match before paging and a `TaskPage` with a token for the next page, or the
empty text on the last page. The token is a cursor that names the last task of the previous page,
so a task written between two pages does not shift the second page. `TaskStoreError` reports a page
size outside 1 to 100 and a token the store did not issue.

`newMemoryTaskStore` holds its tasks in memory only. It implements the same interface over a
`TVar` of a map, which is enough for tests and for a single process; another store can keep the
same pagination elsewhere.

## Chat models

The chat-model layer turns messages into a chat message, streams the answer chunk by chunk,
caches repeated calls, rate-limits the provider, binds tools and parses structured output. It is a
port of the chat-model layer of `langchain-core`, following `langchain_core.language_models`,
`langchain_core.outputs`, `langchain_core.caches`, `langchain_core.globals` and
`langchain_core.rate_limiters`. It lives in fifteen modules under `LangChain.Core`:

- `LangChain.Core.Outputs.Generation`: the `Generation` with its text, generation info and type
  marker, the `GenerationChunk`, `mergeGenerationInfo` and the `Semigroup` instance.
- `LangChain.Core.Outputs.ChatGeneration`: the `ChatGeneration`, the `chatGeneration` smart
  constructor, the `ChatGenerationChunk`, `addChatGenerationChunk` and `mergeChatGenerationChunks`.
- `LangChain.Core.Outputs.ChatResult`: the `ChatResult` and the `GenerationValue` sum.
- `LangChain.Core.Outputs.LLMResult`: the `LLMResult` and `flattenLLMResult`.
- `LangChain.Core.Outputs.RunInfo`: the `RunInfo` and `runInfoRunId`.
- `LangChain.Core.Outputs`: the umbrella that re-exports the five output modules.
- `LangChain.Core.LanguageModels.Base`: the `BaseLanguageModel`, `defaultBufferOptions` and token
  counting.
- `LangChain.Core.LanguageModels.ChatModels`: the `ModelInput`, `CallOptions`, `GenerateRequest`
  and `ChatModel` records, `defaultChatModel`, `simpleChatModel` and `newChatModel`, invoking,
  batching, streaming, the callbacks, the streaming switch, the output version and tool binding.
- `LangChain.Core.LanguageModels.Structured`: `withStructuredOutput`, the `StructuredRaw` result
  and the tool-call strategy.
- `LangChain.Core.LanguageModels.ModelProfile`: the `ModelProfile` map, its declared keys, the
  typed accessors and the unknown-key warning.
- `LangChain.Core.LanguageModels.Fake`: the fake chat models for tests.
- `LangChain.Core.LanguageModels`: the umbrella that re-exports `Base`, `ChatModels`, `Structured`,
  `ModelProfile` and `Fake`.
- `LangChain.Core.Caches`: the `Cache` record, `CacheSetting`, `CacheError` and the in-memory cache.
- `LangChain.Core.Globals`: the process-wide cache, verbose and debug settings.
- `LangChain.Core.RateLimiters`: the `RateLimiter`, `MonotonicClock`, `systemClock`,
  `RateLimiterOptions` and the in-memory token bucket.

### A model and its input

A `ChatModel` is defined by one required generation operation and one optional stream operation.
It also carries the text name of its type, a map of identifying parameters and the settings a call
reads: the cache setting, an optional rate limiter, the streaming switch, the output version and an
optional model profile. `defaultChatModel` fills the defaults and `simpleChatModel` builds a model
from operations; `newChatModel` reads `LC_OUTPUT_VERSION` and emits the profile warning. A model
without a stream operation stays usable: streaming reports that it is unavailable and falls back to
one chunk built from the generated result.

`ModelInput` is a text, a list of messages or a list of message-like values; a text becomes one
human message. `CallOptions` carries the run configuration, the stop words, the call parameters and
the call tools and tool choice, and `GenerateRequest` is the request the generation operation
receives.

### Invoking and batching

`invokeChatModel` runs one call and returns the first candidate message, and
`generatePromptChatModel` is the prompt-taking variant. `generateChatModel` runs the call: it
formats the messages, opens one run per prompt, calls `onChatModelStart`, calls the provider and
closes each run with `llmEnd`, then combines the provider outputs. `batchChatModel` runs one call
per input, keeps the input order, reports each run with a batch size of one and returns one message
per input. Stop words cut the output at the first occurrence of any of them. The library does not
compute token usage: the usage metadata of a returned message is the one the provider put there.

### Streaming

`streamChatModel` yields the message chunks of one input. When the model supplies a stream
operation and streaming is allowed, it yields one message chunk per model chunk, gives every chunk
an identifier, copies each chunk's generation info into the response metadata and reports every
chunk through `llmNewToken`. The identifier is the provider identifier when the provider assigns
one and one derived from the run otherwise. When the model marked no last chunk, the library
appends a final empty chunk marked as the last chunk. Without a stream operation, or when streaming
is disabled for the call, the streaming call yields exactly one chunk holding the result of the
non-streaming call. A stream that produced no chunk fails with `NoGenerationChunks`, a fallback
generation that is not an assistant message fails with `StreamChunkNotAssistant`, and a failure
during streaming reports the chunks received so far through `llmError` and is raised.

### Streaming switch

`StreamingSwitch` has three settings: always use the stream operation when the model has one, never
use it, and use it only when neither the call nor the model carries tools. `shouldStream` applies
the switch. A disabled streaming call is served by the generation operation, and an invocation uses
the stream operation only when the call asks for streaming and the switch allows it.

### Output version

The output version of message content is either the provider version or the standard version. With
the provider version the content stays as the provider wrote it. With the standard version every
generated message has its content replaced by its standard content blocks and its response
metadata records `output_version = v1`. In a streamed answer, a content block without an index
receives one that increases each time the block type changes. `outputVersionOf` resolves the
version of a model from `LC_OUTPUT_VERSION` when it is set and from the provider version otherwise.
`formatForTracing` converts a data image or file block to the OpenAI form and adds a `type` key to
a block that has a single key and no type.

### Callbacks

A call reports `onChatModelStart`, one `llmNewToken` per streamed chunk, `llmEnd` and `llmError`.
The start event carries a description of the model, the messages of each prompt, the invocation
parameters and the call options; the end event carries an `LLMResult` with one generation list per
prompt; the error event carries the failure and the generations received so far. Every run carries
the identifier and the parent identifier of the configuration, the tags and metadata of the
configuration and of the model, and its batch size is one. The messages reported at the start have
their data image and file blocks converted to the OpenAI form, and a block with a single key and no
type gains a `type` key.

### Binding tools

`bindTools` binds a list of tool definitions and a tool choice to a model and returns a model of
the same interface that passes both to the provider on every call. The bound tools and choice are
also part of the cache key, so calls bound to different tools never share a cached answer. A tool
definition is a tool, a JSON schema or a declared function in the sense of
`a2a-langgraph-core-tools`. The `ToolChoice` is
one of let the model choose, require any tool, require no tool, or require one named tool. Binding
changes neither the messages nor the result types. A model that does not implement binding raises
`BindToolsNotImplemented` and stays usable for calls without tools; asked for structured output,
it fails with `with_structured_output is not implemented for this model.`.

### Structured output

`withStructuredOutput` takes a JSON schema and options and returns a callable that asks the model
for a value matching the schema. It names three strategies: a tool call, JSON mode and JSON schema.
The base implementation implements the tool-call strategy by binding the schema as one tool and
requiring a tool call, and refuses a strategy the model does not offer with an error that names the
strategy. The options say whether the raw message is returned. Without it the result is the
argument object of the first tool call whose name is the schema name, and nothing when the model
made no such call; arguments that are not valid JSON fail the call. With it the result is a
`StructuredRaw` holding the raw message, the parsed value or nothing, and the parsing failure or
nothing. A refusal of the model fails the call with `ModelRefusalError` without the raw message and
appears as the parsing failure with it, even when a tool call is present. The JSON mode and JSON
schema strategies are refused unless the model lists them and supplies `chatModelStructuredCall`.
`chatModelRunnable` exposes the model as a runnable over `ModelInput`, and the structured wrapper is
built with `runnableLambda`.

### Result types

A `Generation` carries the text a model produces, its generation info and a type marker, and a
`GenerationChunk` is the same value for one chunk of a stream. A `ChatGeneration` is a generation
whose text is a chat message, and a `ChatGenerationChunk` holds a message chunk. A `ChatResult` is
one call's list of chat generations with optional provider output; an `LLMResult` is one list of
candidates per prompt with optional provider output, optional run infos and a flatten operation; a
`RunInfo` carries a run identifier. The text of a chat generation is the text of its message. Two
results compare equal by their generations and their provider output, ignoring run info.
`flattenLLMResult` produces one result per prompt and keeps token usage only on the first; the other
results have an empty token usage when there was a provider output. A batch's provider output is
the combination of the provider outputs of its prompts, and the default combination is an empty
object. `GenerationValue` is either a generation or a chat generation.

### Concatenating chunks

`mergeGenerationInfo` follows the merge rules of `a2a-langgraph-core-messages`: an absent key is
taken from the other side, two texts concatenate, two integers add and any other key takes the
right value. Two generation chunks concatenate their texts and merge their generation info, and two
chat generation chunks concatenate their messages the same way. `mergeChatGenerationChunks` gives
nothing for an empty list, the chunk itself for one and the left-to-right concatenation for many.

### Token counting

`getNumTokens` counts a text by the length of its token identifier list, and
`getNumTokensFromMessages` sums the buffered form of each message; tool schemas are accepted and
ignored. Both use the token encoder the caller supplies. With no encoder, counting fails with
`No token encoder is configured for this model.` because the Python fallback uses the GPT-2
tokenizer of `transformers`, which is not a dependency of the library.

### Caching

A `Cache` looks a response up by a prompt text and a model-configuration text, updates the
generations for that pair and clears its entries; a miss answers nothing. `newInMemoryCache` starts
empty, accepts an optional maximum number of entries, fails with `maxsize must be greater than 0`
for a maximum of zero or less and removes the oldest insertion when a write would exceed the
maximum. A write of an existing pair replaces its value without moving it, and a write of a new
pair appends it. `CacheSetting` is one of disabled, the global cache, the global setting when
unset, or a cache the caller supplied. A call looks its response up before calling the model and
writes the generated candidates back after a successful call. A setting of the global cache with
no global cache fails with an error saying the call was asked to cache but found no cache. The key
is the JSON dump of the messages with their identifiers removed and the model-configuration text of
the sorted invocation parameters, without the rate limiter and the other non-serializable settings.
A cache hit sets the total token cost to zero and consumes no rate-limiter token. A cached plain
generation becomes a chat generation whose message holds its text.

### Global settings

`LangChain.Core.Globals` keeps one process-wide response cache, one verbose flag and one debug
flag. `setLlmCache` and `getLlmCache` read and write the cache; setting it to nothing disables the
global cache. `setVerbose` and `getVerbose`, and `setDebug` and `getDebug`, do the same for the two
flags.

### Rate limiter

A `RateLimiter` has an acquire operation that takes a blocking flag and answers whether a token was
taken. `newInMemoryRateLimiter` and `newInMemoryRateLimiterWith` build a token bucket from
`RateLimiterOptions`: it starts empty, adds `requests_per_second` tokens per second, caps the
bucket at `max_bucket_size`, which must be at least one token, and consumes one token per request.
The bucket starts counting at the first acquire, so a fresh limiter does not start full. A
non-blocking acquire answers at once; a blocking acquire waits and retries every
`check_every_n_seconds` until a token is available. The bucket is safe to use from several threads
and reads time from a `MonotonicClock`; `systemClock` is the real one. A model call acquires one
token after the cache lookup and before calling the model, so a cache hit consumes no token.

### Model profile

A model may carry a `ModelProfile`, a map of optional capabilities: the model name, status, release
and update dates and open-weight flag; the maximum input and output tokens; the text, image, PDF,
audio and video inputs and outputs; the support of an image or a PDF in a tool message; tool
calling, tool choice and structured tool-call streaming; reasoning output, its effort levels and
default effort; mid-conversation system messages and tools; structured output; attachments; and the
temperature parameter. Every field is optional, and a key the library does not declare is kept as
data. `modelProfileUnknownKeys` lists the unrecognised keys and `modelProfileWarning` writes one
warning that names them in sorted order and says to consider upgrading langchain-core; a profile
with only declared keys, or an empty profile, warns nothing. The `profile*` accessors read the
typed fields.

### Fake models

`LangChain.Core.LanguageModels.Fake` provides the fake chat models. A fake model consumes a list of
responses in order and wraps back to the first after the last. It accepts an optional delay before
each streamed piece and an optional index of a streamed piece at which the call fails; the failure
is raised after the pieces before that index were delivered. The streaming fake splits a response
into pieces and marks the
last piece as the last chunk. The fake models need no network, provider client or tokenizer.

## Callbacks and run configuration

The callback layer ports the callback, configuration, retry, root-listener and agent-record parts of
`langchain-core` 1.8.6 that the graph engine and its tests use. It reports the progress of a run to
handlers, carries the configuration of a call, merges and patches that configuration, retries a
failing call, and supplies the console, file and fake pieces around them. It lives in twelve modules
under `LangChain.Core`:

- `LangChain.Core.Callbacks`: the umbrella that re-exports the public names of the layer.
- `LangChain.Core.Callbacks.Base`: the run identifier, the event vocabulary, the handler interface,
  the callback manager record, its errors and the retry state.
- `LangChain.Core.Callbacks.Manager`: the manager operations, the run manager and the dispatchers.
- `LangChain.Core.Callbacks.Config`: the run configuration, its defaults, its ensure, merge and patch
  rules and the function that receives it.
- `LangChain.Core.Callbacks.Retry`: the retry settings, the exponential wait and the retrying calls.
- `LangChain.Core.Callbacks.RootListeners`: the tracer that reports the root run of a call.
- `LangChain.Core.Callbacks.StdOut` and `LangChain.Core.Callbacks.StreamingStdOut`: the console
  handlers.
- `LangChain.Core.Callbacks.File`: the file handler.
- `LangChain.Core.Callbacks.Input`: the colour and print helpers.
- `LangChain.Core.Callbacks.Agents`: the agent action, step and finish records.
- `LangChain.Core.Callbacks.FakeModels`: the fake chat models used by the tests.

`LangChain.Core.Utils.Input` and `LangChain.Core.Agents` re-export the names the messages and
serialization changes expect.

### The event vocabulary

A `RunId` is the text identifier of one run. Every callback event carries an `EventMeta`: the
identifier of the run, the identifier of its parent run when there is one, the tags and the
metadata. The events are the chat model start, the LLM start, the new token, the model end, the
model error, the chain start, the chain end, the chain error, the tool start, the tool end, the tool
error, the retriever start, the retriever end, the retriever error, the retry, the arbitrary text,
the agent action, the agent finish and the custom event.

A chat model start carries the serialized model and one list of messages per call; a chain start
carries the serialized chain and the inputs; a chain end carries the outputs; a tool start carries
the serialized tool, the input as text and the input as data; a tool end carries the output; a
retriever start carries the serialized retriever and the query; a retry carries the attempt number,
the last failure and the delay before the next attempt; a custom event carries a name and free-form
data. The start events, the new-token event, the model end and model error events, the custom event
and the tool start event also carry the tags and the metadata of the run.

### Handlers and their failures

A `CallbackHandler` has a name, a `HandlerIgnore` record, a flag that says whether its failure must
reach the caller, and the function that receives an event. `HandlerIgnore` declares that the handler
ignores models, chat models, chains, agents, retrievers, retries or custom events, and an event of an
ignored class is never delivered to that handler. `noopHandler` accepts every event without acting, and a chat model
start reaches it as an unimplemented event.

A handler that raises does not stop the run. Its failure is written to the manager's log and every
other handler still receives the event; only a handler whose raise flag is set sends its failure to
the caller. A handler that does not implement chat model start receives the equivalent LLM start
instead, with each batch of messages rendered as one prompt string, so a batch holding
`HumanMessage("hello")` becomes the prompt `Human: hello`. The other events have no fallback: a
missing implementation is reported and skipped.

### The callback manager

A `CallbackManager` keeps its handlers and its inheritable handlers in two separate lists, next to a
parent run identifier, tags and inheritable tags, metadata and inheritable metadata, and the log
sink for handler failures. Adding a handler appends it to the handler list and, when inheritance is
asked, to the inheritable list. Removing a handler removes it from both lists and succeeds when it
is in only one. Setting the handlers replaces both lists.

Adding tags moves a tag that is already present to the end and then appends the new tags, so
`["a", "b"]` followed by `["a", "c"]` gives `["b", "a", "c"]`; removing a tag removes it from both
tag lists. Adding metadata merges it per key and merges the nested `lc_versions` map one level
deeper, with the new value winning; removing a key removes it from both metadata maps.

A copy of a manager is independent of its source. Merging two managers combines the two handler
lists and the two inheritable handler lists each on its own, keeps the parent run identifier of the
first manager that has one, and combines the tags without duplicates and the metadata per key.

### Configuring a manager

A `ConfigureOptions` record carries the inheritable callbacks, local callbacks, inheritable tags,
local tags, inheritable metadata and local metadata, and `configureManager` builds a manager from
them. The inheritable callbacks are both handlers and inheritable handlers of the new manager, while
the local callbacks are handlers only; inheritable tags and metadata are inheritable and local ones
are not. A list of inheritable callbacks is copied,
so emptying the caller's list leaves the manager unchanged. When the inheritable callbacks are
already a manager, its handlers, inheritable handlers, tags, metadata and parent run identifier are
copied and the local values are added on top.

### Run managers and start events

A `RunManager` carries the identifier of its run, its parent identifier, the handlers, the
inheritable handlers, the tags, the inheritable tags, the metadata, the inheritable metadata and the
log sink. `childManager` produces the manager a called run starts from: its parent run identifier is
the run's identifier, it takes the inheritable handlers, tags and metadata of the parent, and it does
not inherit the parent's non-inheritable handlers, tags or metadata. The child manager accepts one
extra tag that is not inherited further; the retry of a call uses `retry:attempt:<n>` from attempt
`2` on.

A `StartOptions` record carries the optional run identifier of the first run, the invocation
parameters, the call options and the batch size of a start event. `onLlmStart`, `onChatModelStart`,
`onChainStart`, `onToolStart` and `onRetrieverStart` generate a run identifier when the caller did
not give one and return the run manager that reports the end or the error of the run. A chain start, a tool start and a retriever start return one run manager. An
LLM start and a chat model start return one run manager per prompt and per batch of messages; a
given identifier is used by the first run only and the following runs get fresh identifiers, so two
runs of one call never share an identifier. The event reporters `llmNewToken`, `llmEnd`, `llmError`,
`chainEnd`, `chainError`, `agentAction`, `agentFinish`, `toolEnd`, `toolError`, `retrieverEnd`,
`retrieverError`, `sendText` and `retryEvent` each honour the ignore flags of the handler.

### Custom events and chain groups

`onCustomEvent` on a manager and `dispatchCustomEvent` on a configuration dispatch a custom event
from inside a run to the handlers of that run. The event carries the identifier of the active run,
its tags including the inherited ones and its metadata including the inherited ones. A dispatch with
no active run fails with an error that says a parent run is required and dispatches nothing; a
dispatch refuses a keyword argument besides the name, the data and the configuration with an error
that tells the caller to put the extra value in the data. A handler that ignores custom events
receives neither.

A `GroupOptions` record carries the name and the inputs of a group, and `withChainGroup` reports
several calls as one chain run. Opening a group with a name dispatches a chain start with that name
and the given inputs and yields a `ChainGroup` whose child runs have the group run as parent. When the body returns normally and the group was not ended explicitly, the
group dispatches a chain end with the empty outputs. When the body raises and the group was not
ended, the group dispatches a chain error carrying the failure and re-raises it. An explicit end
prevents the automatic end or error from being dispatched a second time.

### The run configuration

A `RunnableConfig` carries `tags`, `metadata`, `callbacks`, `run_name`, `max_concurrency`,
`recursion_limit`, `configurable` and `run_id`, and keeps any extra key until the configuration is
ensured. `defaultRunnableConfig` has no tags, metadata, callbacks, run name or run identifier, no
maximum concurrency, the recursion limit `25` and an empty configurable map. The callbacks are
none, a list of handlers or a callback manager.

`ensureConfig` fills the missing keys with the defaults, copies the tags, metadata, callbacks and
configurable map instead of sharing them with the input, folds every key outside the eight into
`configurable`, and leaves the input unchanged. A configurable key named `model` or `checkpoint_ns`
whose value is text is also copied into the metadata under the same name when the metadata does not
already hold that key.

`mergeConfigs` merges configurations from left to right. Tags become a sorted list without
duplicates; metadata merges per key with the later value winning, except the nested `lc_versions`
map, which merges one level deeper so the versions of several packages coexist; `configurable`
merges per key with the later value winning. Two callback lists concatenate, a list and a manager
add the list to a copy of the manager as inheritable handlers, and two managers merge. A recursion
limit equal to the default `25` does not replace a limit already present, while any other limit
replaces it. The other keys keep the later value when it is set and the earlier one otherwise, and
neither input changes.

`patchConfig` applies a `ConfigPatch` to an existing configuration: a field left absent keeps its
value, replacing the callbacks also removes the run name and the run identifier because they belong
to the run the old callbacks observed, and configurable values merge per key with the patch winning.
`configCallbackManager`, `configRunId`, `configurableValue`, `configRecursionLimit` and
`configsForBatch` read the manager, the run identifier, a configurable value, the recursion limit
and the per-input configurations of a batch.

### The configuration of a function

`callWithConfig` gives the configuration of a run to a function that asks for it. A function that
takes a configuration receives the configuration of its call with the callback manager of the call's
own run as its callbacks, so a custom event or a nested call it makes belongs to that run and not to
its parent. A function that takes a run manager receives the run manager of the call, and a function
that takes neither is called with its input alone. The library keeps no global, thread-local or
ambient current configuration: a nested call receives its parent's configuration as an explicit
value, and no function reads a configuration from the environment.

### Retrying a call

`retryCall` retries a call that fails. A `RetrySettings` names the failure types to retry or a
predicate over the failure, the maximum number of attempts, whose default is `3`, the switch for the
exponential wait, whose default is on, and the `ExponentialJitter` initial wait, maximum wait, base
and jitter of that wait. A failure the retry does not accept reaches the caller after the first attempt. A failure it
accepts is retried until an attempt succeeds or the maximum is reached, and then the last failure
reaches the caller. The wait before attempt `n`, counted from `1`, is the exponential wait of the
call with jitter added when it is on; `retryDelayFor` returns that wait. From the second attempt on,
the call carries the extra tag `retry:attempt:<n>`.

`retryBatch` retries only the inputs that failed, keeps the results in input order and runs an input
that succeeded only once. Streaming and transformation are not retried.

### Root listeners

`rootListenersTracer` builds a tracer from a `RootListeners` record holding one start listener, one
end listener and one error listener. The start listener is called once, when the first run is
created, with that run and the configuration of the call. The end listener is called once when the
root run ends without an error and the error listener once when it ends with an error; a run that is
not the root run calls none of the three. A listener that takes a configuration receives the
configuration of the call, and a listener that takes only the run receives the run alone.

### Console and file handlers

`stdOutHandler` prints the progress of a run to standard output. A chain start prints a blank line
and a bold line `> Entering new <name> chain...`, where the name is the name given with the event,
else the name of the serialized chain, else the last element of its identifier, else `<unknown>`. A
chain end prints `> Finished chain.`, and the handler also prints the log of an agent action and an
agent finish and the output of a tool end with its observation prefix before it and its LLM prefix
after it when those are given. It accepts a colour, overridden per call. `streamingStdOutHandler`
writes each new token to standard output and flushes after each token.

`fileHandler` and `FileCallbackHandler` write the same progress messages as the console handler to a
file, without the colour codes. The file is opened when the handler is created, in the mode the
caller gives, append by default, and with UTF-8 encoding, and it is closed when the handler is
closed or used as the body of a context; `withFileHandler` wraps that use. Writing after the file
was closed fails with an error that says the file is not open.

### Colours and printing

`getColorMapping` maps item names to the five colours `blue`, `yellow`, `pink`, `green` and `red` in
that order and repeats from `blue` for a sixth item; a colour passed as excluded is skipped, and
excluding all five fails with an error that says no colour is available. `getColoredText` wraps a
text in the escape sequence of its colour and in bold, `getBoldedText` wraps a text in the bold
escape sequence, and `printText` writes a text to the given output or to standard output with the
requested colour and end text and flushes when the output is a file.

### Agent records

`AgentAction` carries the tool name, the tool input as text or data, and a log;
`AgentActionMessageLog` adds the messages that produced it; `AgentStep` carries an action and its
observation; `AgentFinish` carries a map of return values and a log. Each record declares whether it
is serializable and its namespace, so the serialization layer can write and read it; an agent action
and an agent finish declare the namespace `["langchain", "schema", "agent"]` and their types
`AgentAction` and `AgentFinish`.

`actionToMessages` returns the message log of a message-log action and, for a plain action, one AI
message holding its log. `observationToMessages` returns, for a plain action, a human message holding
the observation as text with a non-text observation rendered as JSON, and for a message-log action a
function message named after the tool. `finishToMessages` returns one AI message holding the log of
an agent finish.

### The fake models

`LangChain.Core.Callbacks.FakeModels` is public test support for the rest of the changes. It
exposes `FakeMessagesListModel`, `FakeListModel`, `FakeChatModel`, `GenericFakeChatModel` and
`ParrotFakeChatModel`, each with its constructor. A message-list model returns the messages of its
list in order and cycles back to the first after the last. A string-list model does the same for its strings, streams the characters of its next string
one chunk at a time and marks the last chunk as the last position; it fails with its own error when
its configured chunk number is reached, and its batch keeps the input order and runs its inputs
without concurrency. A simple model always answers `fake response` and names itself
`fake-chat-model`. A generic model takes an iterator of messages or strings, returns the next one,
and streams an AI message by splitting its content on whitespace while keeping the whitespace and
reporting each piece through the run manager's new-token event. A parrot model returns the last
message it receives and fails with an error that says the message list cannot be empty when it
receives none.

## Tracers

The tracer layer ports the tracer parts of `langchain-core` 1.8.6 that the graph engine and its tests
use. A tracer records the progress of a run for later inspection and reporting. It observes the same
events as the handlers — the chat model start, the LLM start, the new token, the model end, the model
error, the chain start, the chain end, the tool start and the tool end — but instead of acting on them
it stores them as run records, collects the runs of a call, prints them, scores an evaluation and
adapts a tracer to a callback manager. It lives in ten modules under `LangChain.Core.Tracers`:

- `LangChain.Core.Tracers`: the umbrella that re-exports the public names of the layer.
- `LangChain.Core.Tracers.Schemas`: the data model of the layer. The run schema records the run
  identifier, the child run identifier, the tags and metadata of a run, and the tracer context
  carries the run identifiers and the tags and metadata that a tracer needs to report its events.
- `LangChain.Core.Tracers.Context`: the tracer context. It carries the run identifiers and the tags
  and metadata that a tracer needs to report its events.
- `LangChain.Core.Tracers.Base`: the tracer interface and its base implementation. A tracer declares
  the events it reports, and the base tracer opens and closes runs through the core, creating and
  completing runs, and reports token and retry events.
- `LangChain.Core.Tracers.RunCollector`: the run-collector tracer. It collects the runs of a graph
  into a list, keyed by their run identifier.
- `LangChain.Core.Tracers.StdOut`: the standard output tracer. It prints the name of each run and
  the child runs of an agent to standard output.
- `LangChain.Core.Tracers.Usage`: the token and cost usage tracer. It accumulates the input and
  output tokens and the input and output costs of the runs it observes.
- `LangChain.Core.Tracers.Exporter`: the export tracer. It serializes the runs it observes into a
  stream of JSON values.
- `LangChain.Core.Tracers.Evaluation`: the evaluation tracer. It evaluates the runs it observes
  against a set of assertions.
- `LangChain.Core.Tracers.OpenTelemetry`: the OpenTelemetry tracer. It reports the runs it observes
  as OpenTelemetry spans.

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

## LangChain Chat Model Streaming

The `LangChain.Core.LanguageModels.Stream` module provides an event-driven streaming
model for chat interactions. It defines the event types, finish fields, the
stream handling logic, compatibility bridging, and gateway configuration
support. The API is designed to emulate the behaviour of the upstream
Python library while maintaining type safety and a consistent public
interface.

*Modules and main concepts*:
- `LangChain.Core.LanguageModels.Stream.Types`: defines `StreamEvent` and event
  payloads.
- `LangChain.Core.LanguageModels.Stream.Finish`: defines finish-related
  structures and normalisation logic.
- `LangChain.Core.LanguageModels.Stream`: re-exports submodules and
  exposes the top‑level streaming functionality.
- `LangChain.Core.LanguageModels.Stream.Bridge`: provides
  compatibility logic for providers that only expose a chunk stream.
- `LangChain.Core.LanguageModels.Stream.Gateway`: configures a request
  gateway, key resolution, and metadata handling.

### Example

```haskell
import LangChain.Core.LanguageModels.Stream (streamChatModelEvents)

manager <- newManager defaultManagerSettings
chatModel <- buildChatModel "gpt-4"
stream <- streamChatModelEvents manager chatModel input options
```

(An example with actual types omitted for brevity.)

## Streaming a graph run

A graph run can be streamed to its caller as typed parts, protocol events and projections. The
layer is a port of `langgraph/stream` and of the tool-call stream of `langgraph/prebuilt`. It lives
in nine modules:

- `LangGraph.Stream.Source`: the pull `Stream`, `streamOfList` and `streamTee`.
- `LangGraph.Stream.Types`: `Namespace`, `StreamPart`, `PartPayload`, `MessageChunk`, the task,
  debug and tool-call payloads, and the protocol event with `convertToProtocolEvent` and
  `protocolEventJSON`.
- `LangGraph.Stream.Channel`: the single-consumer `StreamChannel`.
- `LangGraph.Stream.Mux`: the multiplexer, the transformer record and the projections.
- `LangGraph.Stream.Transformers`: the built-in projections.
- `LangGraph.Stream.Lifecycle`: the lifecycle and subgraph transformers and the subgraph handles.
- `LangGraph.Stream.Run`: the run stream, `interleave` and abort.
- `LangGraph.Stream`: the umbrella that re-exports the stream modules.
- `LangGraph.Prebuilt.ToolCall`: the tool-call handle and its transformer.

### Stream modes and parts

A run streams in the eight modes of `LangGraph.Types.StreamMode`: `values`, `updates`, `messages`,
`custom`, `checkpoints`, `tasks`, `debug` and `tools`. A `StreamPart` carries its mode, its
namespace and its payload; a `values` part also carries the interrupts of its step. Parts arrive in
the order the graph produced them, for one mode or for several.

A protocol event wraps a part: its type is `event`, its method is the mode name, and its parameters
hold the namespace as a list of text segments, a timestamp in milliseconds since the epoch, the
payload, and the interrupt list for a `values` event. The root multiplexer numbers every event with
a sequence number that starts at `1` and strictly increases; a child multiplexer assigns none.
Order events by the sequence number, never by the timestamp, which can go backwards. A push onto a
named channel also produces an event, whose method is the channel name for a native projection and
`custom:<name>` otherwise.

### Projections

Each projection captures only the parts of its own mode at the run's own scope and leaves the
parts of deeper subgraphs out; none of them removes its parts from the main event log.

- `values`: whole-state snapshots. It also records whether the run was interrupted and the
  interrupt payloads it saw.
- `updates`: one node-name-to-update map per node.
- `custom`: the payloads written with the stream writer, of any type.
- `checkpoints`: the state-snapshot format (`config`, `metadata`, `values`, `next`,
  `parent_config`, `tasks`). It is empty when the graph has no checkpointer.
- `debug`: step envelopes with a `step`, a `timestamp`, a `type` among `checkpoint`, `task` and
  `task_result`, and the matching payload.
- `tasks`: task start payloads (`id`, `name`, `input`, `triggers`) and task result payloads (`id`,
  `name`, `error`, `interrupts`, `result`).
- `messages`: one `MessageStream` handle per LLM call, pushed as soon as the message starts. A
  handle holds the optional identifier and node name, the chunks, the text deltas, the final output
  and the terminal error. Chunks are routed by run identifier, so two concurrent calls keep two
  handles; a `tool`-role message creates no handle, and a finalized message returned by a node gives
  a handle that is already complete. A failed run fails every open handle.

The modes requested from the graph are the union of the modes the registered transformers declare.
The default run registers `values`, `messages`, `lifecycle` and `subgraphs`, which together request
`values`, `messages` and `tasks`. A mode whose transformer is not registered is not requested, and
its projection does not exist.

### The stream channel

A `StreamChannel` accepts exactly one subscriber; a second subscription fails with an error that
names the channel. A push before the subscriber exists is dropped, and an item is not kept after it
is consumed. A closed channel ends its stream; a failed channel delivers the items already queued
and then raises its error. A push onto a closed or failed channel fails. `channelTee` fans a channel
out into a number of independent branches that each receive every item; fewer than one branch fails.

### The multiplexer

Transformers are registered in a deterministic order, and every event goes through all of them in
that order. Those flagged `before_builtins` come first, and the supplied order is kept within each
lane. Two transformers that contribute the same projection key are rejected with an error that names
the key and both owners. A transformer that rejects an event only removes it from the main log: the
transformers after it still see it, and the side effects already produced stay.

Closing calls every finalizer, closes every projection and the main log, and re-raises the first
finalizer error afterwards. Failing calls every fail hook, fails every projection and the main log,
and goes on when a hook itself fails.

### The run stream

A run stream gives read access to its projections, its extensions and its raw event log. `runOutput`,
`runInterrupted` and `runInterrupts` drive the run to completion and raise its error when it ended
with one; they follow the `values` events at the run's own scope even when no `values` projection is
registered. Asking for a projection that is not registered fails with an error that lists the
registered names. `runAbort` is idempotent, closes the source and the multiplexer, and is what
leaving the run's scope does. An error comes out of every path: the output, a projection and the raw
log.

`interleave` merges projections of one element type in the strict order their items were pushed,
not in round-robin order, and each item carries the name of its projection. It subscribes the named
channels, releases them when it ends or raises, fails on a name that has no projection, and raises
the error of a failed channel after the items already available.

### Subgraphs and lifecycle

The `subgraphs` projection yields a handle for each subgraph, discovered from the first `tasks`
event of a namespace one level below the run's scope. A handle carries its path, an optional graph
name, an optional trigger call identifier and a status among `started`, `completed`, `failed`,
`interrupted` and `drained`. A direct child appears on the parent's projection, and a grandchild on
the child handle's own projection. The parent's task result sets the terminal status. Finalizing
completes the handles still open; failing sets `interrupted` for a graph interrupt, `drained` for a
drained run and `failed` with the error text otherwise. A child needs a multiplexer built from
transformer factories: with pre-built transformer values `muxMakeChild` fails with
`ChildMuxNeedsFactories`, and the subgraph transformer emits no handle for the namespace.

The `lifecycle` projection yields one payload per subgraph event: the event, the namespace, an
optional graph name, trigger call identifier, cause and error text. `started` is emitted once per
namespace strictly below the run's scope, at every depth, only when the last segment carries a task
identifier. A terminal payload is emitted once per tracked namespace; interrupts win over an error.
The `tasks` events that drive this inference are removed from the main event log.

### The tool-call stream

`LangGraph.Prebuilt.ToolCall` gives one `ToolCallStream` per tool call, built from `tools` events.
A handle holds the call identifier, the tool name, the optional input, a stream of output deltas,
the terminal output, the terminal error and a completion flag. `tool-started` pushes the handle,
`tool-output-delta` appends to the handle of its identifier, `tool-finished` sets the output and
completes it, and `tool-error` sets the error text and completes it. A tool message output, or its
serialized constructor form, is unwrapped to the message content. The transformer projects only the
events at its own scope, passes `tools` events through to the main log, completes open handles with
an empty output on a normal end and fails them on a failure.

### Writing a transformer

A transformer declares the modes it consumes, whether it runs before the built-ins, and whether its
projection keys are native. It supplies an initial projection of named channels, a process step that
returns whether to keep the event, an optional finalizer and an optional fail hook, and it receives
the owning multiplexer at registration. A native key is readable as a direct accessor of the run and
through the extensions map, including a key contributed from outside the library.

### The consumer's pace

Every projection is a pull stream advanced in `IO`, and no background thread is created. The graph
advances only when a consumer asks for the next item, and one advance pulls at most one part. A
projection with no subscriber accumulates nothing, and a consumer that reads one item at a time
leaves at most one item buffered. A consumer that stops reading stops the graph for the projections
it alone drives. With two consumers at different speeds, the faster one advances the graph and the
slower one's subscribed channel keeps the items it has not read; closing or aborting the run
releases every buffer. A slow consumer paces the run and loses nothing it subscribed to.

## Event Streams and Run Logs

`LangChain.Core.Tracers.Stream` lets a caller watch a run while it executes, in two forms. Both
return a pull stream (`Stream`): `streamNext` returns the next item, or `Nothing` once the stream
has ended, and the end is sticky. Nothing runs ahead of the reader. The Haddock documentation of
each module gives the exact signatures and guarantees.

- **Event stream**: `streamEvents` yields `StreamEvent` values for the start, the chunks and the
  end of every run of a call, in the order the call produces them. An `EventFilter` (by name,
  run type or tag) selects which runs are reported.

- **Run log stream**: `streamRunLog` yields `RunLogPatch` values, each a list of JSON patch
  operations (`LogOperation`, with `PatchOp` add, replace or remove) that build the run state
  document step by step. `streamRunLogs` yields the accumulated `RunLog` after each patch.
  `applyPatch` and `combinePatches` rebuild the state from the patches.

Both handlers are ordinary `CallbackHandler`s of `LangChain.Core.Callbacks.Base`, so a callback
manager feeds them the library's own events and logs their internal errors instead of raising
them to the caller. Both are also a `StreamingHandler`: a tap that takes a run's output stream
and returns the same chunks, observing each one as it is read. The first tap of a run emits one
`on_<type>_stream` event per chunk; a later tap passes its chunks through.

The module also provides in-memory streams (`streamOfList`, `newMemoryStream`), the handler
plumbing for attaching a stream to a run configuration (`addConfigHandler`, `configWithRunId`),
and time-ordered UUID v7 identifiers (`uuid7`, `uuid7FromNanos`, also exported by
`LangChain.Core.Utils.Uuid`). Run identifiers issued by the callback manager are UUID v7 too.

