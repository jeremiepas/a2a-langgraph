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
