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
