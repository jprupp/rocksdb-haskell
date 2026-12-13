# rocksdb-haskell-jprupp

[![Hackage][hackage-badge]][hackage]
[![CI][ci-badge]][ci]
[![License: BSD-3-Clause][license-badge]][license]

[ci]: https://github.com/jprupp/rocksdb-haskell/actions/workflows/ci.yml
[ci-badge]: https://github.com/jprupp/rocksdb-haskell/actions/workflows/ci.yml/badge.svg?branch=master
[hackage]: https://hackage.haskell.org/package/rocksdb-haskell-jprupp
[hackage-badge]: https://img.shields.io/hackage/v/rocksdb-haskell-jprupp.svg
[license]: https://github.com/jprupp/rocksdb-haskell/blob/master/LICENSE
[license-badge]: https://img.shields.io/badge/license-BSD--3--Clause-blue.svg

Haskell bindings to [RocksDB](https://rocksdb.org), an embedded key-value store:
a library, not a server, that keeps sorted keys and values in files on local
disk. Use it when SQLite's relational model is more than you need and an
in-memory map is not durable or big enough. The package on Hackage is
`rocksdb-haskell-jprupp`; the module to import is `Database.RocksDB`.

The functions follow the RocksDB C API closely, so RocksDB's own documentation
and tuning guides apply. On top of that the bindings add:

- **Scoped resources.** Databases, snapshots and iterators are freed when their
  block ends, even on an exception (`withDB`, `withSnapshot`, `withIter`).
- **Plain `IO`, strict `ByteString`s.** No monad transformers; serialize keys
  and values yourself, or use [rocksdb-query](https://github.com/jprupp/rocksdb-query).
- **No crashes in C** from misusing an iterator: the Haskell side checks first.
- **Bounded memory.** The settings that cap RocksDB's memory are fields of
  `Config`.
- **Fast bulk paths.** `iterChunk` reads many entries, and `writePacked` writes
  a large batch, in one foreign call each.

The Haskoin Bitcoin indexer, which keeps hundreds of gigabytes in RocksDB and
reads them from many threads, shaped the library. It began as a fork of
[leveldb-haskell](https://github.com/kim/leveldb-haskell) and of earlier
RocksDB bindings (see [AUTHORS](https://github.com/jprupp/rocksdb-haskell/blob/master/AUTHORS)).

Links: [API documentation](https://hackage.haskell.org/package/rocksdb-haskell-jprupp),
[changelog](https://github.com/jprupp/rocksdb-haskell/blob/master/CHANGELOG.md),
[issues](https://github.com/jprupp/rocksdb-haskell/issues).

- [Install](#install)
- [Quick start](#quick-start)
- [Concepts](#concepts)
- [Usage guide](#usage-guide)
- [Configuration](#configuration)
- [Things to watch out for](#things-to-watch-out-for)
- [Modules](#modules)
- [Development](#development)

## Install

You need the RocksDB C library and its headers (the headers too: the package's
C code and the Bloom filter binding are compiled against `rocksdb/c.h`).

```sh
sudo apt-get install librocksdb-dev    # Debian, Ubuntu
sudo dnf install rocksdb-devel         # Fedora
brew install rocksdb                   # macOS
nix-shell -p rocksdb                   # Nix
```

If the build fails with `cannot find -lrocksdb` or `rocksdb/c.h: No such file`,
RocksDB is not where the compiler looks: pass its directories with
`--extra-include-dirs` and `--extra-lib-dirs` (Cabal or Stack).

Then add `rocksdb-haskell-jprupp` to `build-depends` of your project, and
`data-default`, which gives you `def` for the default `Config`. If your Stack
snapshot lacks the package, add it to `stack.yaml`:

```yaml
extra-deps:
  - rocksdb-haskell-jprupp-2.8.1
```

With `stack --nix`, add `rocksdb` to the `nix: packages:` list.

### What is not included

No transactions (`TransactionDB`, `OptimisticTransactionDB`), TTL databases,
backups, checkpoints, `DeleteRange`, `SingleDelete` or custom comparators (keys
sort by their bytes). Merge operators cannot be written in Haskell: RocksDB
calls them from its own threads, so they are C functions. Pull requests that
add bindings are welcome.

## Quick start

```haskell
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

import Data.Default (def)
import Database.RocksDB

main :: IO ()
main = do
  let cfg = def {createIfMissing = True, bloomFilter = True}
  withDB "/tmp/example" cfg $ \db -> do
    put db "hello" "world"
    get db "hello" >>= print -- Just "world"

    -- atomic batch
    write db [Put "a" "1", Put "b" "2", Del "hello"]

    -- many keys at once
    multiGet db ["a", "b", "c"] >>= print -- [Just "1",Just "2",Nothing]

    -- every entry, in key order
    withIter db $ \it -> do
      iterFirst it
      let loop =
            iterEntry it >>= \case
              Nothing -> return ()
              Just kv -> print kv >> iterNext it >> loop
      loop
```

## Concepts

- **The `DB` handle.** `withDB` and `withDBCF` open a database, pass a `DB` to
  your function and close it when the function returns or throws. The `DB` must
  not escape that function. It is safe to use from many threads at once.
- **Keys and values** are strict `ByteString`s. RocksDB sorts keys by their
  bytes, which is the order iterators walk them in, so design keys so that
  records read together sort together (a user, then a big-endian timestamp).
- **Column families** are independent key spaces of one database, each with its
  own configuration. Functions ending in `CF` act on a given column family; the
  others act on the default one. The handles are in `columnFamilies db`, in the
  order you listed them when opening.
- **Snapshots.** `withSnapshot db f` passes `f` a `DB` that reads from a frozen
  view of the database: reads and iterators through it do not see later
  writes. Writes through it still go to the live database.
- **Errors** reported by RocksDB are thrown as `IOError` (from `userError`),
  with a message that starts with the operation, such as `put: ...` or
  `open: ...`.

## Usage guide

### Column families

```haskell
withDBCF "/tmp/example-cf" cfg [("users", cfg), ("orders", cfg)] $ \db -> do
  let [users, orders] = columnFamilies db
  putCF db users "alice" "..."
  getCF db orders "1234" >>= print
  write db [PutCF users "bob" "...", DelCF orders "1234"]
```

On an empty directory, `withDBCF` creates the database and all its column
families. On an existing database, RocksDB needs every column family that
exists to be listed. To add a new one, list it and set
`createMissingColumnFamilies = True` in the database `Config`.

### Snapshots

```haskell
withSnapshot db $ \snap -> do
  a <- get snap "a"
  b <- get snap "b" -- same point in time as "a"
  withIter snap $ \it -> iterFirst it >> iterEntry it >>= print
```

When a snapshot's lifetime does not fit a scope, use `createSnapshot` and
`releaseSnapshot`.

### Iterators

An iterator starts unpositioned. Move it with `iterFirst`, `iterLast` or
`iterSeek`, then step with `iterNext` and `iterPrev`. `iterKey`, `iterValue`
and `iterEntry` return `Nothing` once it moves past either end.

```haskell
-- every key that starts with "user:"
withIter db $ \it -> do
  iterSeek it "user:"
  let go acc =
        iterEntry it >>= \case
          Just (k, v) | "user:" `B.isPrefixOf` k -> iterNext it >> go ((k, v) : acc)
          _ -> return (reverse acc)
  users <- go []
  iterGetError it >>= mapM_ (fail . show) -- tell the end apart from an error
  return users
```

### Bounded iterators

The scan above stops when it reads a key that does not start with `user:`.
RocksDB has to find that key first, which can cost far more than the scan. A
deleted key leaves a marker until compaction drops it, and an iterator steps
over every marker on its way to the next live key. If the keys after `user:`
were a queue that has been emptied, the scan reads the marker of every job that
was ever in it.

`withIterConfig` makes an iterator that RocksDB stops at a bound, without
looking past it. The second argument is the column family, or `Nothing` for the
default one.

```haskell
withIterConfig db Nothing def {upperBound = prefixUpperBound "user:"} $ \it -> do
  iterSeek it "user:"
  let go acc =
        iterEntry it >>= \case
          Just kv -> iterNext it >> go (kv : acc)
          Nothing -> return (reverse acc)
  go []
```

`IterConfig` has four fields, all off in `def`:

| Field               | Type               | What it does                                                       |
| ------------------- | ------------------ | ------------------------------------------------------------------ |
| `upperBound`        | `Maybe ByteString` | the iterator stays below this key; the key itself is outside        |
| `lowerBound`        | `Maybe ByteString` | the iterator does not go below this key; the key itself is inside   |
| `prefixSameAsStart` | `Bool`             | the iterator stays within the prefix of the key it was sent to      |
| `totalOrderSeek`    | `Bool`             | see every key in order, in a database that has a `prefixLength`     |

Which one to use:

- **`upperBound`**, with `prefixUpperBound`, when each range gets its own
  iterator. It needs nothing from the database configuration, and the range can
  be any.
- **`prefixSameAsStart`** when one iterator is sent to many ranges, seek after
  seek: the bound moves with every `iterSeek`. It needs a `prefixLength` in the
  `Config`, each range must be a whole prefix of that length, and every key,
  sought or stored, must be at least that long (see
  [Things to watch out for](#things-to-watch-out-for)). It also lets RocksDB use
  its prefix filters to skip files.
- **`totalOrderSeek`** to walk a database that has a `prefixLength` from end to
  end. Without it, an iterator there only promises the keys that share the
  prefix of the key it was sent to.
- **`withIter`** when what follows the range is alive, or when there is no
  range. A bound costs a little to create and gains nothing there.

`createIteratorConfig` manages such an iterator by hand. It returns the iterator
with the action that destroys it, which also frees the bounds (RocksDB keeps
pointers to them while the iterator lives).

### Reading many entries in one call

`iterNext` may wait for the disk, so it is a foreign call that lets other
Haskell threads run meanwhile: the thread gives up its capability and must get
one back. A scan by single steps pays this for every entry, and under load it
waits each time. `iterChunk` walks the iterator in C and returns up to some
hundreds of entries from one call, with a flag that says whether more follow:

```haskell
-- every key that starts with "user:", in chunks
withIter db $ \it -> do
  iterSeek it "user:"
  let go acc = do
        (entries, more) <- iterChunk it def {chunkPrefix = "user:"}
        let acc' = entries : acc
        if more then go acc' else return (concat (reverse acc'))
  go []
```

`ChunkConfig` says what one call reads:

| Field            | Default | What it does                                                    |
| ---------------- | ------- | --------------------------------------------------------------- |
| `chunkEntries`   | 256     | the most entries to read                                        |
| `chunkBytes`     | 1 MiB   | stop before keys and values take more; one entry is always read |
| `chunkPrefix`    | empty   | stop at the first key that does not start with it               |
| `chunkBackwards` | `False` | go backwards, as `iterPrev` does                                |

The iterator is left on the first entry that was not returned, so the next call
continues there. A bound from `withIterConfig` ends a chunk as it ends a scan by
single steps. `iterChunk` throws if the iterator stopped at an error, so there
is no `iterGetError` to remember.

For a known number of entries, `iterEntries it n`, `iterEntriesBack it n`,
`iterEntriesPrefix it prefix n` and `iterEntriesPrefixBack it prefix n` return
just the list. They have no byte limit, so a list shorter than `n` means the
scan is over:

```haskell
-- a page of twenty users, starting after the last one seen
iterSeek it (lastSeen <> "\0")
page <- iterEntriesPrefix it "user:" 20
```

On the package benchmark (`bench/Scan.hs`), chunks of 256 read 200,000 small
entries about twice as fast as a tail-recursive loop of single steps, and about
fifteen times as fast as a loop that is not tail recursive: the run-time system
walks the stack at every foreign call that may block, so a loop that builds its
list with `(entry :) <$> go` gets slower with every entry. Whatever you read
with, keep the result in an argument of the loop. Keep to single steps where
each move depends on the entry just read, or where one entry is all you want:
`iterEntry` after a seek reads it without moving the iterator.

### Writing a large batch in a few calls

`write` hands a batch to RocksDB one operation at a time, each a foreign call
that lets other threads run. For a few operations that is nothing; for tens of
thousands it adds up, and so do the `ByteString`s, one per key and value. A
packed batch is the same operations written one after another into a few large
buffers (chunks). `writePacked` gives each chunk to a C function of this
package, which adds its operations to the batch, and then writes the batch
atomically, with one write.

```haskell
writePacked db [packOps ops]    -- the same as: write db ops
```

`packOps` packs a list of `BatchOp` into one chunk, at the cost of one more copy
of every key and value. A program that serializes its own keys and values can
write records straight into a buffer instead:

```haskell
-- one record at a pointer: room for the header, the key and the value, then
-- the header itself, now that the lengths are known
packRecord :: Ptr Word8 -> ColumnFamily -> IO (Ptr Word8)
packRecord ptr cf = do
  let body = ptr `plusPtr` packedHeaderSize
  keyLen <- serialiseKey body
  valueLen <- serialiseValue (body `plusPtr` keyLen)
  pokePackedHeader ptr (Just cf) PackedPut keyLen valueLen
  return (body `plusPtr` (keyLen + valueLen))
```

`serialiseKey` and `serialiseValue` stand for whatever writes your bytes at a
pointer and returns their length. The next record starts where this one ended;
records need no alignment and nothing goes between them. A chunk is a
`ByteString` over the part of the buffer that holds whole records.

- **All the chunks are one batch**, applied in order, atomically. Chunks only
  decide how much RocksDB is handed per call; a few hundred kilobytes is plenty.
- **A chunk holds whole records.** None may start in one chunk and end in the
  next. A chunk that is cut short, or whose lengths say more than it holds, is
  refused with an exception and nothing is written. The check cannot cover the
  column family handle of a record: a handle that is not of the open database
  crashes the process, as it does in `PutCF`.
- **A chunk is only good here and now**: it holds column family handles, which
  are pointers of this process and of the open database.
- **A record can be a merge** (`PackedMerge`), for a column family with a merge
  operator (see below).

The record layout, for a program that writes records by other means, is in
`cbits/rocksdb_haskell.h`. It is this package's own format, not RocksDB's.

On the package benchmark (`bench/Batch.hs`), a batch of 65,000 operations over
four column families takes `write` 48 ms alone and 420 ms next to eight threads
that compute, and `writePacked` from chunks packed beforehand 22 ms and 28 ms:
under load a thread waits for a capability after every foreign call. Keep to
`write` for small batches: it is as fast there, and simpler.

### Merge records: change a value without reading it

A put replaces a value. To add to a counter or an entry to a list, a program
must read the value first, and for thousands of changes those reads are most of
the work. A **merge record** is a third kind of write, next to a put and a
delete. It says how the value changes ("add 5", "add this entry"), not what it
becomes, and RocksDB stores it without reading anything.

The work is done later by the **merge operator** of the column family: a
function that takes the value the key had and the records written since, oldest
first, and returns the value the key has now. RocksDB calls it when the key is
read and when a compaction brings the records and the value together.

```haskell
-- a column family of counters, with RocksDB's own operator for them
let counters = def {mergeOperator = Just UInt64Add}
withDBCF "/tmp/example-merge" def {createIfMissing = True} [("hits", counters)] $ \db -> do
  let [hits] = columnFamilies db
      five = BS.pack [5, 0, 0, 0, 0, 0, 0, 0] -- eight bytes, least significant first
  mergeCF db hits "home" five -- no read
  mergeCF db hits "home" five
  getCF db hits "home" >>= print -- Just "\n\NUL\NUL\NUL\NUL\NUL\NUL\NUL": ten
  write db [MergeCF hits "home" five, MergeCF hits "about" five]
```

- **Readers see values.** `get`, `multiGet` and iterators return merged values,
  in a snapshot too, and pay for the merge of a key with pending records.
- **A put or a delete hides the records before it.** A record written after a
  delete, or to a key that never had a value, is merged with no value: the
  operator decides what that means.
- **Set the operator when opening**, with the `mergeOperator` field of the
  column family's `Config`; the one in the database `Config` is for the default
  column family.
- **`UInt64Add`** is RocksDB's own: unsigned 64-bit numbers in eight bytes,
  least significant first, added modulo 2^64.
- **`MergeFunctions`** makes an operator from a name and two C functions: a full
  merge, which works out a value, and a partial merge, which makes one record of
  several so that RocksDB can shorten a list of records. They are C because
  RocksDB calls them from its own threads, several at a time, so they must keep
  no state between calls.

```c
/* my_merge.c, listed under c-sources of your package */
char *my_full_merge(void *state, const char *key, size_t key_length,
                    const char *existing_value, size_t existing_value_length,
                    const char *const *operands_list,
                    const size_t *operands_list_length, int num_operands,
                    unsigned char *success, size_t *new_value_length);
char *my_partial_merge(void *state, const char *key, size_t key_length,
                       const char *const *operands_list,
                       const size_t *operands_list_length, int num_operands,
                       unsigned char *success, size_t *new_value_length);
```

```haskell
foreign import ccall "&my_full_merge" myFullMerge :: FunPtr FullMerge
foreign import ccall "&my_partial_merge" myPartialMerge :: FunPtr PartialMerge

mine :: Config
mine = def {mergeOperator = Just (MergeFunctions "my-merge" myFullMerge myPartialMerge)}
```

A function returns the new bytes in memory from `malloc`, which RocksDB frees,
with their length in `*new_value_length` and 1 in `*success`. `existing_value`
is `NULL` when the key has no value. To fail, store 0 in both and return
`NULL`: the read of that key then throws. A partial merge may always fail, and
RocksDB then keeps the records as they are. `cbits/rocksdb_haskell.h` has the
types and the rules in full, and `test/cbits/merge_test.c` is a small operator
to start from.

**Every program that opens the database must set the same operator.** What
RocksDB 11.1 was seen to do with merge records and no operator:

| Where the merge records are | What happens without the operator                           |
| --------------------------- | ----------------------------------------------------------- |
| in the write-ahead log      | dropped when the database is opened, without an error: lost |
| in table files              | kept, also through a compaction, but they cannot be read    |
| records and no value        | `get` throws; an iterator stops there with an error         |
| records over a value        | `get` and `multiGet` crash the process                      |
| writing a merge record      | refused with an error                                       |

So when a program starts to write merge records to a database that older
versions of it can open, make sure they no longer can. A new column family is
enough: RocksDB refuses to open a database without all its column families, and
does so before it reads the write-ahead log.

### Bulk loading

A database filled once with millions of keys pays for each of them several
times through `write`: the log, a memtable, a flush, the compactions. A program
that can produce its keys in order can instead write table files itself
(`withSstFile` and `sstPut`, on as many threads as there are files) and hand
them to the database with `ingestFiles` or `ingestFilesCF`, all or none. Keys
must rise as bytes within a file. The files are not covered by the log, have
RocksDB's default options and no Bloom filter. Do not use it for keys that
arrive out of order, or for a few thousand keys, where a batch is as fast.

### Properties and maintenance

```haskell
getProperty db Stats >>= mapM_ BS.putStr
getProperty db BlockCacheUsage
getPropertyCF db cf CurSizeAllMemTables
approximateSize db ("a", "z")
```

`flush` writes the memtables to disk, and `compactRange` compacts a key range.

## Configuration

`Config` has a `Default` instance: all flags off and all sizes left to RocksDB.
Database-wide fields are ignored in the `Config` of a column family; the column
family fields of the database's own `Config` are for its default column family.

| Field                         | Scope         | Meaning                                                          |
| ----------------------------- | ------------- | ---------------------------------------------------------------- |
| `createIfMissing`             | database      | create the database if it does not exist                         |
| `errorIfExists`               | database      | fail if the database already exists                              |
| `paranoidChecks`              | database      | check data aggressively and stop on corruption                   |
| `createMissingColumnFamilies` | database      | create column families given to `withDBCF` that are missing      |
| `maxFiles`                    | database      | maximum number of open files (default unlimited)                 |
| `dbWriteBufferSize`           | database      | bytes of all memtables together (default unlimited)              |
| `blockCacheSize`              | database      | bytes of an LRU block cache shared by all column families        |
| `maxTotalWalSize`             | database      | bytes of write-ahead log that trigger flushes                    |
| `maxBackgroundJobs`           | database      | threads for flushes and compactions together (RocksDB default 2) |
| `writeBufferSize`             | column family | bytes per memtable (RocksDB default 64 MiB)                      |
| `bloomFilter`                 | column family | full Bloom filter with 10 bits per key                           |
| `prefixLength`                | column family | length of a fixed key prefix for the prefix extractor            |
| `cacheIndexAndFilterBlocks`   | column family | keep index and filter blocks in the block cache                  |
| `partitionIndexAndFilters`    | column family | write index and filter in 4 KiB pieces, loaded as needed         |
| `mergeOperator`               | column family | how merge records are combined with a value (default: none)      |
| `disableAutoCompactions`      | column family | no background compaction: for bulk loads, tests and benchmarks   |

### Choosing a configuration

RocksDB's defaults suit small databases. Its memory use outside the Haskell
heap comes from three places:

1. **Memtables**, where recent writes collect before a flush: capped per column
   family by `writeBufferSize`, and in total by `dbWriteBufferSize`.
2. **Index and filter blocks** of every open table file. Without
   `cacheIndexAndFilterBlocks` they live outside any cache and grow with the
   number of files; `maxFiles` limits how many are open.
3. **The block cache** of recently read data: `blockCacheSize` makes one cache
   shared by all column families.

For a large database, set all of `maxFiles`, `blockCacheSize`,
`cacheIndexAndFilterBlocks` and `dbWriteBufferSize`: without them, memory
outside the Haskell heap can grow without bound. A starting point is a block
cache of a few hundred megabytes to a few gigabytes, `cacheIndexAndFilterBlocks
= True`, `maxFiles` of a few thousand and `dbWriteBufferSize` of a few hundred
megabytes.

Enable `bloomFilter` when most reads are point lookups of keys that may not
exist. A filter takes about 1.25 bytes per key and is written with its table
file, so turning it on for an existing database covers only the files written
from then on; compaction gives the others one as it rewrites them. The size of
the filters of a column family is in the `rocksdb.aggregated-table-properties`
property, as `filter block size`.

## Things to watch out for

- Do not use a `DB`, snapshot or iterator after the function that gave it to you
  has returned: the C object is gone and RocksDB will crash. Destroy an
  iterator from `createIteratorConfig` with the action that came with it.
- Only one process can open a database at a time; a second open fails with a
  lock error.
- Moving an invalid iterator does nothing: reposition it with `iterSeek`,
  `iterFirst` or `iterLast`. An iterator that becomes invalid because of
  corruption looks like one that reached the end: check `iterGetError`.
- A scan that stops by looking at the key it has reached steps over every
  deleted key that follows its range. Where keys come and go, give the iterator
  a bound with `withIterConfig`. An `iterChunk` with a `chunkPrefix` has the
  same cost, since it still moves to the first key outside the prefix.
- In a database with a `prefixLength`, an iterator that moves past the prefix it
  was sent to, or that starts with `iterFirst` or `iterLast`, may skip keys. Ask
  for `totalOrderSeek`, or stay within the prefix with `prefixSameAsStart`.
- With `prefixSameAsStart`, no key may be shorter than the `prefixLength`, neither
  those you seek nor those in the database. RocksDB takes the prefix of a key
  without checking its length and reads the memory that follows a shorter one,
  so the iterator stops at an arbitrary place. The binding cannot check this.
  Where keys can be shorter, use an `upperBound`. Also, `iterFirst` and
  `iterLast` then give the first and the last prefix of the database and no
  more.
- `iterChunk` and the `iterEntries` functions leave the iterator on the first
  entry they did not return, not on the last one they did.
- Calls into RocksDB are `safe` foreign calls, except four that only read the
  state of an iterator or append to a buffer (`iter_valid`, `iter_key`,
  `iter_value` and `sstfilewriter_put`). A `safe` call does not block other
  Haskell threads but costs more than an `unsafe` one, and much more when
  threads compete for capabilities. Read ranges with `iterChunk` and write
  batches of thousands with `writePacked`.
- A column family with merge records must get its `mergeOperator` from every
  program that opens the database: see [Merge records](#merge-records-change-a-value-without-reading-it).
- A database written by a version before 2.6.2 with RocksDB 6.24 or later has
  no Bloom filters in its table files; files get them as they are rewritten.
- The compiler does not check a foreign import against RocksDB's header. A
  binding with the wrong type builds and runs, with garbage in place of the
  argument.

## Modules

`Database.RocksDB` is the only exposed module, and it is all you import. It
exports the types (`DB`, `Config`, `BatchOp`, `ColumnFamily`, `Snapshot`,
`Iterator`, `IterConfig`, `ChunkConfig`, `Property`, `SstWriter`,
`MergeOperator`) and these functions:

| Area                | Functions                                                                        |
| ------------------- | -------------------------------------------------------------------------------- |
| Opening             | `withDB`, `withDBCF`                                                             |
| Reading and writing | `get`, `getCF`, `multiGet`, `multiGetCF`, `put`, `putCF`, `delete`, `deleteCF`, `write` |
| Merging             | `merge`, `mergeCF`, and `Merge`, `MergeCF` in a `BatchOp`                        |
| Packed batches      | `writePacked`, `packOps`, `PackedOp`, `packedHeaderSize`, `pokePackedHeader`     |
| Bulk loading        | `withSstFile`, `sstPut`, `ingestFiles`, `ingestFilesCF`                          |
| Snapshots           | `withSnapshot`, `createSnapshot`, `releaseSnapshot`                              |
| Iterators           | `withIter`, `withIterCF`, `withIterConfig`, `createIteratorConfig`, `prefixUpperBound` |
| Moving              | `iterSeek`, `iterFirst`, `iterLast`, `iterNext`, `iterPrev`                      |
| Reading             | `iterKey`, `iterValue`, `iterEntry`, `iterValid`, `iterGetError`                 |
| Chunks              | `iterChunk`, `iterEntries`, `iterEntriesBack`, `iterEntriesPrefix`, `iterEntriesPrefixBack` |
| Administration      | `getProperty`, `getPropertyCF`, `approximateSize`, `compactRange`, `flush`       |

The FFI bindings (`Database.RocksDB.C`) and helpers (`Database.RocksDB.Internal`)
are hidden. `cbits/rocksdb_haskell.c` is the package's one piece of C: the
functions behind `iterChunk` and `writePacked`, and the one that makes a merge
operator from two functions.

## Development

```sh
git clone https://github.com/jprupp/rocksdb-haskell.git
cd rocksdb-haskell
nix develop                    # GHC, every dependency, cabal-install, hpack,
                               # haskell-language-server, hlint and ormolu
nix develop -c cabal test      # build and test, offline
nix develop -c cabal haddock   # the Haddock pages
```

[haskell-dev](https://github.com/jprupp/tools) wraps this: `haskell-dev build`,
`haskell-dev test` and `haskell-dev docs` use Nix, as `haskell-dev.toml` says;
`--stack` or `--cabal` picks another builder. Stack (`stack build`, `stack
test`, `stack bench`, `stack haddock --no-haddock-deps`) and plain Cabal work
too, and CI runs Stack against the system RocksDB. Nix sees only files that git
knows: `git add -N` a new file before building.

To use the package from another flake, add
`inputs.rocksdb-haskell.url = "github:jprupp/rocksdb-haskell";` and take
`rocksdb-haskell.packages.${system}.default`. The project's binary cache,
`https://packages.haskoin.com/nix`, is named in `flake.nix`; Nix uses it for a
user it trusts, or with `--accept-flake-config`.

`package.yaml` is the source of the package description; change it, not the
`.cabal` file that [hpack](https://github.com/sol/hpack) generates.

**Tests** are in `test/Spec.hs` ([hspec](https://hspec.github.io/) and
QuickCheck). Each runs against a fresh database in a temporary directory, so
they need RocksDB installed and nothing else. Examples pin down one behaviour
each, checking an effect that can be observed (a wrong binding can do nothing
without failing). Properties apply random writes to the database and to a
`Map` and require every way of reading the database to agree with the map:
point reads, `multiGet`, iteration in both directions, seeks, batches, merges,
column families and chunks. A property runs 10 cases, since each opens a
database; `stack test --test-arguments=--qc-max-success=500` searches longer.

**Benchmarks:** `bench/Scan.hs` times a scan of 200,000 entries by single steps
and in chunks; `bench/Batch.hs` times a batch of 65,000 operations with `write`
and `writePacked`, alone and next to threads that compute. Run one with
`stack bench rocksdb-haskell-jprupp:bench:batch`. To see what a machine with
four cores does, confine them: `taskset -c 0-3 stack bench`.

### Contributing

Pull requests are welcome.

- Format new code with ormolu, which the Nix shell provides.
- Add tests for the behaviour you change.
- When you add or change a binding in `Database.RocksDB.C`, read the prototype
  in `rocksdb/c.h` argument by argument: nothing else checks the Haskell type
  against it. If the type of an argument differs between RocksDB versions,
  import the function with `capi`.
- Describe the change in `CHANGELOG.md`. Versions follow the
  [Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Related projects

- [rocksdb-query](https://github.com/jprupp/rocksdb-query) stores and queries
  Haskell types with these bindings.
- [haskoin-store](https://github.com/jprupp/haskoin-store) is a Bitcoin block
  chain indexer built on them.

## License

[BSD 3-Clause](https://github.com/jprupp/rocksdb-haskell/blob/master/LICENSE).
