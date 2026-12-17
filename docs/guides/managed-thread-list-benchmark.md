# Can a snapshot reuse its array safely?

**Yes. Each pass copies the current values.** Once every worker has
finished, the pool releases the strings and clears the slots before
another call can claim the array. Your existing call stays the same.

Use `ListSnapshot` when another thread needs the list during processing
or your callback calls a locking method such as `Remove`. If other
threads can wait, the locked loop finished fastest in the repeat run.

```pascal
// Declare Paths as specialize TThreadList<string>.
// CheckPath takes one string by value.
specialize ParallelForEach<string>(Paths, @CheckPath, ListSnapshot);

// Each entry holds a directory and a filename.
specialize ParallelForEach<TManifestEntry>(Entries, @CheckEntry, ListSnapshot);
```

## What stays in memory?

![The caller claims an array and copies the live entries while locked. The workers run after unlock. The caller releases the strings and clears the array before it returns to the pool.](../assets/managed-thread-list-reuse.svg)

- **Up to four idle arrays per pool by default.** Managed and
  [plain records](typed-thread-list-benchmark.md) share this
  [configurable limit](snapshot-cache-benchmark.md) with pointer lists.
  Under the default settings, snapshots of 64 KiB to 4 MiB
  can reuse a same-type array with enough space, even when
  [the count changes](resizing-thread-list-benchmark.md).
  String contents live separately.
- **Exclusive use.** Overlapping calls have separate arrays. If there is
  no match, the caller allocates a new array. The first eligible pass
  warms the pool. See [how overlapping calls reuse storage](concurrent-thread-list-benchmark.md).
- **Cleanup on failure.** A callback can raise an exception. The loop
  waits for submitted work to finish before clearing the array.
  The pool never keeps the old string references for a future pass.

Managed types eligible for reuse are `AnsiString`, `UnicodeString`,
`WideString` and ordinary records whose managed fields are all direct
string fields. Other managed types, including records with custom
management operators, get a fresh array. Snapshots are shallow. Keep
referenced objects alive until return.

## Which change does the benchmark measure?

Imagine the path `backup/007/part-042`. You can keep it as a single
string or store `backup/007` and `part-042` in separate fields.
In both cases the snapshot needs its own references so a writer can
clear the list while a worker still reads the path.

![Previously the list getter returned a temporary value, which was assigned into the snapshot. Now a single assignment goes directly from the locked list to the snapshot.](../assets/managed-thread-list-assignment.svg)

The original getter created a temporary value. Direct assignment removed
that extra step. A test with a custom `Copy` operator counted six
assignments for three records through the getter and three with direct
assignment.

**Fresh** and **Reuse** below both use direct assignment. The difference
is whether the caller allocates a new array or can claim an idle one.
**Locked** keeps the live list fixed until processing ends.

## How much time does reuse save?

With 131,072 entries on the repeat run, the full checksum pass took
**9.2% less time for two-string records** and **4.3% less for paths**
than the same code allocating a fresh array. The path result depended
on machine load.

![Median times for fresh and reused arrays in two runs. The large record loop was quicker with reuse in both runs. For paths, reuse was slower in the first run and faster in the repeat.](../assets/managed-thread-list-loops.svg)

The first run reached **100% CPU load**. Path medians went from 25.42
to 32.08 ms under reuse, and the 95th percentile reached 94.10 ms.
For records, the median fell from 70.93 to 48.27 ms. The repeat had
lower and steadier timings. CPU readings were 31% just before it and
43% just after. Both runs are linked below.

The tables use the **repeat run**. Each timing gives the median and
95th percentile in milliseconds across 60 passes. Percentages use the
unrounded medians. The full loop includes the lock, snapshot, dispatch,
worker completion and cleanup.

| Entry | Count | Locked | Fresh | Current snapshot |
| --- | ---: | ---: | ---: | ---: |
| Paths | 2,048 | 8.00 / 8.51 | 8.10 / 8.42 | 8.08 / 8.45 |
| Records | 2,048 | 8.16 / 8.45 | 8.32 / 8.65 | 8.30 / 8.56 |
| Paths | 131,072 | 8.68 / 10.38 | 12.16 / 14.05 | 11.63 / 14.09 |
| Records | 131,072 | 14.17 / 16.67 | 24.42 / 28.11 | 22.17 / 25.90 |

Both sizes cover 8 MiB of data. The 2,048-entry arrays occupy 16 KiB
for paths and 32 KiB for records. Both fall below the reuse threshold,
so both snapshot columns allocate fresh arrays. At 131,072 entries the
arrays occupy 1 MiB and 2 MiB respectively. Both qualify for reuse.

## What about cleanup?

Saving an allocation only helps if clearing the array is affordable.
The benchmark times creation and cleanup separately on a stable list
of 131,072 entries. It checks the copied block numbers between the two
timers and verifies that each reuse pass gets the warmed array back.

![Creation and cleanup times from the repeat run. For two-string records, creation fell from 10.59 to 7.81 ms while cleanup changed from 6.88 to 6.66 ms.](../assets/managed-thread-list-copy.svg)

| Entry | Phase | Fresh (ms) | Reuse (ms) |
| --- | --- | ---: | ---: |
| Paths | Creation | 4.64 / 9.15 | 4.54 / 7.78 |
| Paths | Cleanup | 4.68 / 8.30 | 4.25 / 8.77 |
| Records | Creation | 10.59 / 13.62 | 7.81 / 10.15 |
| Records | Cleanup | 6.88 / 8.84 | 6.66 / 8.90 |

Creating the record snapshot took **26.2% less time** with reuse.
For path strings the difference was only **2.2%**. Both methods still
release every string. These isolated timings exclude locking and worker
activity, so their medians need not add up to the full-loop times.

## How long did readers and writers wait?

Four workers resolve paths to blocks in memory and calculate CRC-32
checksums. The callback for block zero signals two readers and two
writers. Each reader inspects one entry and each writer swaps a separate
pair. The table shows median `LockList` waits for 131,072 entries,
with 120 requests per role and mode.

| Entry | Mode | Reader wait | Writer wait |
| --- | --- | ---: | ---: |
| Paths | Locked | 8.62 ms | 8.62 ms |
| Paths | Snapshot | 0.75 µs | 0.60 µs |
| Records | Locked | 14.12 ms | 14.12 ms |
| Records | Snapshot | 0.90 µs | 0.80 µs |

**Arrival time matters.** Snapshot mode unlocks before the clients are
signalled. A writer arriving during the copy can still wait. For records,
the median time from loop entry to the signal fell from **8.62 ms** with
a fresh array to **6.25 ms** with reuse. This interval includes scheduling.

## Reproduce the comparison

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --managed-thread-list
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --managed-thread-list`.

| Setting | Recorded run |
| --- | --- |
| Machine | Windows x64, Intel Core i7-11800H, 16 logical processors |
| Build | Free Pascal 3.2.2, Lazarus Release, `-O3`, `string` is `AnsiString` |
| Data | Seed 42, generated paths with a three-digit directory and part number, no disk I/O |
| Pools | Four checksum workers with automatic chunks, four separate client workers |
| Cases | `Mixed` holds the lock, `Indexed` uses the old getter, `Fresh` forces a new array, `Copy` uses the current API |
| Order | One warm-up per case, then 60 rounds rotating all four cases through each position 15 times |
| Creation and cleanup | One warm-up per method, then 60 rounds alternating which method goes first |
| Statistics | Windows performance counter, median of the two middle samples and nearest-rank 95th percentile |

Each run made **3,840 measured lock requests**. Six in the first run
started at or after loop completion and remain included. None started
late in the repeat. Client setup, joins and verification were outside
the full-loop timer. Every checksum, reader result, writer swap and
snapshot check passed.

[First run](../../benchmarks/managed-reuse-win64.txt) ·
[Repeat run](../../benchmarks/managed-reuse-repeat-win64.txt) ·
[Before reuse](../../benchmarks/managed-thread-list-win64.txt) ·
[Manifest workload](../../benchmarks/ManifestWorkload.pas) ·
[Shared benchmark](../../benchmarks/SharedListBenchmark.pas) ·
[Snapshot code](../../src/ThreadPool.Loops.pas) ·
[Choosing a mode](ranges.md#choosing-a-tthreadlist-mode)
