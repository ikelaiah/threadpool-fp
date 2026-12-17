# What happens when four callers share a pool?

**Each call gets its own snapshot.** While one caller is still processing
a batch, another can take a different idle array from the same pool.
By default the pool keeps up to four arrays ready for the next batch.
You can [change the count and memory budget](snapshot-cache-benchmark.md)
and [check how often calls reuse an array](snapshot-stats-benchmark.md).

In the four-caller checksum test, writers got the lock **68% sooner for
plain records** and **29% sooner for records with two strings**, measured
by median wait. The time to finish all four loops changed little.

## How to use it

Call `ParallelForEach` from separate threads and pass the same pool to
each one. The existing `ListSnapshot` option enables reuse automatically.

```pascal
// Each caller has its own CheckEntry method and output storage.
// SharedEntries and Pool are shared by the callers.
specialize ParallelForEach<TManifestEntry>(
  SharedEntries, @CheckEntry, ListSnapshot, 0, Pool);
```

Each call waits for its own workers. Start it from **outside** the target
pool. Calling from one of that pool's workers raises `EThreadPoolDeadlock`.
Keep the pool and list alive until all callers return. Use independent
outputs or synchronize writes to shared data.

## Who owns each buffer?

![Four callers copy a shared list one at a time. Workers process independent arrays concurrently. Each buffer becomes available after its own call finishes and clears managed values.](../assets/concurrent-thread-list-lifetime.svg)

The list lock protects one copy at a time. Each caller captures the
current count and entries, then unlocks before dispatch. A writer can
change the list between captures, so two correct snapshots can differ.

The pool uses a separate lock just to pick up or return an array.
Allocation, copying, callbacks and string cleanup happen outside that
lock. After a callback failure the caller still waits for submitted work
and releases managed references before returning the array.

| Situation | What the pool does |
| --- | --- |
| Several idle arrays fit | Picks the smallest one of the same item type. |
| The list grew | Grows the largest idle array of that type if none fits. |
| Every suitable array is busy | Allocates another array. A fifth call can proceed. |
| An eligible array returns to a full cache | Frees the oldest idle arrays as needed. Active arrays stay with their callers. |
| The pool is destroyed | Frees all idle arrays. |

With the default settings, eligible snapshots use **64 KiB to 4 MiB** of element storage each.
The maximum idle storage is **16 MiB per pool**, up from 4 MiB. Arrays
are allocated on demand. Active calls use additional memory. Pointer
lists, plain records and [eligible managed types](managed-thread-list-benchmark.md)
share the four slots. Only [the current entries](resizing-thread-list-benchmark.md)
reach callbacks. Keep objects and pointer targets alive while workers use them.

## How long did readers and writers wait?

Two readers and two writers started competing as soon as the **first**
caller finished copying. With one caller, the list was already unlocked.
With several callers, the next copy could be holding the lock. Keeping
more arrays available reduced the need to allocate during those copies.

![Median writer wait fell from 1.55 to 0.48 ms with two plain-record callers and from 4.57 to 1.48 ms with four. For two-string records it fell from 2.12 to 1.48 ms and from 6.42 to 4.57 ms.](../assets/concurrent-thread-list-waits.svg)

Each cell compares **one idle buffer → up to four**, in milliseconds.
There were 168 measured requests per role for each version and row.
Timing runs from calling `LockList` until it returns.

| Entries | Callers | Reader median | Writer median | Writer p95 |
| --- | ---: | ---: | ---: | ---: |
| Plain records | 2 | 1.54 → 0.48 | 1.55 → 0.48 | 5.46 → 1.28 |
| Plain records | 4 | 4.57 → 1.45 | 4.57 → 1.48 | 14.66 → 2.84 |
| Two-string records | 2 | 2.11 → 1.45 | 2.12 → 1.48 | 5.58 → 2.74 |
| Two-string records | 4 | 6.56 → 4.58 | 6.42 → 4.57 | 27.77 → 7.45 |

With one caller, median waits for both roles were below **1 µs** in
both versions. The [single-caller test](resizing-thread-list-benchmark.md)
also shows how arrival time affects lock waits.

## Did the whole job finish sooner?

**Results were mixed.** Four calls on plain records took 0.40 ms longer
together. Four calls on two-string records finished 1.48 ms sooner.
The main benefit in this workload was earlier access to the live list.

Each timing cell is **median / 95th percentile in milliseconds** from
releasing the callers until the last one returned. Each caller checks
the entire input. Four callers do four times the work of one caller.

| Entries | Callers | One buffer | Four buffers | Full overlap, old / new |
| --- | ---: | ---: | ---: | ---: |
| Plain records | 1 | 8.35 / 23.03 | 8.30 / 11.52 | 84 / 84 |
| Plain records | 2 | 14.98 / 28.75 | 14.94 / 21.12 | 84 / 84 |
| Plain records | 4 | 27.89 / 55.31 | 28.29 / 45.86 | 78 / 83 |
| Two-string records | 1 | 19.68 / 36.17 | 19.34 / 23.65 | 84 / 84 |
| Two-string records | 2 | 37.07 / 65.15 | 35.56 / 41.68 | 84 / 84 |
| Two-string records | 4 | 69.79 / 124.52 | 68.31 / 85.22 | 82 / 84 |

**Full overlap** counts the groups, out of 84 per version, in which every
caller was inside `ParallelFor` at the same time. At that point each
held a separate snapshot. The benchmark observes dispatch without making
workers wait for each other. All samples are included.

**Machine load varied.** The first four runs had larger timing spikes.
In the reverse-order repeat, four plain-record callers still reduced
median writer wait from 4.50 to 1.40 ms. For two-string records the
repeat showed a smaller decrease, from 4.63 to 4.49 ms. Treat the
percentages as measurements from this machine.

## Reproduce the benchmark

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --concurrent-thread-list
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --concurrent-thread-list`.
The command measures the current build. The comparison used the same
benchmark compiled before and after the pool change.

| Setting | Recorded run |
| --- | --- |
| Machine | Windows x64, Intel Core i7-11800H, 16 logical processors |
| Build | Free Pascal 3.2.2, Lazarus Release, `-O3` |
| Pool | Four checksum workers, automatic chunks. Eight separate threads host the callers and clients. |
| Plain records | 131,072 block descriptors, 64 bytes of input per block, 8 MiB per caller |
| Two-string records | 32,768 directory and filename pairs, 512 bytes of input per block, 16 MiB per caller |
| Clients | Two readers inspect entries. Two writers each swap a distinct pair in the shared list. |
| Timing | Includes wake-up, capture, dispatch, CRC-32 and cleanup. Excludes setup, client joins and verification. |
| Order | One warm-up for each caller count, then 21 rounds rotating one, two and four callers. Four runs per version. |
| Versions | Single, four, four, single. Repeat in reverse order. Pool the 84 samples per case. |
| Statistics | Windows performance counter, median of the middle pair and nearest-rank 95th percentile |

The longer blocks for managed entries give the other callers time to
capture their snapshots. Compare versions within each row, since the
two kinds of entry have different workloads.

All **2,352 calls in 1,008 timed groups** produced the expected checksums
in separate output arrays. Every reader and writer check passed. All
**4,032 lock requests** started before the last call in their group returned.

[Raw timings and waits](../../benchmarks/concurrent-thread-list-win64.txt) ·
[Benchmark code](../../benchmarks/SharedListBenchmark.pas) ·
[Snapshot implementation](../../src/ThreadPool.Loops.pas) ·
[Concurrency tests](../../tests/ThreadPool.TypedLists.Tests.pas)
