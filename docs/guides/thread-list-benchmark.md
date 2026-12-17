# What does the TThreadList lock cost?

With two other readers and two writers, an 8 MiB checksum loop took
**7.96 ms** in the default locked mode and **7.99 ms** with `ListSnapshot`.
The median writer wait fell from **7.93 ms** to **0.3 µs** with the snapshot.

```pascal
// Hold the list lock until the last worker finishes.
ParallelForEach(Shared, @ProcessBlock);

// Copy the pointers, unlock, then dispatch the callbacks.
ParallelForEach(Shared, @ProcessBlock, ListSnapshot);
```

This test uses `Classes.TThreadList`. For `TThreadList<T>`, see
[the same workload with typed records](typed-thread-list-benchmark.md),
including a batch with a 3 MiB snapshot.

## Where the wait happens

`ParallelForEach(Shared, @ProcessBlock)` calls `LockList` once on the
caller. Four workers read entries in parallel. The caller releases the
lock when they finish. The lock is exclusive, so even another reader
using `LockList` must wait.

![The caller either holds the lock throughout checksum processing or copies the pointers and unlocks first. Competing readers and writers start when the first block runs.](../assets/thread-list-lock.svg)

The benchmark gives both strategies the same work. Each block contains
4 KiB of input and points to a separate CRC-32 output slot. Two readers
inspect one pointer each. Two writers each swap a distinct pair of
entries in the original list. The workers never change the list.

The `Copy` case uses the `ListSnapshot` overload. It copies the pointers
under the lock, unlocks and processes the temporary array. For 2,048
entries the copy holds **16 KiB of pointers** on Win64. The 8 MiB of
input stays in place. These small batches use fresh arrays. For larger
pointer lists, see [reuse across changing batch sizes](resizing-thread-list-benchmark.md).

## What the other threads experienced

![Median lock waits for two readers and two writers. Holding the lock cost about 1.04 ms at 1 MiB and 7.94 ms at 8 MiB. Copying first reduced waits to 0.4 and 0.3 microseconds. Each axis step represents ten times the wait.](../assets/thread-list-waits.svg)

Each cell below gives the **median / 95th percentile** of 120 lock
requests per role. The clock starts just before `LockList` and stops as
soon as it returns. This excludes the time to wake a thread and the time
it spends working after acquisition.

| Batch | Lock strategy | Reader wait | Writer wait |
| --- | --- | ---: | ---: |
| 1 MiB | Default lock | 1.041 / 1.129 ms | 1.036 / 1.122 ms |
| 1 MiB | `ListSnapshot` | 0.4 / 0.9 µs | 0.4 / 0.9 µs |
| 8 MiB | Default lock | 7.939 / 8.660 ms | 7.932 / 8.655 ms |
| 8 MiB | `ListSnapshot` | 0.3 / 0.9 µs | 0.3 / 0.8 µs |

**Arrival time matters.** All clients start competing when the callback
for block zero begins. In the copy case the caller has already unlocked.
A request arriving during the copy could still wait. These are deliberate
bursts near the start of processing. They do not predict average latency
for randomly timed traffic or the caller's delay behind an earlier writer.

## What the caller experienced

Each cell gives **median / 95th percentile** wall time in milliseconds
over 60 passes. The copy case includes allocating, filling and freeing
the temporary pointer array. Each measurement includes waiting for all workers.

| Case | 1 MiB | 8 MiB |
| --- | ---: | ---: |
| Direct access with locking outside the timer | 1.031 / 1.108 | 8.014 / 8.876 |
| `TThreadList` alone | 1.054 / 1.186 | 8.007 / 8.901 |
| Two other readers | 1.058 / 1.198 | 7.992 / 8.560 |
| Two writers | 1.047 / 1.105 | 7.983 / 8.882 |
| Two readers and two writers | 1.061 / 1.120 | 7.958 / 8.688 |
| `ListSnapshot`, same four clients | 1.045 / 1.093 | 7.989 / 9.284 |

**Uncontended cost.** The first row uses the same underlying `TList` with
`ReadOnlyList`. The caller acquires the lock before starting the timer
and releases it afterward. The second row times the full `TThreadList`
overload. Their median difference is small compared with sample variation.
A separate test measured **42.2 ns** per uncontended `LockList` and
`UnlockList` pair, including loop overhead. It timed one million pairs
per pass, discarded one warm-up pass and took the median of nine passes.

**Contention.** With four clients, the median time for the default loop
was within 1% of its uncontended median at both sizes. The snapshot's
8 MiB median was about 32 µs higher than the default under contention.
The timing ranges overlap. The consistent difference is how soon the
other threads can acquire the lock.

## Choosing a strategy

- **Hold the lock** when the list must stay in the same order throughout
  processing and other callers can wait. Keep callbacks, error handlers
  and work needed by the pool independent of that lock to avoid deadlock.
- **Use `ListSnapshot`** when the workers can process a fixed
  set of entries while the live list changes. Keep every referenced object
  alive until the loop returns. Copying pointers alone is unsafe if another
  thread can free those objects. Synchronize writes to their contents.

See [choosing a TThreadList mode](ranges.md#choosing-a-tthreadlist-mode) for the API
contract and the [typed list benchmark](list-benchmark.md) for stable lists
with no concurrent writers.

## Reproduce the run

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --thread-list
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --thread-list`.

| Setting | Recorded run |
| --- | --- |
| Host | Windows x64, Intel Core i7-11800H, 16 logical processors |
| Build | Free Pascal 3.2.2, Lazarus Release, `-O3` |
| Pools | Four checksum workers with 16 automatic chunks and a separate four-worker pool for list clients |
| Batches | 256 and 2,048 blocks of 4 KiB, generated in memory with seed 42 |
| Order | One warm-up per case and size, then 60 rounds rotating all six cases through each position ten times |
| Clock | Windows performance counter. Raw loop times use milliseconds and lock waits use microseconds. |
| Statistics | Median (mean of the two middle values) and nearest-rank 95th percentile |

Client setup, client joins, input generation and validation are outside
the loop timer. The same start signal runs in all six cases. All 1,440
measured requests began before their loop returned. The `Late` column
counts any that start at or after completion.

After every pass the benchmark checks the checksums, reader results and
writer changes, then restores the list order. All checks passed. The
shortest waits are close to the timer resolution, so microsecond values
should be read as approximate.

[Raw measurements](../../benchmarks/thread-list-snapshot-win64.txt) ·
[Shared list benchmark](../../benchmarks/SharedListBenchmark.pas) ·
[Checksum workload](../../benchmarks/ChecksumWorkload.pas) ·
[Timing code](../../benchmarks/LoopTimings.pas)
