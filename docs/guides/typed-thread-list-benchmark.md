# Should I snapshot a typed thread list?

For **131,072 records**, the optimized `ListSnapshot` took **7.43 ms**
to copy the list and calculate the checksums. The previous version took
**8.88 ms** in the same run. That's **16% less time** for the full loop.

Holding the lock was still quickest at **7.01 ms**. The trade-off was
what happened to a writer arriving during processing. Its median wait
was **6.99 ms** with the lock held and **0.40 µs** with a snapshot.

## Which call should I use?

Use the **default lock** if the list must stay fixed and other callers
can wait. Workers read the live list without making a copy. A callback
that tries to lock the same list can deadlock the loop.

```pascal
specialize ParallelForEach<TBlock>(Shared, @ProcessRecord);
```

Use **`ListSnapshot`** if a writer needs to change the list during
processing, or if the callback itself calls `Add` or `Remove`.
Workers visit the entries captured under the lock. They skip any entries
added after the copy.

```pascal
specialize ParallelForEach<TBlock>(Shared, @ProcessRecord, ListSnapshot);
```

Both calls pass a `TBlock` value to the callback and wait for all workers.
For a small working example, try [filtering pending orders](../../examples/documentation/16_typed_thread_list.pas).

## Where did the time go?

Imagine a backup program checking 8 MiB of data in memory. Each `TBlock`
record describes one block of input and where to put its CRC-32 checksum.
On this machine a record takes 24 bytes. The input stays in place.

The previous snapshot read each list entry through its index. The new
implementation copies plain records in bulk. On subsequent calls, the pool
can also reuse the array that holds them. **Every call copies the current
values**, including any changes made since the previous pass.

![Snapshot creation alone took 2.064 ms entry by entry, 1.516 ms with a fresh array and 0.668 ms with a reused array.](../assets/typed-thread-list-copy.svg)

For this 3 MiB snapshot, a fresh bulk copy took **27% less time** than
the old loop. With reuse, the saving grew to **68%**. These are medians
from a separate test that timed creation alone. It excluded waiting for
a lock, starting workers, checksums, verification and cleanup.

### When does reuse apply?

- By default a pool keeps at most **four idle arrays** for snapshots between **64 KiB
  and 4 MiB**, inclusive. Reuse requires the same item type and enough
  space for [the current count](resizing-thread-list-benchmark.md).
  The pool frees the buffer when it replaces it or is destroyed.
- Concurrent calls own separate arrays while their callbacks run.
  A call that finds no matching buffer makes a fresh copy.
- Smaller and larger snapshots still use a bulk copy for unmanaged
  entries. Managed entries use ordinary Pascal assignment. For strings
  and records with string fields, see [how the pool clears and reuses
  managed arrays](managed-thread-list-benchmark.md). Both paths share
  the [same configurable pool budget](snapshot-cache-benchmark.md).

## How much faster is the whole loop?

Two readers and two writers compete for the list in each case.
**Previous** and **Optimized** both unlock before dispatch. **Locked**
reads the live list until the workers finish.

![For 2,048 blocks all three loops take about 8 ms. For 131,072 blocks, locked takes 7.01 ms, the previous snapshot takes 8.88 ms and the optimized snapshot takes 7.43 ms.](../assets/typed-thread-list-loops.svg)

At 2,048 blocks of 4 KiB, the snapshot fits in 48 KiB. The difference
between versions was small compared with the variation between passes.
At 131,072 blocks of 64 bytes, the optimized loop finished **1.45 ms
sooner** and came within **6%** of locked mode. The smaller 1 MiB
control was slightly slower with the new snapshot.

Read each timing as **median / 95th percentile**, in milliseconds.
At least 57 of the 60 calls finished within the second time. The loop
timer includes snapshot creation, dispatch, waiting for workers and
returning or freeing the buffer.

| Records | Copy size | Locked | Previous | Optimized |
| ---: | ---: | ---: | ---: | ---: |
| 256 | 6 KiB | 1.120 / 1.547 | 1.090 / 1.384 | 1.109 / 1.526 |
| 2,048 | 48 KiB | 8.043 / 8.594 | 8.051 / 8.776 | 7.997 / 9.293 |
| 131,072 | 3 MiB | 7.012 / 8.771 | 8.881 / 11.137 | 7.429 / 9.567 |

## How long do other threads wait?

When the worker assigned block zero starts, it signals four waiting
threads. Two readers each inspect one entry. Two writers each swap a
different pair of entries. All four use `LockList` on the live list.
Even readers need exclusive access.

![Median waits for the lock on each batch. Locked readers and writers wait roughly 1 to 8 milliseconds. With a snapshot the medians are at most half a microsecond. Each grid step multiplies the wait by ten.](../assets/typed-thread-list-waits.svg)

Each wait runs from just before `LockList` until it returns. Each cell
gives the **median / 95th percentile** of 120 requests per role.
The shortest waits are close to the timer resolution.

| Records | Mode | Reader wait | Writer wait |
| ---: | --- | ---: | ---: |
| 256 | Locked | 1.085 / 1.506 ms | 1.087 / 1.452 ms |
| 256 | Snapshot | 0.40 / 0.80 µs | 0.50 / 1.00 µs |
| 2,048 | Locked | 8.026 / 8.611 ms | 8.018 / 8.591 ms |
| 2,048 | Snapshot | 0.40 / 0.90 µs | 0.50 / 1.10 µs |
| 131,072 | Locked | 7.005 / 8.726 ms | 6.986 / 8.752 ms |
| 131,072 | Snapshot | 0.40 / 0.90 µs | 0.40 / 0.80 µs |

**Arrival time matters.** The callback for block zero signals the
clients. In both snapshot cases, the caller has already unlocked by then.
A writer arriving during the copy can still wait.

With 131,072 records, that signal came a median **1.784 ms** after loop
entry with the previous snapshot and **0.532 ms** with the optimized one.
This timing includes scheduling. The isolated copy test above runs
separately, so its timings do not add up to the loop measurements.

## Try it on your machine

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --typed-thread-list-compare
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --typed-thread-list-compare`.

The comparison runs three cases in one binary. `Mixed` holds the lock,
`Indexed` reproduces the old copy and `Copy` calls the current
`ListSnapshot` overload. `Block0_ms` measures the time until the signal.
The separate creation test uses the same records on a stable list and
checks every copied entry after stopping the clock.

| Setting | Recorded run |
| --- | --- |
| Machine | Windows x64, Intel Core i7-11800H, 16 logical processors |
| Build | Free Pascal 3.2.2, Lazarus Release, `-O3` |
| Work | Seed 42, four checksum workers, automatic chunks, four separate client workers |
| Batches | 256 and 2,048 blocks of 4 KiB, then 131,072 blocks of 64 bytes |
| Order | One warm-up per case and size, then 60 rounds rotating the three cases through every position 20 times |
| Timing | Windows performance counter, median of the middle pair and nearest-rank 95th percentile |

Client setup, client joins and verification are outside the loop timer.
Of **2,160 lock requests**, one in the 256-record locked case started
at or after loop completion. It is included in the results and marked
in the `Late` column. Every checksum, reader result and writer swap
passed verification. The benchmark restored the list order after each pass.

Use `--typed-thread-list` for additional controls with no clients,
readers alone or writers alone. The [original six-case run](../../benchmarks/typed-thread-list-win64.txt)
predates the optimization.

The records refer to input and output buffers that live for the whole
batch. Keep referenced data alive until the loop returns. For strings,
objects and other record layouts, [review the lifetime rules](ranges.md#choosing-a-tthreadlist-mode)
and measure your own item type.

[Raw comparison](../../benchmarks/typed-thread-list-compare-win64.txt) ·
[Snapshot implementation](../../src/ThreadPool.Loops.pas) ·
[Benchmark source](../../benchmarks/SharedListBenchmark.pas) ·
[Checksum workload](../../benchmarks/ChecksumWorkload.pas) ·
[Timing code](../../benchmarks/LoopTimings.pas)

Compare [shared pointer lists](thread-list-benchmark.md) or
[typed lists without writers](list-benchmark.md).
