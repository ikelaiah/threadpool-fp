# Can a snapshot reuse storage when the list changes size?

**Yes.** Suppose your backup job checks 131,072 files today and half as
many tomorrow. The second pass can use the same array. It copies the
65,536 current entries and calls your procedure exactly 65,536 times.

```pascal
// Paths is a specialize TThreadList<string>. CheckPath takes one string.
specialize ParallelForEach<string>(Paths, @CheckPath, ListSnapshot);

// Other threads can add or remove paths between passes.
specialize ParallelForEach<string>(Paths, @CheckPath, ListSnapshot);
```

Reuse is automatic for both `Classes.TThreadList` and
`Generics.Collections.TThreadList<T>`. Choose `ListSnapshot` when another
thread needs the list during processing. If clients can wait, the default
[locked mode](ranges.md#choosing-a-tthreadlist-mode) avoids copying and
usually finished sooner in this test.

## How does a shorter pass stay safe?

![One array has room for 131,072 entries. After a shrink, workers visit 65,536 entries, then 98,304 and finally 131,072 as the list grows again.](../assets/resizing-thread-list-capacity.svg)

The caller reads the count and copies that many entries under the same
lock. It unlocks the list and gives the workers only that part of the
array. The next pass copies every live entry again, even if the count
has stayed the same.

- **A smaller batch** can use a larger idle array of the same item type.
  By default each pool keeps up to four idle arrays. [Concurrent calls](concurrent-thread-list-benchmark.md)
  own separate arrays until all their workers finish.
- **A larger batch** uses the spare slots first. If it outgrows the
  array, the pool allocates enough space for the new count or 1.5 times
  the previous capacity, whichever is greater, up to the configured limit. A first
  allocation fits the requested count exactly.
- **By default, batches from 64 KiB through 4 MiB qualify.**
  The [pool budget](snapshot-cache-benchmark.md) counts
  element storage (`Count * SizeOf(T)`). A smaller or larger batch uses
  fresh storage and leaves idle arrays alone. Empty lists run no callbacks.
- **Strings are released after every pass**, including when a callback
  fails. The pool clears the used slots before another call can claim
  the array. See [which managed types qualify](managed-thread-list-benchmark.md).
  A snapshot of pointers or objects is shallow. Keep their targets alive
  until the call returns.

## What changed for the checksum job?

Four workers checked 64-byte blocks of a simulated backup. Each cycle
processed 4, 6 and 8 MiB in turn. The same list shrank and grew between
passes. Two readers and two writers competed for its lock on every pass.

![Compared with fresh snapshots, median time fell by 4.0 to 7.4 percent for pointers, 12.6 to 14.2 percent for plain records and 9.0 to 13.4 percent for two-string records. Paths varied from 1.9 percent slower to 3.5 percent faster.](../assets/resizing-thread-list-times.svg)

**Plain records showed the most consistent savings.** At full size,
reuse brought a pass down from 9.89 to 8.54 ms. For paths stored as
single strings, the differences were small and changed direction.
Every managed snapshot still has to acquire and release string references.

### Median time per pass in milliseconds

**Locked** reads the live list. **Fresh** allocates a new snapshot on
every pass. **Reuse** calls `ListSnapshot` with a warmed pool. The last
column compares the two snapshot medians using unrounded measurements.

| Entry type | Count | Locked | Fresh | Reuse | Time saved |
| --- | ---: | ---: | ---: | ---: | ---: |
| Pointers | 65,536 | 3.63 | 3.73 | 3.54 | 5.1% |
| Pointers | 98,304 | 5.38 | 5.64 | 5.42 | 4.0% |
| Pointers | 131,072 | 7.20 | 7.51 | 6.95 | 7.4% |
| Plain records | 65,536 | 4.22 | 4.99 | 4.36 | 12.6% |
| Plain records | 98,304 | 6.30 | 7.37 | 6.32 | 14.2% |
| Plain records | 131,072 | 8.26 | 9.89 | 8.54 | 13.7% |
| Paths | 65,536 | 5.40 | 7.11 | 6.86 | 3.5% |
| Paths | 98,304 | 8.04 | 10.21 | 10.40 | -1.9% |
| Paths | 131,072 | 10.76 | 14.30 | 14.00 | 2.1% |
| Two-string records | 65,536 | 8.78 | 13.90 | 12.04 | 13.4% |
| Two-string records | 98,304 | 13.17 | 19.81 | 18.03 | 9.0% |
| Two-string records | 131,072 | 17.14 | 27.10 | 24.61 | 9.2% |

These measurements used the earlier single-buffer pool with one caller.
The fresh control models a miss on each size change. It bypasses the
pool's cache. For plain records the fresh path uses `System.Copy`
and reuse refreshes the array in blocks. The timings include both
allocation and copy strategy. They do not isolate allocator cost.

## How long did other threads wait?

At 131,072 two-string records, the median writer waited **17.08 ms**
in locked mode and **0.7 µs** with reuse. Fresh snapshots also let
writers through quickly. Releasing the lock before dispatch accounts
for the short waits in both snapshot modes.

The table shows **median / 95th percentile in microseconds** for the
largest batch. Each cell covers 120 requests. Timing starts immediately
before `LockList` and stops when it returns.

| Entry type | Mode | Reader wait (µs) | Writer wait (µs) |
| --- | --- | ---: | ---: |
| Pointers | Locked | 7177.5 / 9191.7 | 7197.0 / 9167.9 |
| Pointers | Fresh | 0.4 / 1.0 | 0.4 / 1.1 |
| Pointers | Reuse | 0.4 / 1.0 | 0.4 / 1.0 |
| Plain records | Locked | 8188.0 / 9981.7 | 8197.3 / 10001.0 |
| Plain records | Fresh | 0.3 / 1.2 | 0.2 / 1.2 |
| Plain records | Reuse | 0.3 / 0.8 | 0.3 / 1.0 |
| Paths | Locked | 10711.8 / 13137.4 | 10728.4 / 13153.3 |
| Paths | Fresh | 0.3 / 2.0 | 0.4 / 1.6 |
| Paths | Reuse | 0.5 / 1.5 | 0.5 / 2.2 |
| Two-string records | Locked | 17084.2 / 19118.3 | 17081.4 / 19125.0 |
| Two-string records | Fresh | 0.6 / 2.5 | 0.7 / 1.7 |
| Two-string records | Reuse | 0.6 / 2.0 | 0.7 / 3.0 |

**When clients arrive matters.** The callback for block zero signals
all four clients. Snapshot mode has already unlocked by then. A writer
arriving during the copy would still wait for that copy to finish.
The measurements cover requests during processing.

## Reproduce the run

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --resizing-thread-list
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --resizing-thread-list`.

| Setting | Recorded run |
| --- | --- |
| Machine | Windows x64, Intel Core i7-11800H, 16 logical processors |
| Build | Free Pascal 3.2.2, Lazarus Release, `-O3` |
| Data | Seed 42, in-memory CRC-32, one output per block |
| Entries | Block pointers, plain block records, paths such as `backup/007/part-042`, or separate directory and filename strings |
| Pools | Four checksum workers with automatic chunks and four separate client workers |
| Clients | Two readers inspect entries. Two writers swap separate pairs in the live list. |
| Order | Warm each mode at full size. Run 60 cycles, rotating all three modes through each position 20 times at each size. |
| Output | `Mixed` means locked, `Fresh` forces a new array, `Copy` uses the public snapshot API |
| Statistics | Windows performance counter, median of the middle pair, nearest-rank 95th percentile |

The timer covers lock acquisition, capture where applicable, dispatch,
checksums, worker completion and snapshot cleanup. List resizing, client
setup, client joins and verification happen outside the timer. Warming
at full size measures repeated reuse within capacity. It excludes the
one-time cost of growing beyond capacity.

All **2,160 measured loops** passed. The benchmark checked each active
checksum, verified that inactive outputs stayed untouched and checked
the list order after undoing the two expected swaps. All **8,640 lock
requests** began before their loop finished.

[Raw samples and summaries](../../benchmarks/resizing-thread-list-win64.txt) ·
[Benchmark code](../../benchmarks/SharedListBenchmark.pas) ·
[Snapshot implementation](../../src/ThreadPool.Loops.pas) ·
[API reference](../reference/tasks-api.md)
