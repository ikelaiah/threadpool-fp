# Is my snapshot cache helping?

**Read `Pool.SnapshotCacheInfo` once after a batch.** A hit means the
pool found enough storage to take the snapshot. The caller still copies
the current entries. A miss means the pool needs a new array.

With four callers sharing a pool, two idle slots supplied about half
the requests in this test. Four slots supplied **every measured request**
after warm-up. Keeping those extra arrays doubled peak idle storage.

## Measure a batch

Use `TSnapshotCacheInfo` from `ThreadPool.Loops` with a simple pool,
a producer-consumer pool or `GlobalThreadPool`. Statistics are always
collected. Each pool keeps its own totals.

```pascal
// Keep the warm buffers and start a new measurement interval.
Pool.ResetSnapshotCacheStats;
specialize ParallelForEach<TOrder>(Orders, @ProcessOrder, ListSnapshot, 0, Pool);

Info := Pool.SnapshotCacheInfo;  // Info is a TSnapshotCacheInfo
WriteLn('Hits = ', Info.Hits, ', misses = ', Info.Misses);
WriteLn('Evictions = ', Info.Evictions, ', growth misses = ', Info.GrowthMisses);
WriteLn('Idle bytes = ', Info.IdleBytes, ', peak = ', Info.PeakIdleBytes);
if Info.Hits + Info.Misses > 0 then
  WriteLn('Hit rate = ', (100.0 * Info.Hits / (Info.Hits + Info.Misses)):0:1, '%');
```

[Run the complete example](recipes.md#limit-snapshot-storage) ·
[Look up the fields](../reference/tasks-api.md#snapshot-cache-statistics)

**Sharing a pool?** Reset affects every caller on that pool. To avoid
resetting another caller's measurements, take readings before and after
your batch and subtract the event counts. The difference includes all
callers in the interval. A peak is a maximum, so subtracting two peaks
does not give the peak for that interval.

## Follow four calls through two slots

![A and B take warm arrays. C and D need new arrays. Returning A, B, C and D in order leaves C and D idle. Two hits, two misses, two evictions, 6 MiB peak idle.](../assets/snapshot-stats-events.svg)

The pool starts with two idle 3 MiB arrays. Resetting the statistics
leaves them in place and starts `PeakIdleBytes` at 6 MiB. While all
four snapshots are active, `IdleBytes` is zero. As callers finish, the
pool keeps the two most recent returns.

| What you see | What to check |
| --- | --- |
| Few hits and many `GrowthMisses` | The list outgrew available arrays. Check [how capacity grows](resizing-thread-list-benchmark.md). Growth misses already count toward `Misses`. |
| Misses and evictions together | Compare the number of [overlapping calls](concurrent-thread-list-benchmark.md) with the buffer count and total byte budget. |
| No hits or misses | Check the loop mode, element type and size. Disabled caching and ineligible snapshots bypass the counters. |
| Peak above the current limit | Lowering a budget trims idle arrays. The peak still describes the full interval. Reset after changing settings to measure the new budget. |

An eviction removes an idle array to meet a limit. Replacing an
undersized array during growth counts as a miss. If a limit changes during a call, the pool can
discard the returning buffer before it enters the cache. That adds no
eviction.

## What did the counters reveal?

Each row combines 768 lookups from the updated build, with and without
a timed statistics read. The benchmark resets counters after warm-up.
Both workloads used fixed-size lists, so growth misses were zero.

| Entries | Slots | Hits | Misses | Evictions | Hit rate | Peak idle |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Plain records | 2 | 393 | 375 | 375 | 51.2% | 6 MiB |
| Plain records | 4 | 768 | 0 | 0 | 100.0% | 12 MiB |
| Two-string records | 2 | 388 | 380 | 380 | 50.5% | 1 MiB |
| Two-string records | 4 | 768 | 0 | 0 | 100.0% | 2 MiB |

With two slots the hit rate rose just above 50% because some calls
finished early enough to return an array to another caller in the same
group. With four slots, peak idle storage was **12 MiB** for plain
records and **2 MiB** for the smaller two-string snapshots. This tracks
array capacity, including spare slots. It excludes active arrays,
allocator overhead and string contents.

## What did collecting statistics cost?

The counters update while the pool already holds its cache lock.
Reading `SnapshotCacheInfo` takes the lock once to copy all fields.
The pool counts one lookup per eligible snapshot, regardless of item count.

![Median time for all four calls. With four idle slots, plain records took 28.16 ms before counters, 29.13 ms with counters and 28.71 ms with one read per caller. Two-string records took 68.53, 71.17 and 71.02 ms.](../assets/snapshot-stats-times.svg)

With the default four slots, the median time for four calls rose by
**0.97 ms for plain records** and **2.63 ms for two-string records**,
using unrounded medians.
Timing varied between runs. For two-string records with four slots,
the change was −4.5% in the first series and +8.4% in the second.
These measurements cannot establish a fixed per-call cost.

### Time until all four callers finished

Cells show **median / 95th percentile in milliseconds** over 96 groups.
The final column compares the median with counters against the earlier
build, with no timed read in either case. The read column adds one
`SnapshotCacheInfo` call per caller just before it records completion.

| Entries | Slots | Before | Counters | Counters + read | Change |
| --- | ---: | ---: | ---: | ---: | ---: |
| Plain records | 2 | 29.28 / 58.21 | 28.47 / 55.47 | 28.88 / 95.77 | -2.8% |
| Plain records | 4 | 28.16 / 61.05 | 29.13 / 57.91 | 28.71 / 47.43 | +3.4% |
| Two-string records | 2 | 70.56 / 100.96 | 73.66 / 150.29 | 72.18 / 113.14 | +4.4% |
| Two-string records | 4 | 68.53 / 93.61 | 71.17 / 132.13 | 71.02 / 115.33 | +3.8% |

Adding a read changed the median group time by −2.0% to +1.4% across
the four cases. The direction varied. A negative change in a row
does not establish that reading the statistics speeds up the loop.

### Lock waits for competing readers and writers

Each cell compares **before → counters**, in milliseconds, with timed
statistics reads excluded. Each row covers 192 requests per role per
build. The writer p95 column shows the 95th percentile.

| Entries | Slots | Reader median | Writer median | Writer p95 |
| --- | ---: | ---: | ---: | ---: |
| Plain records | 2 | 3.46 → 3.54 | 3.45 → 3.55 | 18.91 → 11.39 |
| Plain records | 4 | 1.46 → 1.53 | 1.44 → 1.55 | 8.02 → 3.46 |
| Two-string records | 2 | 6.05 → 6.47 | 5.94 → 6.48 | 12.89 → 19.45 |
| Two-string records | 4 | 4.59 → 5.14 | 4.60 → 5.17 | 6.90 → 21.07 |

The two readers and two writers request the list lock after the first
caller finishes copying. They can still wait behind the other copies.
These are `LockList` waits. The separate cache lock is held only for
cache bookkeeping or a statistics reading.

## Reproduce the workload

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --snapshot-stats
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --snapshot-stats`.
This command compares counting alone with counting plus a read on the
current build. The saved samples include the earlier executable compiled
with the same workload before the new counters were added.

| Setting | Recorded runs |
| --- | --- |
| Machine | Windows x64, Intel Core i7-11800H, 16 logical processors, FPC 3.2.2, Lazarus Release `-O3` |
| Pool | Four checksum workers. A separate pool hosts four callers, two readers and two writers. |
| Plain records | 131,072 block descriptors, 64 bytes of input per block, 8 MiB per caller |
| Two-string records | 32,768 directory and filename pairs, 512 bytes per block, 16 MiB per caller |
| Limits | Two slots, then four, with the default byte limits. Clear and warm the cache before each case. |
| Order | Each launch runs 12 pairs per case, alternating the timed read. Eight launches per build across two series with reversed launch order. |
| Clock | Windows performance counter. Time from releasing callers through the last return. Exclude setup, warm-up and verification. |
| Statistics | Pool raw samples across launches. Use the mean of the middle pair for the median and nearest rank for p95. |

All **6,144 calls** produced the expected checksums. All **6,144 client
requests** began before their group finished. The four dispatches
overlapped in **1,495 of 1,536 groups**. Every group is included.
Outside the timer the updated benchmark checks four lookups per group
and verifies that misses and evictions explain the idle buffer count.

[First series](../../benchmarks/snapshot-stats-win64.txt) ·
[Reverse order](../../benchmarks/snapshot-stats-repeat-win64.txt) ·
[Benchmark code](../../benchmarks/SharedListBenchmark.pas) ·
[Implementation](../../src/ThreadPool.Loops.pas) ·
[Choose a budget](snapshot-cache-benchmark.md)
