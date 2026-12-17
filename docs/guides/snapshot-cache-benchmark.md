# How much snapshot storage should a pool keep?

**Start with the defaults.** A pool can keep four idle arrays, up to
4 MiB each and 16 MiB combined. It allocates storage only as calls need
it. If four callers each use a 3 MiB snapshot, the pool keeps 12 MiB
after they finish. Raising the limit to eight arrays left the same
12 MiB idle in this benchmark.

## Set a budget on one pool

The same methods work on `TSimpleThreadPool`, `TProducerConsumerThreadPool`
and `GlobalThreadPool`. Set the limits on the pool you pass to
`ParallelForEach`. Other pools keep their own settings. The examples
use `const MiB = 1024 * 1024`.

```pascal
// Up to four idle arrays, 6 MiB combined, 4 MiB per array.
Pool.ConfigureSnapshotCache(4, 6 * MiB, 4 * MiB);
specialize ParallelForEach<TOrder>(Orders, @ProcessOrder, ListSnapshot, 0, Pool);

Info := Pool.SnapshotCacheInfo;  // Info is TSnapshotCacheInfo from ThreadPool.Loops
WriteLn(Info.IdleBuffers, ' idle arrays using ', Info.IdleBytes, ' bytes');
```

[Run the complete example](recipes.md#limit-snapshot-storage) ·
[Interpret hits and misses](snapshot-stats-benchmark.md) ·
[Look up the API](../reference/tasks-api.md#snapshot-cache-settings)

| To do this | Call |
| --- | --- |
| Keep at most two buffers with the default byte limits | `Pool.ConfigureSnapshotCache(2)` |
| Keep up to four buffers within 6 MiB | `Pool.ConfigureSnapshotCache(4, 6 * MiB)` |
| Allow a single 8 MiB buffer | `Pool.ConfigureSnapshotCache(1, 8 * MiB, 8 * MiB)` |
| Release idle arrays and turn off reuse | `Pool.ConfigureSnapshotCache(0)` |
| Restore all defaults | `Pool.ConfigureSnapshotCache` |

Each call sets **all three limits**. Omitted arguments take their default
values. You can change the settings while workers are active. The pool
trims idle arrays immediately and checks the new limits as active buffers
return. A call that started with a temporary array releases it as usual.
To measure a new configuration on its own, call `Pool.ResetSnapshotCacheStats`
after configuring it. This preserves the remaining idle arrays.

## Which limit matters?

![Four 3 MiB arrays fit the default budget. Two slots or a 6 MiB budget each allow two arrays. A 2 MiB individual cap excludes every 3 MiB array.](../assets/snapshot-cache-limits.svg)

- **Buffer count** limits how many arrays can wait for the next pass.
  Start with the number of [overlapping calls](concurrent-thread-list-benchmark.md)
  you expect. A single call can use many workers with just one array.
- **Total bytes** limit what one pool holds between passes. A 6 MiB
  budget fits two 3 MiB arrays or all four 512 KiB arrays in this test.
- **Bytes per buffer** control which sizes qualify. Use this limit to
  keep an occasional large batch from displacing smaller arrays.
  The minimum eligible size remains 64 KiB.

The limits apply to **idle element storage**. Active calls can allocate
additional arrays. A smaller budget never drops entries or forces callers
to wait for an idle buffer. `IdleBytes` includes [spare capacity](resizing-thread-list-benchmark.md).
It excludes allocator overhead and referenced data. The pool releases
[managed strings](managed-thread-list-benchmark.md) before caching an array.

## What did the pool retain?

Four callers shared one list and one pool. The plain records describe
131,072 blocks and occupy **3 MiB per snapshot**. The 32,768 two-string
records occupy **512 KiB per snapshot** on Win64. The last two columns
show the largest amount of idle storage observed after a measured group.
All sizes are in MiB.

| Setting | Slots | Total limit | Each limit | Plain idle | Two-string idle |
| --- | ---: | ---: | ---: | ---: | ---: |
| Off | 0 | 0 | 0 | 0 | 0 |
| One slot | 1 | 16 | 4 | 3 | 0.5 |
| Two slots | 2 | 16 | 4 | 6 | 1 |
| 1 MiB total | 4 | 1 | 4 | 0 | 1 |
| 6 MiB total | 4 | 6 | 4 | 6 | 2 |
| 2 MiB each | 4 | 16 | 2 | 0 | 2 |
| Default | 4 | 16 | 4 | 12 | 2 |
| Eight slots | 8 | 32 | 8 | 12 | 2 |

**For a smaller memory budget**, try the 6 MiB total. For plain records
it halved idle storage from 12 to 6 MiB. The median writer wait went
from 1.46 to 3.23 ms. Both settings held all four
two-string snapshots in just 2 MiB.

**For more than four slots**, check how much overlap you get first.
The eight-slot setting retained the same four arrays as the default.
Small timing differences between settings that kept the same arrays
can reflect scheduling variation.

## How long did other threads wait?

![With reuse off versus default settings, median writer waits changed from 4.72 to 1.46 ms for plain records and from 6.39 to 4.95 ms for two-string records.](../assets/snapshot-cache-waits.svg)

Compared with disabling reuse, the defaults reduced median writer wait
by **69.0% for plain records** and **22.5% for two-string records**.
Each caller copies under the list lock. The two readers and two writers
start when the first copy finishes, so they can still wait behind the
other three copies. Their wait starts at `LockList` and ends when it returns.

## How quickly did the four calls finish?

Median elapsed time with reuse off versus defaults went from
**28.88 to 27.57 ms** for plain records and **68.40 to 67.86 ms** for
two-string records. The biggest difference was in lock waits. Compare
settings within each workload because the two workloads process
different amounts of data.

Timing cells give **median / 95th percentile in milliseconds**. Each row
covers 80 groups of four calls and 160 requests per role. All four
calls overlapped in every measured group.

### Plain records

| Setting | All four calls | Reader wait | Writer wait |
| --- | ---: | ---: | ---: |
| Off | 28.88 / 30.53 | 4.66 / 5.27 | 4.72 / 5.27 |
| One slot | 27.68 / 29.47 | 4.51 / 5.13 | 4.40 / 5.21 |
| Two slots | 27.14 / 29.35 | 3.44 / 3.97 | 3.47 / 3.97 |
| 1 MiB total | 28.65 / 30.70 | 4.67 / 5.52 | 4.65 / 5.54 |
| 6 MiB total | 27.28 / 29.32 | 3.25 / 4.03 | 3.23 / 4.04 |
| 2 MiB each | 28.66 / 31.08 | 4.71 / 5.54 | 4.71 / 5.49 |
| Default | 27.57 / 30.57 | 1.46 / 1.89 | 1.46 / 1.87 |
| Eight slots | 27.55 / 29.40 | 1.42 / 1.84 | 1.41 / 1.85 |

### Two-string records

| Setting | All four calls | Reader wait | Writer wait |
| --- | ---: | ---: | ---: |
| Off | 68.40 / 69.81 | 6.39 / 10.14 | 6.39 / 9.84 |
| One slot | 68.44 / 70.42 | 6.50 / 9.59 | 6.53 / 9.59 |
| Two slots | 68.21 / 70.37 | 5.90 / 8.95 | 5.89 / 8.94 |
| 1 MiB total | 68.16 / 69.73 | 5.78 / 8.12 | 5.83 / 8.59 |
| 6 MiB total | 67.68 / 69.26 | 4.51 / 6.59 | 4.47 / 6.53 |
| 2 MiB each | 67.80 / 69.10 | 4.51 / 6.39 | 4.64 / 6.58 |
| Default | 67.86 / 69.30 | 4.75 / 6.61 | 4.95 / 6.58 |
| Eight slots | 67.82 / 69.53 | 4.52 / 6.86 | 4.58 / 6.88 |

## Reproduce the comparison

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --snapshot-cache
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --snapshot-cache`.

| Setting | Recorded runs |
| --- | --- |
| Machine | Windows x64, Intel Core i7-11800H, 16 logical processors |
| Build | Free Pascal 3.2.2, Lazarus Release, `-O3` |
| Workers | Four checksum workers with automatic chunks. Eight separate threads host the callers and clients. |
| Input per caller | Plain records cover 8 MiB in 64-byte blocks. Two-string records cover 16 MiB in 512-byte blocks. |
| Clients | Two readers inspect entries. Two writers swap distinct pairs in the shared list. |
| Order | Eight settings rotate through every position. Each turn clears the cache, warms once, then measures five groups. Two complete runs. |
| Total time | From releasing the four callers until the last returns, including capture, CRC-32 and cleanup. Setup, warm-up and verification are outside the timer. |
| Statistics | Windows performance counter. Pool the samples from both runs. Use the median of the middle pair and the nearest-rank 95th percentile. |

The benchmark verified separate checksums for **5,120 calls**, checked
the readers and writer swaps, and recorded idle count and bytes after
each group. All **5,120 lock requests** began before their group finished.
The benchmark observed all four callers inside `ParallelFor` at once in
each of the 1,280 groups. It did not pause workers to force overlap.

[First run](../../benchmarks/snapshot-cache-win64.txt) ·
[Repeat run](../../benchmarks/snapshot-cache-repeat-win64.txt) ·
[Benchmark code](../../benchmarks/SharedListBenchmark.pas) ·
[Cache implementation](../../src/ThreadPool.Loops.pas)
