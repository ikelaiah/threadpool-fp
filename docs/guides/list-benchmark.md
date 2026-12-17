# How fast is ParallelForEach on lists?

For 131,072 small records, `ParallelForEach` took **7.03 ms** with
`ReadOnlyList` and **9.02 ms** with the default snapshot. Skipping the
copy cut median time by **22%**. `ParallelFor` took **7.18 ms** on the
same list. The two direct loops had overlapping sample ranges.

This test measures one stage of a backup program. A worker reads a block
of bytes and writes its CRC-32 checksum into a separate result slot.
All four methods traverse one `Generics.Collections.TList<TBlock>`.
The input, outputs and checksum routine are identical for each method.

## When does the copy matter?

![Median times for an 8 MiB batch. At 64 bytes per block the two direct loops take about 7 ms, the snapshot takes 9 ms and the serial loop takes 26 ms. At larger block sizes all three parallel loops take about 8 ms.](../assets/list-times.svg)

`ReadOnlyList` and `Snapshot` are the two `ParallelForEach` columns.
Times are medians of 12 samples. Lower is better.

| Blocks in 8 MiB | `for..in` | `ParallelFor` | `ReadOnlyList` | Snapshot |
| --- | ---: | ---: | ---: | ---: |
| 131,072 × 64 B | 25.83 ms | 7.18 ms | 7.03 ms | 9.02 ms |
| 2,048 × 4 KiB | 31.32 ms | 8.11 ms | 8.10 ms | 8.17 ms |
| 64 × 128 KiB | 31.33 ms | 8.14 ms | 8.18 ms | 8.16 ms |

**Many small records.** Each 24-byte record holds the input pointer,
block size and output pointer. Copying 131,072 records adds a 3 MiB
temporary array on Win64. The direct loop avoided that allocation and
finished in 6.71–8.36 ms. The snapshot took 8.56–10.50 ms.

**Fewer, larger blocks.** At 4 KiB the snapshot holds just 48 KiB of
records. At 128 KiB it holds 1.5 KiB. The two `ParallelForEach` medians
differed by less than 1% in both cases. If you need the snapshot, there
was little benefit to giving it up here.

**Tiny batch.** With 16 blocks of 64 bytes, `for..in` took **3.17 µs**.
`ParallelFor` took 80.35 µs, direct `ParallelForEach` took 80.82 µs and
the snapshot took 80.49 µs. For this little work, use the serial loop.

## Choosing a list mode

For a stable `TStringList`, the direct call is short.

```pascal
ParallelForEach(Files, @ProcessFile, ReadOnlyList);
```

For the typed list in the benchmark, the last two arguments select
automatic chunking and the same four-worker pool for every parallel run.

```pascal
// Default snapshot
specialize ParallelForEach<TBlock, TBlockList>(FList, @Checksum, 0, FPool);

// Direct reads
specialize ParallelForEach<TBlock, TBlockList>(FList, @Checksum, ReadOnlyList, 0, FPool);
```

Use direct access only when the list stays alive and unchanged and
its getters support concurrent reads. `ReadOnlyList` takes no lock.
For shared pointer lists, the `Classes.TThreadList` overload holds the
list lock through completion by default. Pass `ListSnapshot` to release
it before callbacks start. See [TThreadList contention](thread-list-benchmark.md)
for pointer lists or [the same records with concurrent writers](typed-thread-list-benchmark.md)
for `TThreadList<TBlock>`. See [reading lists safely](ranges.md#reading-lists-safely)
for the access rules.

## Reproduce the run

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --foreach-list
```

On Windows, use `.\benchmarks\ThreadPoolBenchmark.exe --foreach-list`.

| Setting | Recorded run |
| --- | --- |
| Host | Windows x64, Intel Core i7-11800H, 16 logical processors |
| Build | Free Pascal 3.2.2, Lazarus Release, `-O3` |
| Pool | One reused `TSimpleThreadPool` with four workers and 16 automatic chunks |
| Input | Repeatable in-memory byte stream, seed 42, one CRC-32 per block |
| Timing | Windows performance counter, elapsed time divided by batches per sample |
| Batches per sample | 1,024 for the tiny batch and eight for each 8 MiB case |
| Order | One warm-up per method and size, then 12 rounds with each method in each position three times |

Timing includes traversal, dispatch, waits and the default mode's snapshot
allocation, copy and release. It excludes setup, list construction,
validation and disk I/O. Before each sample the benchmark sets every
result to the complement of its reference checksum. After the last batch
it checks every slot. All checks passed.

[Raw samples](../../benchmarks/foreach-list-win64.txt) ·
[Workload](../../benchmarks/ForEachBenchmark.pas) ·
[Timing code](../../benchmarks/LoopTimings.pas) ·
[Array comparison](foreach-benchmark.md)
