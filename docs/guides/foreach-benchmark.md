# How fast is ParallelForEach?

`ParallelForEach` now reads arrays directly. In a backup-style workload
that computes one CRC-32 per block, its median time was **within 1.8% of
`ParallelFor`** across three ways of dividing 8 MiB. Choose the loop by
what your callback needs. Use `ParallelForEach` for the record itself and
`ParallelFor` for its position.

## What did removing the copy save?

The biggest change came with 131,072 small records. The old loop copied
all 24 bytes of each record before starting any workers. That meant
allocating, copying and releasing **3 MiB per call** on Win64.

To measure that cost, `--foreach-compare` rotates three methods in a single
run. The snapshot method explicitly copies the records one by one, as the
old implementation did, then calls the current `ParallelForEach`. All three
methods use the same pool, data and checksum routine.

![Nine samples of 131,072 records. The snapshot median was 8.00 ms, direct ParallelForEach took 6.38 ms and ParallelFor took 6.31 ms.](../assets/foreach-snapshot.svg)

| Block size | Copy + `ParallelForEach` | `ParallelForEach` | `ParallelFor` | Copy avoided |
| --- | ---: | ---: | ---: | ---: |
| 64 B | 8.00 ms | 6.38 ms | 6.31 ms | 3 MiB |
| 4 KiB | 7.93 ms | 7.93 ms | 7.90 ms | 48 KiB |
| 128 KiB | 8.10 ms | 8.06 ms | 8.13 ms | 1.5 KiB |

At 64 bytes per block, direct access cut median time by **20.2%** and
finished **1.1%** behind `ParallelFor`. Every direct sample beat every
snapshot sample. For larger blocks there were far fewer records to copy
and the sample ranges overlapped.

[All nine rounds with the explicit copy](../../benchmarks/foreach-compare-win64.txt)

## How does it compare with for..in?

The separate `--foreach` run keeps the serial baseline. The chart divides
the serial median by each parallel median for the same 8 MiB batch.

![ParallelForEach and ParallelFor reached 3.27× and 3.33× serial speed at 64 B, 3.85× and 3.84× at 4 KiB, and 3.85× and 3.86× at 128 KiB.](../assets/foreach-speedup.svg)

**Median time per batch** across nine samples. The last column shows the
percentage change in time from `ParallelFor` to `ParallelForEach`, calculated
before rounding. A positive value means the item loop took longer.

| Blocks in 8 MiB | `for..in` | `ParallelFor` | `ParallelForEach` | Difference |
| --- | ---: | ---: | ---: | ---: |
| 131,072 × 64 B | 25.08 ms | 7.53 ms | 7.66 ms | +1.7% |
| 2,048 × 4 KiB | 31.35 ms | 8.17 ms | 8.14 ms | −0.4% |
| 64 × 128 KiB | 31.37 ms | 8.12 ms | 8.15 ms | +0.3% |

**For a 1 KiB batch** of just 16 × 64 B blocks, `for..in` took **3.03 µs**,
`ParallelFor` took **109.84 µs** and `ParallelForEach` took **110.74 µs**.
With one block per task, scheduling and waiting outweighed the benefits
of parallel work.

In the [original snapshot run](../../benchmarks/foreach-win64.txt), the
64-byte case took 25.5% longer than `ParallelFor`. The indexed baseline
also changed between runs, from 6.46 ms to 7.53 ms. Use the comparison
within a single run above to estimate the cost of copying.

[All nine rounds with direct access](../../benchmarks/foreach-direct-win64.txt) ·
[Pascal workload](../../benchmarks/ForEachBenchmark.pas) ·
[Timing code](../../benchmarks/LoopTimings.pas)

## What each callback receives

Each block record points to the bytes to read and the slot for its
checksum. The three loops call the same `Checksum` method.

```pascal
// Serial. The for..in loop supplies each record.
for Block in FBlocks do
  Checksum(Block);

// Indexed. ChecksumAt(Index) calls Checksum(FBlocks[Index]).
FPool.ParallelFor(0, High(FBlocks), @ChecksumAt);

// By item. Zero selects automatic chunking on the same pool.
specialize ParallelForEach<TBlock>(FBlocks, @Checksum, 0, FPool);
```

`TBlock` is a custom record, so this example uses the generic overload.
For common types such as a string array or `TStringList`, use
`ParallelForEach(Files, @ProcessFile)`. See the [collection guide](ranges.md#work-with-items-directly).

**Keep the array alive and unchanged until the call returns.** Each worker
reads a record from the original array and receives the callback argument
by value. Each record points to its own output slot, so workers can write
the checksums independently. A large record may still cost more to pass
by value. See the [list benchmark](list-benchmark.md) for the same workload
on a typed list with and without a snapshot.

## Reproduce the measurement

From the repository root, run a Release build on an idle machine.

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --foreach
./benchmarks/ThreadPoolBenchmark --foreach-compare
```

On Windows, use `.\benchmarks\ThreadPoolBenchmark.exe` with the same flags.

| Setting | Recorded run |
| --- | --- |
| System | Windows x64, Intel Core i7-11800H, 16 logical processors |
| Build | Free Pascal 3.2.2, Lazarus Release, `-O3`, FPC `CRC` unit |
| Pool | One reused `TSimpleThreadPool` with four workers and 16 automatic chunks per batch |
| Input | Repeatable in-memory byte stream, seed 42, one independent CRC-32 per block |
| Sampling | One warm-up batch per method and size, then nine rounds with each method going first three times |
| Batches per sample | 8,192 for 1 KiB and eight for 8 MiB |
| Clock | Windows performance counter, elapsed time divided by the number of batches |

Timing includes dispatch and completion waits. The explicit snapshot
trial also includes allocation, copying and release. Both runs exclude
pool creation, input generation, reference checksums and validation.
They reuse the buffers and measure only the in-memory checksum stage.

Before each sample the harness sets every output to the complement of its
expected checksum. After the last batch it compares **every slot** against
the serial reference. All checks passed. Timings depend on the machine
and the shape of the data.

For an example that writes results by row number and can return a batch
handle, see the [image filter benchmark](loop-benchmark.md).
