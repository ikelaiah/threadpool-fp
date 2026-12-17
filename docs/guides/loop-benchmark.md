# When does a parallel loop pay off?

A four-worker `ParallelFor` processed a 4K frame in **16.40 ms** on this
machine. A serial `for` took **55.32 ms**. For a 64 × 64 thumbnail, the
serial loop took about a third of the time of either parallel loop.

All three loops ran the same Sobel edge filter. Each call reads three rows
of a grayscale image and writes the edge strength for one row.

For a loop over a collection, see the [ParallelForEach benchmark](foreach-benchmark.md).
It compares `for..in`, `ParallelFor` and `ParallelForEach` on the same blocks.

## Measured results

![Serial speed is 1×. ParallelFor and SubmitRange reached 0.35× and 0.37× on thumbnails, 3.40× and 3.29× at 1080p, and 3.37× and 3.14× at 4K.](../assets/loop-speedup.svg)

The table shows the **median time per frame** across nine samples. Lower
times are better. The chart divides serial time by each parallel time,
so values above 1× indicate a speedup.

| Input | Serial `for` | `ParallelFor` | `SubmitRange` + wait |
| --- | ---: | ---: | ---: |
| 64 × 64 | 26.48 µs | 75.42 µs | 71.12 µs |
| 1920 × 1080 | 14.10 ms | 4.15 ms | 4.28 ms |
| 3840 × 2160 | 55.32 ms | 16.40 ms | 17.60 ms |

[All nine rounds for each size](../../benchmarks/loops-win64.txt) ·
[Benchmark source](../../benchmarks/LoopBenchmark.pas)

**For a thumbnail**, there are only 3,844 interior pixels. Scheduling
16 chunks and waiting for the workers costs more than the time saved.
For a collection of small images, try one index per image and a serial
loop over its rows. That alternative would need its own measurement.

**For full-size frames**, both parallel forms delivered over 3× the
serial throughput. Their timings overlap. At 1080p, `ParallelFor` ranged
from 3.78 to 4.83 ms and `SubmitRange` from 3.55 to 5.24 ms per frame.
These results give little reason to choose between the two based on speed.

## What the index does

In this filter the index is the source row number. An image with 1,080 rows
has indexes 0 through 1,079. The filter needs one neighbour above and one
below, so the loop covers rows 1 through 1,078.

```pascal
// The caller supplies each row number.
for Row := 1 to Height - 2 do
  FilterRow(Row);

// The pool supplies the same row numbers.
Pool.ParallelFor(1, Height - 2, @FilterRow);
```

![At the first 1080p chunk boundary, row 68 reads rows 67 through 69 and row 69 reads rows 68 through 70. They write separate output rows.](../assets/loop-row-index.svg)

The first chunk ends at row 68. The next starts at row 69. Both can read
the same pixels because the input never changes. Each writes a different
part of a separate output buffer. The diagram labels output rows by the
source row they represent. The filter omits the one-pixel border.

`Row` is the same `Integer` argument you might call `Index` in another
program. The worker that gets row 69 can finish before the worker that
gets row 68. Each still knows exactly where to put the result.

## Which call should I use?

Use `ParallelFor` when the next line needs the finished image. It calls
`SubmitRange` internally, waits for its own chunks, and reports a failed
chunk on the calling thread.

Use `SubmitRange` if you can do something useful before waiting, need a
timeout, or want to inspect individual chunks. For a fair comparison the
benchmark waits immediately and checks for failures.

```pascal
Batch := Pool.SubmitRange(@FilterRow, 1, Height - 2);
Batch.WaitFor;
if Batch.FailedCount <> 0 then
  raise Exception.Create('Filtering failed');
```

See [parallel loops and ranges](ranges.md) for the complete contract.

## How to reproduce the run

From the repository root, build in Release mode and run on an idle machine.

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --loops
```

On Windows, use `.\benchmarks\ThreadPoolBenchmark.exe --loops`.

| Setting | Recorded run |
| --- | --- |
| Machine | Intel Core i7-11800H, 16 logical processors, Windows x64 |
| Compiler | Free Pascal 3.2.2, Lazarus Release build, `-O3` |
| Pool | One reused `TSimpleThreadPool` with four workers |
| Chunking | Automatic, 16 chunks per frame for both parallel methods |
| Clock | Windows performance counter, elapsed wall time |
| Frames per sample | 4,096 thumbnails, 16 HD frames or 4 UHD frames |
| Order | One warm-up frame per method and size, then nine rounds with each method going first three times |

The benchmark generates a repeatable grayscale texture in memory. Each
3 × 3 neighbourhood yields horizontal and vertical gradients. The filter
stores `Abs(GX) + Abs(GY)` as a 16-bit value. Every method uses the same
row procedure, input and output buffers.

Timing includes processing, submission, waiting, and the parallel failure
checks. It excludes pool creation, input generation, allocation of image
buffers, validation and printing. Each sample processes the same frame
repeatedly. Its elapsed time divided by the frame count gives one observation.
The middle of the nine observations is the reported median.

Before each sample the output is filled with an impossible gradient value.
Afterward the entire final frame is compared with a serial reference.
Every comparison passed. The measurements describe an in-memory filter on
one machine. File access, decoding and encoding would change end-to-end
timings.
