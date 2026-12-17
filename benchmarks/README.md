# ThreadPool benchmark

## Measure snapshot cache statistics

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --snapshot-stats
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --snapshot-stats`.
Four callers share a four-worker pool and a list with two readers and two
writers. The test warms two slots, then four, for each record type.
Each of 12 paired rounds alternates which case runs first.

- `Read = 0` times the calls with automatic counters.
- `Read = 1` adds one `SnapshotCacheInfo` read per caller before it
  records completion.
- `Hits`, `Misses` and `Evicts` are changes for one group of four calls.
  `Idle_bytes` is current capacity. `Peak_bytes` is the peak since warm-up.
  Verification reads before and after the group are outside the timer.

The command measures the current executable. The two saved series also
include the same workload compiled before counters were added. Those
rows end at `Idle_bytes`.

[Results and diagrams](../docs/guides/snapshot-stats-benchmark.md) ·
[First series](snapshot-stats-win64.txt) ·
[Reverse order](snapshot-stats-repeat-win64.txt) ·
[Benchmark code](SharedListBenchmark.pas)

## Choose a snapshot cache budget

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --snapshot-cache
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --snapshot-cache`.
Four callers use the same list and checksum pool. Two readers and two
writers request the lock after the first copy. Eight configurations
rotate through all positions. Each turn clears the cache, warms it once,
then times five groups of calls. `Idle` and `Idle_bytes` report the
retained buffer count and element capacity after each group. The other
columns follow the concurrent benchmark below.

[Results and diagrams](../docs/guides/snapshot-cache-benchmark.md) ·
[First run](snapshot-cache-win64.txt) ·
[Repeat run](snapshot-cache-repeat-win64.txt) ·
[Benchmark code](SharedListBenchmark.pas)

## Run concurrent snapshots on one pool

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --concurrent-thread-list
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --concurrent-thread-list`.
One, two and four callers process the same list on a four-worker pool.
A second pool hosts the callers, two readers and two writers. It needs
eight threads, so the machine must expose at least four logical processors.

`Total_ms` runs from releasing the callers to the last return. `R1_us`
through `W2_us` measure lock acquisition. `Late` counts requests made
after the last call finished. `Overlap` is 1 if every call was inside
`ParallelFor` at the same time. The command measures the compiled
implementation. The saved data includes the previous executable too.

[Results and diagrams](../docs/guides/concurrent-thread-list-benchmark.md) ·
[Raw samples](concurrent-thread-list-win64.txt) ·
[Shared benchmark code](SharedListBenchmark.pas)

## Resize a shared list between passes

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --resizing-thread-list
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --resizing-thread-list`.
Each list starts with 131,072 entries, shrinks to half, then grows to
three quarters and back to full size. Four workers checksum the live
blocks while two readers and two writers request the lock. The benchmark
checks the results and confirms that inactive blocks stay untouched.

Compare `Fresh` with `Copy` for new versus reused snapshot storage.
Compare either with `Mixed` for the cost of holding the lock while the
workers run. Resizing and verification are outside the timer.

[Results and diagrams](../docs/guides/resizing-thread-list-benchmark.md) ·
[Raw samples](resizing-thread-list-win64.txt) ·
[Shared benchmark code](SharedListBenchmark.pas)

## Measure snapshots of strings and records with strings

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --managed-thread-list
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --managed-thread-list`.
The benchmark checks 8 MiB of data using a manifest of paths such as
`backup/007/part-042`, first as strings and then as records with separate
directory and filename fields. Two readers and two writers compete with
the checksum loop.

- `Mixed` holds the lock throughout processing. `Indexed` reproduces
  the original getter. `Fresh` uses direct assignment into a new array.
  `Copy` calls the current `ListSnapshot` overload. Compare `Fresh` with
  `Copy` to isolate the effect of buffer reuse.
- The 2,048-entry batches fall below the reuse threshold on Win64.
  The 131,072-entry batches qualify. The final tables time creation and
  cleanup separately on a stable list. Every repeated capture checks
  that the pool returned the warmed array.

[Results and diagrams](../docs/guides/managed-thread-list-benchmark.md) ·
[First run](managed-reuse-win64.txt) ·
[Repeat run](managed-reuse-repeat-win64.txt) ·
[Before reuse](managed-thread-list-win64.txt) ·
[Manifest workload](ManifestWorkload.pas) ·
[Shared benchmark code](SharedListBenchmark.pas)

## Compare locked and snapshot modes on a typed thread list

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --typed-thread-list-compare
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --typed-thread-list-compare`.
Each pass uses two readers and two writers on a `TThreadList<TBlock>`.
Compare `Mixed` (locked), `Indexed` (the previous snapshot) and `Copy`
(the current `ListSnapshot`). The last two batches have the same 8 MiB
of input but different numbers of records.

- `Loop_ms` includes the wait for checksum workers and any snapshot copy.
- `Block0_ms` measures the delay until the callback for block zero signals
  the clients. In snapshot mode the copy is already complete by then.
- `R1_us`, `R2_us`, `W1_us` and `W2_us` measure each client's lock wait.
  The summary pools the two readers and the two writers separately.

The final 3 MiB copy test isolates snapshot creation. `Indexed` reads
one entry at a time. `Fresh` allocates a new array. `Reuse` refreshes an
idle array from the same pool. Each copy is checked outside the timer.

Use `--typed-thread-list` for the original six cases, including controls
with no competing clients, readers only and writers only.

[Results and diagrams](../docs/guides/typed-thread-list-benchmark.md) ·
[Raw comparison](typed-thread-list-compare-win64.txt) ·
[Before optimization](typed-thread-list-win64.txt) ·
[Shared benchmark code](SharedListBenchmark.pas)

## Measure contention on a shared pointer list

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --thread-list
```

On Windows, use `.\benchmarks\ThreadPoolBenchmark.exe --thread-list`.
The [shared list benchmark](SharedListBenchmark.pas) runs CRC-32 on a
`TThreadList` while a separate pool reads and reorders entries. Clients
start at the first block. The output reports loop time in milliseconds,
`LockList` waits in microseconds and uncontended lock pairs in nanoseconds.
`Late` counts requests started at or after loop completion.

Compare `Idle` and `Mixed` for the caller's cost under contention. Compare
`Mixed` and `Copy` for the impact on other threads. The timer includes the
pointer copy in `Copy`, which calls `ParallelForEach` with `ListSnapshot`.
This case allows writers to reorder the original
while checksum workers use the copy. All pointed-to data stays alive.

[Results and diagrams](../docs/guides/thread-list-benchmark.md) ·
[Raw Windows run](thread-list-snapshot-win64.txt) ·
[Earlier manual-copy run](thread-list-win64.txt) ·
[Shared checksum workload](ChecksumWorkload.pas)

## Compare loops over a typed list

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --foreach-list
```

On Windows, use `.\benchmarks\ThreadPoolBenchmark.exe --foreach-list`.
The [list benchmark](../docs/guides/list-benchmark.md) rotates four methods
over the same stable `TList<TBlock>`. It compares `for..in`, `ParallelFor`
and both `ParallelForEach` modes. The `ReadOnlyList` column measures
direct reads. The `Snapshot` column includes the default copy.
See the [12 rounds and median per batch](foreach-list-win64.txt).

## Compare loops over an array

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --foreach
./benchmarks/ThreadPoolBenchmark --foreach-compare
```

On Windows, use `.\benchmarks\ThreadPoolBenchmark.exe --foreach`. The
[checksum benchmark](ForEachBenchmark.pas) compares `for..in`, `ParallelFor`
and `ParallelForEach` using FPC's `CRC` unit. It processes a tiny batch and
then the same 8 MiB buffer split three ways. Each loop writes one CRC-32
per block. Workers read the array directly. The timer includes dispatch
and all waits. An incorrect checksum fails the run.

Use `--foreach-compare` to measure the cost of copying the records. It
runs the three 8 MiB cases with an explicit snapshot plus `ParallelForEach`
in place of the serial loop. The copy and its release are timed alongside
the two direct loops. See the [same-run comparison](foreach-compare-win64.txt).

See the [results and diagrams](../docs/guides/foreach-benchmark.md),
[direct array timings](foreach-direct-win64.txt),
[earlier snapshot timings](foreach-win64.txt) and [shared timing code](LoopTimings.pas).
Both array modes report median wall time across nine rounds.

## Compare loops on image processing

```sh
lazbuild --build-mode=Release --build-all benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --loops
```

On Windows, use `.\benchmarks\ThreadPoolBenchmark.exe --loops`. The
[loop benchmark](LoopBenchmark.pas) times a serial `for`, `ParallelFor` and
`SubmitRange` plus completion on a Sobel edge filter. It prints the nine
samples and median in milliseconds per frame for each resolution. Lower
times are better. A mismatched image fails the run.

Read the [illustrated comparison](../docs/guides/loop-benchmark.md) or
inspect the [recorded Windows run](loops-win64.txt). To compare a new
machine, keep the worker count and release flags fixed and run while the
machine is idle. Keep new samples separate from the published run.

## Measure queue and submission overhead

Run the release build on an otherwise idle machine. Use `--table` to
compare both pools side by side. Omit it for the existing `key=value`
output used by scripts.

```sh
lazbuild --build-mode=Release benchmarks/ThreadPoolBenchmark.lpi
./benchmarks/ThreadPoolBenchmark --table
```

On Windows, run `.\benchmarks\ThreadPoolBenchmark.exe --table`.

## Read the results

Every row uses four workers per pool. The bounded queue holds 1,024 items.
Each measured burst verifies the number of completed callbacks.

| Row | What the time includes |
| --- | --- |
| Queue | Enqueue and complete 20,000 callbacks |
| Submit | Same workload with an observable task per callback |
| Submit per index | Create and finish 200,000 individual indexed tasks on Simple |
| SubmitRange | Process the same 200,000 indexes in automatic chunks |
| Idle start | Mean delay from submission to callback start over 10 trials |

**Read across** to compare pools on the same workload. **Read down** the
Simple column to compare individual submissions with chunks. The callbacks
increment a shared counter, so the results include contention on that counter.

A dash marks an unmeasured case. `<1 tick` means `GetTickCount64` did
not advance during the measurement. Treat a zero in the raw output the
same way. Avoid computing speedups from these readings.

## Compare runs

For comparisons with v0.7.0 and v0.8.x, use the legacy queue and idle fields;
the tracked and range APIs did not exist in those releases.

Run each version several times on the same otherwise-idle machine and compare
medians. Debug logging must be disabled in both versions so console I/O is not
included in the scheduler measurement.

Use five runs and avoid absolute millisecond thresholds on shared CI runners. The v0.9.0 release budget
allows at most a 10% regression in the legacy queue medians and expects the
Simple chunked range case to be at least 5x faster than individual tracked
indexed submissions.
