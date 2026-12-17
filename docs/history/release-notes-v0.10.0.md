# ThreadPool for Free Pascal v0.10.0

Use `ParallelForEach` when a worker needs a value. Use `ParallelFor`
when it needs a position, such as the row to write in an output image.
Both calls wait for their own work, so the next line can use the results.

## Choose a loop

Add `ThreadPool.Simple` to `uses`. On Unix, keep `cthreads` first.

| If one worker needs… | Call | Try it |
| --- | --- | --- |
| A file name | `ParallelForEach(Files, @CountCsv)` | [Count CSV files](../../examples/documentation/14_parallel_for_each.pas) |
| An output index | `ParallelFor(Low(Squares), High(Squares), @Square)` | [Fill an array](../../examples/documentation/13_parallel_for.pas) |
| A typed value from a shared list | `specialize ParallelForEach<Integer>(Pending, @AddAmount)` | [Process orders](../../examples/documentation/16_typed_thread_list.pas) |

Keep `SubmitRange` when you need to overlap other work, inspect individual
chunks or cancel pending work. The [loop guide](../guides/ranges.md)
explains chunk size and when to wait.

## Share a list safely

Arrays are read in place. Ordinary lists are copied on the caller unless
you pass `ReadOnlyList`. Keep direct inputs stable and use getters that
support concurrent reads. Protect an ordinary list from writes during copying.

For `Classes.TThreadList` and `Generics.Collections.TThreadList<T>`, the
caller normally holds the lock until all workers finish. This saves a copy.
If another job needs that lock to finish, or writers need access during
processing, take a snapshot.

```pascal
specialize ParallelForEach<Integer>(Pending, @RemoveSmallOrder, ListSnapshot);
```

The caller copies the entries under lock, then unlocks before dispatch.
The snapshot keeps strings alive. Keep objects and pointer targets alive
yourself until the call returns. See the [thread safety guide](../guides/thread-safety.md).

Each pool retains up to four idle snapshot arrays by default, with limits
of 4 MiB per array and 16 MiB total. Active snapshots use additional memory.
`Pool.ConfigureSnapshotCache(0)` disables retention. Use
[cache statistics](../guides/snapshot-stats-benchmark.md) to decide
whether the extra storage helps your workload.

## When does it pay off?

On the four-worker Windows benchmark, the median time for a 4K Sobel
filter fell from 55.32 ms to 16.40 ms. For a 64 × 64 thumbnail, a serial
loop finished sooner. Measure your own inputs before choosing a loop.

![ParallelFor speedup rose from 0.35× on a thumbnail to 3.37× at 4K.](../assets/loop-speedup.svg)

[See the measurements and reproduce the test](../guides/loop-benchmark.md)

## Upgrading from v0.9.1

- Rebuild the Lazarus package and dependent units. If you copy sources
  manually, include `ThreadPool.Loops.pas`. Both concrete pools now inherit
  through `TThreadPoolLoopBase`, a descendant of `TThreadPoolBase`.
  Code comparing `ClassParent` directly should use `InheritsFrom`.
- `IThreadPool` and `IThreadPoolTaskSource` keep their methods and GUIDs.
  Existing `Queue`, `Submit`, `TrySubmit` and `SubmitRange` calls still work.
- A failed range submission now waits for running chunks before raising.
  A callback raising an object outside the `Exception` hierarchy now records
  a failure. In a blocking loop, a failed chunk stops and the remaining
  chunks finish before the caller receives `EParallelForError`.
- Call blocking loops from outside the pool. A worker starting a nonempty
  loop on its own pool receives `EThreadPoolDeadlock`.
