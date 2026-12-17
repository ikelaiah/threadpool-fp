# ThreadPool.Tasks API

`ThreadPool.Tasks` adds observable task handles, batches, chunked ranges, and
pending-work cancellation to both thread pools. It requires Free Pascal 3.2.2
or later and uses only FCL units.

On Unix-like systems, `cthreads` must remain the first unit in the program's
`uses` clause.

```pascal
uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  ThreadPool.Tasks, ThreadPool.Simple;
```

The existing v0.8 `Queue` API remains available. Use `Submit` when one piece of
work needs a handle; use `Queue` for the smallest fire-and-forget path.

## Individual tasks

Both `TSimpleThreadPool` and `TProducerConsumerThreadPool` provide four
`Submit` overloads matching the existing callback forms:

```pascal
function Submit(AProcedure: TThreadProcedure): IThreadPoolTask;
function Submit(AMethod: TThreadMethod): IThreadPoolTask;
function Submit(AProcedure: TThreadProcedureIndex;
  AIndex: Integer): IThreadPoolTask;
function Submit(AMethod: TThreadMethodIndex;
  AIndex: Integer): IThreadPoolTask;
```

The returned interface manages its own lifetime. It does not own or retain the
pool and remains readable after the pool has been shut down and freed.

```pascal
Task := Pool.Submit(@DoWork);

if not Task.WaitFor(250) then
  WriteLn('Task has not finished')
else
  case Task.State of
    ttsCompleted: WriteLn('Done');
    ttsFailed: WriteLn('Failed: ', Task.ErrorMessage);
    ttsCancelled: WriteLn('Cancelled');
  end;
```

### Task states

| State | Meaning |
| --- | --- |
| `ttsPending` | Accepted but no worker has claimed it |
| `ttsRunning` | A worker won the start transition |
| `ttsCompleted` | Callback returned normally |
| `ttsFailed` | Callback raised an exception |
| `ttsCancelled` | Cancellation won before worker start |

`IsFinished` is true for completed, failed, and cancelled tasks.

### Waiting

```pascal
Task.WaitFor;                         // no deadline
Finished := Task.WaitFor(100);        // milliseconds
Finished := Task.WaitFor(0);          // immediate check
Finished := Task.WaitFor(THREADPOOL_INFINITE);
```

A `True` result means that the task reached any terminal state. Waiting does
not re-raise a worker exception; inspect `State` and `ErrorMessage`.

Multiple threads may observe or wait for the same task. Completion events are
created lazily only when unfinished work is actually waited on.

A callback cannot wait for its own task handle. That would prevent its terminal
transition, so the library raises `EThreadPoolDeadlock` instead. The same guard
also protects an `OnError` handler that tries to wait for the failing task.

### Failure reporting

A failed submitted task reports its message in two places:

- the task's `ErrorMessage`; and
- the existing pool-level `LastError`, `Errors`, and `OnError` API.

`OnError` still runs synchronously on the worker. A task becomes terminal after
the error callback returns, preserving the existing completion behaviour.

## Timeout-aware submission

Each callback form also has a `TrySubmit` overload:

```pascal
if not Pool.TrySubmit(@DoWork, 50, Task) then
  WriteLn('Queue remained full for 50 ms');
```

For indexed callbacks, the order is callback, index, timeout, output task:

```pascal
Accepted := Pool.TrySubmit(@ProcessItem, I, 50, Task);
```

On the bounded Producer-Consumer pool, `False` means that admission reached its
deadline, and the output task is `nil`. `Submit` uses the same bounded
compatibility timeout as `Queue` and raises `EQueueFullException` on expiry.

The Simple pool is unbounded, so `TrySubmit` normally returns `True` and its
timeout exists for API symmetry. Both pools raise `EThreadPoolShutdown` if
shutdown has begun.

## Cancelling pending work

```pascal
if Task.Cancel then
  WriteLn('The callback will not run')
else
  WriteLn('The task had already started or finished');
```

`Cancel` is a single-winner state transition:

```text
pending -> running -> completed or failed
   |
   +-----> cancelled
```

- It returns `True` only for `pending -> cancelled`.
- It is safe to call repeatedly.
- It never terminates a worker or interrupts a running callback.
- Cancellation is not an error and does not fire `OnError`.

A cancelled item remains as a tombstone until a worker reaches its queue
position. Its handle is terminal immediately and its callback is skipped. In a
bounded queue, the tombstone can occupy its slot briefly; v0.9 deliberately
avoids an expensive queue-wide removal scan.

If a submitted object method cannot be cancelled because it is running, keep
the callback target alive until the task finishes. A successful cancellation
guarantees that the callback will not be invoked.

## Batches

Create a batch and add handles from either pool:

```pascal
Batch := NewThreadPoolTaskBatch;
for I := 0 to High(Items) do
  Batch.Add(Pool.Submit(@ProcessItem, I));

if not Batch.WaitFor(1000) then
  WriteLn('Some tasks remain');
```

`IThreadPoolTaskBatch` provides:

| Member | Meaning |
| --- | --- |
| `Add(Task)` | Add one non-nil task handle |
| `WaitFor` | Wait indefinitely for the current snapshot |
| `WaitFor(TimeoutMS)` | Wait using one overall deadline |
| `CancelPending` | Attempt every pending cancellation; return wins |
| `Count` | Number of entries |
| `FinishedCount` | Completed, failed, or cancelled entries |
| `FailedCount` | Failed entries |
| `CancelledCount` | Cancelled entries |
| `Tasks[Index]` | Read an individual handle |

An empty batch is already finished. `WaitFor` snapshots the entries at call
entry; tasks added concurrently are included in a later wait. Adding the same
handle twice creates two entries. Count properties are thread-safe snapshots,
but tasks can change state immediately after a count is read.

## ParallelFor

Both concrete pool classes provide these overloads. `ThreadPool.Simple`
also exports them as free procedures that use `GlobalThreadPool`. They were
added in v0.10.0. The two existing pool interfaces are unchanged.

```pascal
procedure ParallelFor(AFirstIndex, ALastIndex: Integer;
  AProcedure: TThreadProcedureIndex; AChunkSize: Integer = 0); overload;
procedure ParallelFor(AFirstIndex, ALastIndex: Integer;
  AMethod: TThreadMethodIndex; AChunkSize: Integer = 0); overload;
```

The loop waits for its own range. Bounds and chunk sizes follow
`SubmitRange` below. A nil callback raises `EArgumentException`. A nonempty
loop on a worker of its target pool raises `EThreadPoolDeadlock`. Shutdown
rejects new nonempty ranges with `EThreadPoolShutdown`.

A failing iteration ends its chunk. When all chunks finish, the caller
receives `EParallelForError` from `ThreadPool.Tasks` with the one-based
number and message of the first failed chunk in range order. Earlier or
unrelated pool errors do not affect this call. See the
[illustrated loop guide](../guides/ranges.md).

## ParallelForEach

`ParallelForEach(Items, @Visit[, ChunkSize])` uses `GlobalThreadPool` from
`ThreadPool.Simple`. Both concrete pools expose the same overloads as
`Pool.ParallelForEach`. Each accepts a procedure or an object method.

| Collection | Callback declaration |
| --- | --- |
| Static or dynamic array of `Integer` | `procedure Visit(Item: Integer)` |
| Static or dynamic array of `string`, `TStrings` or `TStringList` | `procedure Visit(const Item: string)` |
| `Classes.TList` or `Classes.TThreadList` | `procedure Visit(Item: Pointer)` |

For custom types, use a standalone generic procedure from `ThreadPool.Simple`
with `procedure Visit(Item: T)` or its method equivalent.

```pascal
specialize ParallelForEach<T>(Items, @Visit);
specialize ParallelForEach<T>(Shared, @Visit, ChunkSize, Pool);
specialize ParallelForEach<T>(Shared, @Visit, ListSnapshot, ChunkSize, Pool);
specialize ParallelForEach<T, TListType>(List, @Visit, ChunkSize, Pool);
specialize ParallelForEach<T, TListType>(List, @Visit, ReadOnlyList, ChunkSize, Pool);
```

All generic forms take an optional chunk size (default `0`) followed by
an optional concrete pool (`nil` selects the global pool). Use the
standalone procedure even when supplying a pool.

| Source | Type arguments | Default | Optional mode after callback |
| --- | --- | --- | --- |
| Array of `T` | `<T>` | Direct reads | None |
| `Generics.Collections.TThreadList<T>` | `<T>` | Locked | `ListSnapshot` |
| Ordinary indexed list, e.g. `TFPGList<T>` or `Generics.Collections.TList<T>` | `<T, TListType>` | Snapshot | `ReadOnlyList` |

An ordinary indexed list needs `Count` and a zero-based default indexed
property returning `T`. A typed thread list supplies its own locking API.

- Array overloads borrow the original storage for the duration of the call.
  Keep the array alive and unchanged, including through any aliases. A
  by-value callback still receives its own item value.
- `TStrings`, `Classes.TList` and ordinary indexed lists default to a shallow
  snapshot. Exclude writers while the caller copies the entries.
- Pass `ReadOnlyList` from `ThreadPool.Simple` immediately after the
  callback to skip the copy. This is `laReadOnly` of `TListAccess` in
  `ThreadPool.Loops`. The default is `laSnapshot`. Direct access has
  no internal lock. Keep the list alive and unchanged and use only
  getters safe for concurrent reads. Getter exceptions in direct mode
  are worker failures.
- `Classes.TThreadList` and `Generics.Collections.TThreadList<T>` hold
  the list lock through completion by default. Callbacks, error handlers
  and other work on the target pool must not wait for that lock.
- Pass `ListSnapshot` immediately after the callback to copy the entries
  under lock and release it before submitting work. Live entries occupy
  `Count * SizeOf(T)` bytes of array storage, with `T = Pointer`
  for `Classes.TThreadList`. Normal assignment rules apply to managed
  values. The snapshot is shallow. Later list changes do not change the
  captured entries.
- Both thread list types share the pool's [snapshot cache](#snapshot-cache-settings).
  Each active call owns a separate array. Only the captured count reaches
  callbacks. See [concurrent snapshots](../guides/concurrent-thread-list-benchmark.md)
  and [changing list sizes](../guides/resizing-thread-list-benchmark.md).
- Unmanaged entries use a bulk copy. Managed entries use normal Pascal
  assignment. Strings and ordinary records whose only managed fields are
  strings can reuse storage. Each call releases every string and clears
  the array before returning it to the pool, including on callback failure.
  Other managed types and records with custom management operators get
  fresh arrays. See the [managed snapshot benchmark](../guides/managed-thread-list-benchmark.md).
- `ListSnapshot` is the `ThreadPool.Simple` alias for `tlmSnapshot`.
  `TThreadListMode` in `ThreadPool.Loops` also defines `tlmLocked`, the
  default. Both modes reject a worker of the same pool with
  `EThreadPoolDeadlock` before locking, even for an empty list.
- Keep referenced objects, pointers and the callback target valid until
  return. Synchronize writes to any shared data.
- A successful call visits every position once, including duplicates and
  nil pointer entries. An empty collection makes no calls. A nil list
  or callback raises `EArgumentException`. A nil dynamic array is empty.
- The maximum count is `High(Integer)`. A larger count or a negative chunk
  size raises `EArgumentOutOfRangeException`.
- The loop uses `ParallelFor` internally. The same chunking, wait, shutdown,
  same-pool and error rules apply. A failed item skips the rest of its
  chunk. The caller receives `EParallelForError` after the other chunks finish.

See the [collection guide](../guides/ranges.md#reading-lists-safely)
for examples and [TThreadList mode selection](../guides/ranges.md#choosing-a-tthreadlist-mode).

## Snapshot cache settings

`TSimpleThreadPool` and `TProducerConsumerThreadPool` inherit these methods
from `TThreadPoolLoopBase` in `ThreadPool.Loops`. They also apply to
`GlobalThreadPool`. Each pool has independent settings.

```pascal
procedure ConfigureSnapshotCache(AMaxBuffers: Integer = 4;
  AMaxIdleBytes: Int64 = 16 * 1024 * 1024;
  AMaxBufferBytes: SizeInt = 4 * 1024 * 1024);
function SnapshotCacheInfo: TSnapshotCacheInfo;
procedure ResetSnapshotCacheStats;
```

| Argument | Default | What it limits |
| --- | ---: | --- |
| `AMaxBuffers` | 4 | Number of idle arrays across all eligible item types |
| `AMaxIdleBytes` | 16 MiB | Combined capacity of idle arrays in bytes |
| `AMaxBufferBytes` | 4 MiB | Capacity of a single reusable array in bytes |

Each call replaces all three settings. Omitted arguments use their
defaults. Call `Pool.ConfigureSnapshotCache` with no arguments to reset
them. Zero in any position disables retention and releases idle arrays.
Negative values raise `EArgumentOutOfRangeException` before anything changes.

`SnapshotCacheInfo` returns a consistent copy of `MaxBuffers`, `MaxIdleBytes`
and `MaxBufferBytes`, plus `IdleBuffers: Integer` and `IdleBytes: Int64`.
Bytes count element capacity, including spare slots. They exclude array
headers, allocator overhead, referenced data and active calls. The same
record includes [per-pool statistics](#snapshot-cache-statistics).

- Snapshots smaller than 64 KiB, above either byte limit or of unsupported
  types use temporary arrays. Limits never truncate a list.
- The pool takes the smallest fitting idle array of the same type. If
  necessary, it grows the largest one of that type to the requested
  count or 1.5 times its previous capacity, whichever is larger, within
  both byte limits. New arrays start at the requested count.
- Live changes immediately remove oversized idle arrays, then evict the
  oldest returns until the remaining arrays fit. Active snapshots finish
  normally. Reusable buffers must meet the current limits when returned.
  A call that started with a temporary array always releases it.
- The settings affect `ListSnapshot` for thread lists only. Locked
  traversal, ordinary lists, workers and queue capacity are unchanged.

[Compiled example](../guides/recipes.md#limit-snapshot-storage) ·
[Measurements for eight settings](../guides/snapshot-cache-benchmark.md)

## Snapshot cache statistics

Read `Pool.SnapshotCacheInfo` once to get the limits, current usage and
counters together. The record is declared in `ThreadPool.Loops`. The
following fields are `Int64` and start at zero on each pool.

| Field | Meaning since creation or the last statistics reset |
| --- | --- |
| `Hits` | Eligible lookups that found a same-type array with enough capacity. |
| `Misses` | Eligible lookups that need new element storage, including growth. |
| `GrowthMisses` | The subset of misses where the pool found a smaller array of the right type. |
| `Evictions` | Idle arrays removed to satisfy the count or byte limits, including manual changes. |
| `PeakIdleBytes` | Largest total capacity retained between calls, after enforcing the limits. |

Locked traversal, ordinary lists, disabled caching and ineligible
snapshots do not count as lookups. Growth replaces element storage
without counting an eviction. An active buffer that can no longer
return after a limit change never entered the idle cache and adds no
eviction. A hit still copies the current entries.

`ResetSnapshotCacheStats` clears the event counts and starts the peak at
the current `IdleBytes`. It preserves the settings and idle arrays.
Changing settings does not reset the counters, so a historical peak can
exceed today's budget. Lookups count at capture, even if a callback
later fails. Returns count when the workers finish. A reset during a
call can put those events in different measurement intervals.

[Read a worked example and the overhead benchmark](../guides/snapshot-stats-benchmark.md)

## Chunked ranges

`SubmitRange` submits an inclusive integer range and returns a populated batch:

```pascal
RangeTasks := Pool.SubmitRange(@ProcessItem, 0, High(Items));
RangeTasks.WaitFor;
```

Procedure and object-method indexed callbacks are supported. Bounds follow
Pascal's `for I := First to Last` convention:

- `First > Last` returns an empty batch;
- `AChunkSize = 0` selects automatic chunking;
- `AChunkSize > 0` selects that many indexes per queued task; and
- a negative chunk size raises `EArgumentOutOfRangeException`.

Automatic mode creates at most `ThreadCount * 4` chunks. Range arithmetic uses
64-bit intermediates, so valid `Integer` bounds do not overflow while chunks
are calculated.

If submission fails partway through a range, the pool cancels pending chunks
and waits for running callbacks before propagating the submission error.
Completed callbacks may already have changed your data. Avoid retrying the
whole range unless repeating that work is safe.

One batch entry represents one chunk. Cancelling a pending entry skips the
whole chunk; a running chunk finishes. Smaller explicit chunks trade queue
overhead for finer cancellation and load balancing.

If an index callback raises, that chunk stops and becomes failed while other
chunks continue. Catch exceptions inside the callback when every index must be
attempted.

The bounded pool rejects `SubmitRange` from one of its own workers with
`EThreadPoolDeadlock`. Blocking a fixed worker set while it tries to feed its
own full queue can otherwise starve the pool. Submit bounded ranges from a
coordinating thread. The coordinating call may wait for queue space until all
of its small set of chunks has been accepted.

## Capability interface

New interface-oriented code can depend on `IThreadPoolTaskSource`. It describes
the common `Submit`, `TrySubmit`, and `SubmitRange` surface implemented by both
pools.

The v0.8 `IThreadPool` interface and GUID are unchanged. This is intentional:
third-party `IThreadPool` implementations continue to compile without adding
v0.9 methods.

## Examples

See [`examples/TaskCoordination`](../../examples/TaskCoordination/TaskCoordination.lpr) for individual
waiting, batches, ranges, state inspection, and best-effort pending
cancellation in one small program.

Two production-shaped examples show how those pieces fit into complete
workflows:

- [`CoordinatedFileBackup`](../../examples/CoordinatedFileBackup/CoordinatedFileBackup.lpr) submits one observable task per file, reports batch progress, reacts to a critical failure, cancels only work that has not started, and waits before releasing callback-owned state.
- [`ParallelLogAnalyzer`](../../examples/ParallelLogAnalyzer/ParallelLogAnalyzer.lpr) analyzes 100,000 records with automatic range chunking, uses the range batch as a phase barrier, then coordinates independent report sections as a second batch.
