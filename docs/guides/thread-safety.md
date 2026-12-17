# Thread Safety

## What producers can do concurrently

- Submit work from multiple producer threads. For loops and bounded ranges, submit from outside the target pool.
- Read `LastError`, `Errors`, `ErrorCount`, `ThreadCount`, `State`, `QueueCount`, `QueueCapacity`, `QueueLoadFactor`, and `BackpressureConfig` from any thread.
- Wait on the same task or batch from multiple threads.
- Call `WaitForAll` from a different thread than the one submitting work.
- Assign and read `OnError` (protected by the error lock).

## List traversal

`ReadOnlyList` is a promise that the list stays alive and unchanged and
that its getters can run concurrently. Coordinate writers outside the
call.

For `Classes.TThreadList` and `Generics.Collections.TThreadList<T>`, the
caller holds the list lock through completion by default. A callback or
other job needed by the loop must never wait for that lock. Pass
`ListSnapshot` after the callback to release the lock before dispatch.
The snapshot retains managed values such as strings. Keep any referenced
objects alive until return, even if entries are removed.
See [choosing a TThreadList mode](ranges.md#choosing-a-tthreadlist-mode)
and measured waits for [typed records](typed-thread-list-benchmark.md)
and [pointers](thread-list-benchmark.md).

## Hazards to avoid

- **Waiting for your own pool to drain.** A worker calling `WaitForAll` counts as outstanding work itself. A nonempty `ParallelFor` on the same pool raises `EThreadPoolDeadlock`.

- **Freeing a callback target before the callback finished.** A queued method reference keeps using the object; freeing it is a use-after-free. Wait for completion first.
- **Freeing `GlobalThreadPool`.** The unit owns it and frees it at exit.
- **Calling `Shutdown` from the pool's own worker.** The library raises `EThreadPoolShutdown` instead.
- **Calling `SubmitRange` from a bounded pool worker.** Raises `EThreadPoolDeadlock`.
- **A callback waiting on its own task.** Raises `EThreadPoolDeadlock`.
- **Mutating `WorkQueue` directly.** Bypasses completion accounting and can break `WaitForAll`.
- **Assuming shared state is protected.** The pool protects its own internals, not your data. Objects touched by more than one callback need their own synchronization (critical sections, `TThreadList`, atomics, or the RTL's thread helper units).

## Execution order

Workers take queued items in FIFO order. They can finish in any order.
Write independent results into separate array elements, then read those
elements after the matching wait succeeds.

## What WaitForAll guarantees

A successful wait means the outstanding count reached zero. Another
producer can submit a new job before the waiting thread resumes.
Stop producers first if you need the pool to stay idle, or use `Shutdown`
to close admission permanently. A timeout leaves the work running.

## Worker exceptions

- An exception inside a callback is caught by the worker.
- It is recorded in `LastError` (most recent) and `Errors` (oldest-first, capped at `MAX_STORED_ERRORS = 1000`), and reported through `OnError`.
- Other jobs continue. `ParallelFor` reports a failed loop on the caller with `EParallelForError` after all chunks finish.
- For submitted tasks, the message is also stored in `Task.ErrorMessage`.
- `OnError` runs synchronously on the worker that caught the failure, outside the pool's error lock. Handler exceptions are contained: they cannot terminate a worker or skip completion accounting.
- **There is no execution deadline.** A callback (or `OnError` handler) that blocks keeps its worker occupied and delays `WaitForAll`/`Shutdown`.

## Task state transitions

Each task transition (`pending -> running -> completed/failed`, or
`pending -> cancelled`) happens under a task-level lock, so exactly one of the
worker's start transition and a caller's cancel transition wins.

- `Cancel` succeeds only from `ttsPending`.
- A task can never be both run and cancelled; the loser sees `False`/skip.
- Cancelled callbacks never start; running callbacks are never interrupted.

## Submission and shutdown race

Admission and shutdown are serialized: `BeginQueue`/`EndQueue` and
`BeginShutdown`/`FinishShutdown` share a lifecycle lock. Either a submission
completes and is drained, or shutdown wins and the submission raises
`EThreadPoolShutdown`. There is no lost accounting between the two paths.

## Callbacks submitting more work

A Simple worker may queue more work. Avoid waiting for children on the
same pool. If every worker waits, no worker is free to run the children.

On a bounded pool, `Queue` and `Submit` wait for space up to the configured
deadline. An infinite `TryQueue` or `TrySubmit` can block all the workers.
For nested submissions, prefer a zero timeout and handle rejection.
Submit nonempty bounded ranges from a separate producer.

## Timeout semantics

All timeouts are milliseconds measured from the start of the call:

| Value | Meaning |
| ---: | --- |
| `0` | Immediate attempt or state check |
| finite | Maximum wait from call entry |
| `THREADPOOL_INFINITE` | No deadline |

`THREADPOOL_INFINITE = High(Cardinal)` (see
[Types & Interfaces](../reference/types-and-interfaces.md)).

## Thread-count reality

`TThread.ProcessorCount` is read once at startup, may count logical cores, and
does not change at run time. Treat the resulting worker count as approximate
guidance for `QueueCount` budgets and chunk sizing, not a precise parallel
budget.

## Related

- [Lifecycle & Shutdown](lifecycle-and-shutdown.md)
- [Cancellation](cancellation.md)
- [Contracts & Limitations](../reference/contracts-and-limitations.md)
