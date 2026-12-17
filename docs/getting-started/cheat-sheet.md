# ThreadPool for Free Pascal — cheat sheet

Quick reference for v0.10.1. For full contracts, use the
[Simple API](../reference/simple-api.md) or
[Producer-Consumer API](../reference/producer-consumer-api.md). Task handles,
batches, ranges, and cancellation are covered by the
[Tasks API](../reference/tasks-api.md).

## Choose a pool

| Need | Use |
| --- | --- |
| Straightforward fire-and-forget work and an unbounded FIFO | `ThreadPool.Simple` |
| A ready-to-use process-wide instance | `GlobalThreadPool` from `ThreadPool.Simple` |
| Bounded memory and explicit queue saturation handling | `ThreadPool.ProducerConsumer` |
| Producer backpressure with a submission deadline | `TProducerConsumerThreadPool.TryQueue` |
| Inspect bounded queue usage | `QueueCount`, `QueueCapacity`, and `QueueLoadFactor` |
| Observe or cancel one pending task | `Submit` and `IThreadPoolTask` |
| Coordinate related task handles | `IThreadPoolTaskBatch` |
| Process each value in an array or list | `ParallelForEach(Items, @ProcessItem)` |
| Work with indexes and read results immediately | `ParallelFor(First, Last, @ProcessItem)` |
| Start a range and wait later | `Pool.SubmitRange(@ProcessItem, First, Last)` |

## Import correctly

On Linux and macOS, `cthreads` must be the first unit in the program's `uses`
clause. Windows does not need it.

```pascal
uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  ThreadPool.Tasks,
  ThreadPool.Simple;  // or ThreadPool.ProducerConsumer
```

## Create a pool

```pascal
// Managed singleton; do not free it yourself.
GlobalThreadPool.Queue(@DoWork);

// Private unbounded pool.
SimplePool := TSimpleThreadPool.Create(4);

// Private bounded pool: worker count, queue capacity.
BoundedPool := TProducerConsumerThreadPool.Create(4, 1024);
```

Pass `0` as the worker count to use `TThread.ProcessorCount`. The library always
creates at least four workers; positive requests are capped at
`2 * TThread.ProcessorCount` before that minimum is applied.

## Queue work

| Task form | Call |
| --- | --- |
| Procedure | `Pool.Queue(@DoWork)` |
| Object method | `Pool.Queue(@Worker.DoWork)` |
| Indexed procedure | `Pool.Queue(@ProcessItem, Index)` |
| Indexed object method | `Pool.Queue(@Worker.ProcessItem, Index)` |

The indexed callback signatures are:

```pascal
procedure ProcessItem(Index: Integer);
procedure TWorker.ProcessItem(Index: Integer);
```

## Submit observable work

```pascal
Task := Pool.Submit(@DoWork);

if not Task.WaitFor(250) then
  WriteLn('Still pending or running')
else if Task.State = ttsFailed then
  WriteLn(Task.ErrorMessage);
```

States are `ttsPending`, `ttsRunning`, `ttsCompleted`, `ttsFailed`, and
`ttsCancelled`. `WaitFor` returns `True` for any terminal state.

```pascal
if Task.Cancel then
  WriteLn('Cancelled before worker start');
```

Cancellation never interrupts running code. A cancelled entry may remain in
the queue as a skipped tombstone until a worker reaches it.

## Coordinate a batch

```pascal
Batch := NewThreadPoolTaskBatch;
for I := 0 to High(Items) do
  Batch.Add(Pool.Submit(@ProcessItem, I));

Batch.WaitFor;
WriteLn(Batch.FinishedCount, '/', Batch.Count);
```

`Batch.CancelPending` returns the number of pending tasks it cancelled. A wait
uses the batch entries present when the call starts and one overall timeout.

## Process items directly

```pascal
ParallelForEach(FileNames, @ProcessFile);
Pool.ParallelForEach(FileNames, @Importer.ProcessFile, 10);
ParallelForEach(Files, @ProcessFile, ReadOnlyList);  // stable TStringList
```

For a string array or `TStringList`, declare `procedure ProcessFile(const FileName: string)`.
Keep arrays and `ReadOnlyList` inputs alive and unchanged until return.
Ordinary list calls take a shallow snapshot. See
[records and typed lists](../guides/ranges.md#records-and-typed-lists).

For `specialize TThreadList<Integer>` from `Generics.Collections`, declare
`procedure Visit(Value: Integer)`. The generic call needs only the item type.

```pascal
specialize ParallelForEach<Integer>(Numbers, @Visit);
specialize ParallelForEach<Integer>(Numbers, @Visit, ListSnapshot);
```

For `Classes.TThreadList`, the callback takes a pointer.

```pascal
ParallelForEach(Shared, @VisitPointer);                // Hold until done
ParallelForEach(Shared, @VisitPointer, ListSnapshot);  // Unlock before callbacks
```

Both list types hold the lock by default. Use `ListSnapshot` if a callback
needs that lock. Keep referenced data alive in either mode. See [choosing a mode](../guides/ranges.md#choosing-a-tthreadlist-mode).

## Run a parallel loop

```pascal
ParallelFor(Low(Items), High(Items), @ProcessItem);
Pool.ParallelFor(1, 100, @Worker.ProcessItem, 10);
```

Both calls wait for their own chunks. Catch `EParallelForError` from
`ThreadPool.Tasks` for callback failures. Call from outside the target pool.
See [Parallel loops and ranges](../guides/ranges.md).

## Submit a chunked range

```pascal
Batch := Pool.SubmitRange(@ProcessItem, 0, High(Items));
Batch.WaitFor;
```

Bounds are inclusive. The default chunk size `0` creates at most four chunks
per worker. Pass a positive size for explicit chunks; smaller chunks improve
load balance and cancellation granularity but add queue overhead.

## Handle bounded-queue saturation

Prefer `TryQueue` when using the Producer-Consumer pool:

```pascal
if not Pool.TryQueue(@DoWork, 50) then
  WriteLn('Queue remained full for 50 ms');
```

`Queue(...)` remains available, but it uses a bounded compatibility wait and
raises `EQueueFullException` if that wait expires. The Simple pool is unbounded,
so its `TryQueue` timeout exists for API symmetry and capacity does not time out.

## Wait and shut down

```pascal
Pool.WaitForAll;                 // wait indefinitely

if not Pool.WaitForAll(250) then
  WriteLn('Work remains after 250 ms');

Pool.Shutdown;                   // stop admission, drain, join workers
```

Timeouts are milliseconds:

| Value | Meaning |
| ---: | --- |
| `0` | Immediate attempt or state check |
| finite value | Maximum wait from call entry |
| `THREADPOOL_INFINITE` | No deadline |

After shutdown begins, `Queue` and `TryQueue` raise `EThreadPoolShutdown`.
Repeated `Shutdown` calls are safe. Do not call `Shutdown` from one of the
pool's own worker tasks.

## Read task errors

Worker exceptions are captured; they do not terminate the pool.

```pascal
var
  MessageText: string;
begin
  Pool.ClearErrors;
  Pool.Queue(@RiskyWork);
  Pool.WaitForAll;

  for MessageText in Pool.Errors do
    WriteLn(MessageText);
end;
```

- `LastError` is only the most recent message.
- `Errors` is an oldest-first snapshot, capped at `MAX_STORED_ERRORS = 1000`.
- `ErrorCount` reports the stored count.
- `ClearErrors` clears both the collection and `LastError`.
- `OnError` runs synchronously on the worker that caught the exception; keep the handler short, bounded, and thread-safe.

## Keep objects alive

```pascal
Worker := TWorker.Create;
try
  Pool.Queue(@Worker.DoWork);
  Pool.WaitForAll;  // wait before freeing the callback target
finally
  Worker.Free;
end;
```

Also remember:

- Do not free `GlobalThreadPool`; its unit owns it.
- `WaitForAll` is not an admission barrier for unrelated producers. Coordinate producers first, or use `Shutdown` to close admission before draining.
- Tasks and `OnError` callbacks have no automatic execution deadline. Add cancellation or application-level timeouts to operations that may block.

## Build and test

```bash
lazbuild package/lazarus/threadpool_fp.lpk
lazbuild tests/TestRunner.lpi
./tests/TestRunner -a -p --format=plain
```

On Windows, run `tests/TestRunner.exe` in the final command.

## More detail

- [Choose a Pool](choosing-a-pool.md)
- [Beginner Guide](beginner-guide.md)
- [Examples guide](../../examples/README.md)
- [What’s new in v0.10.1](../history/release-notes-v0.10.1.md)
- [Changelog](../../CHANGELOG.md)
