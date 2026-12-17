# Parallel loops and ranges

Choose the callback by asking what one iteration needs.

| I need… | Call | Callback receives |
| --- | --- | --- |
| The item itself | `ParallelForEach(Files, @ProcessFile)` | One file name |
| A position to write to | `ParallelFor(0, High(Squares), @Square)` | One index |
| Time to do other work before waiting | `Batch := Pool.SubmitRange(@FilterRow, 0, Height - 1)` | One row number |

## Work with items directly

With `ThreadPool.Simple` in `uses`, the same callback works for an array
of strings and a `TStringList`. For example, a serial loop over file names
becomes a single call.

```pascal
// Serial
for FileName in Files do
  ProcessFile(FileName);

// Parallel
ParallelForEach(Files, @ProcessFile);
```

Declare `procedure ProcessFile(const FileName: string)` or pass an object
method such as `@Importer.ProcessFile`. Each entry gets its own call, even
if two names match. Calls may finish in any order. Read the results on the
next line. Try the [complete CSV example](../../examples/documentation/14_parallel_for_each.pas)
to see how to update a shared counter safely.

**Arrays** are read directly. Keep the array alive and unchanged until the
call returns. This includes code running on other threads. Do not resize
the array, replace it or write to its elements during the loop. If you need
a separate copy of a dynamic array, make one explicitly with `Copy(Items)`.

To replace array elements in place, use `ParallelFor` with an index.
Assigning to a callback's local value leaves the original element unchanged.

### Reading lists safely

Choose based on who can change the list. Each call waits for its own
workers. Keep referenced objects alive and synchronize any shared writes.
Two entries can point to the same object.

| Situation | Call | What happens |
| --- | --- | --- |
| Ordinary list or a custom getter | `ParallelForEach(Files, @Visit)` | The caller copies the entries once before dispatch. |
| Stable list with concurrent readers | `ParallelForEach(Files, @Visit, ReadOnlyList)` | Workers read each entry directly. |
| Typed thread list | `specialize ParallelForEach<Integer>(Numbers, @Visit)` | Pass each integer directly. Both locking modes are available. |
| `Classes.TThreadList` must stay unchanged | `ParallelForEach(Shared, @VisitPointer)` | Hold the lock until all callbacks finish. |
| `Classes.TThreadList` needs to stay available | `ParallelForEach(Shared, @VisitPointer, ListSnapshot)` | Copy pointers under the lock and release it before dispatch. |

**Default snapshot.** For `TStrings`, `Classes.TList` and ordinary indexed lists,
keep the list stable while the caller copies it. The copy is shallow. A snapshot
is useful when a getter must run on the calling thread, such as a UI-bound
property. It cannot make a concurrent write during the copy safe.

**Direct reads.** Use `ReadOnlyList` from `ThreadPool.Simple` when you own
a list such as `TStringList` and can leave it unchanged. Every indexed
getter must support simultaneous reads from worker threads. The option
takes no lock. Keep the list alive and prevent all writes, including adds,
deletes, sorting and replacement, until the call returns. If the getter
updates a cache or touches UI state, keep the default snapshot.

```pascal
ParallelForEach(Files, @ProcessFile, ReadOnlyList);
Pool.ParallelForEach(Files, @Importer.ProcessFile, ReadOnlyList, 32);
```

Try the [compiled CSV example](../../examples/documentation/14_parallel_for_each.pas)
or compare the [list timings](list-benchmark.md) and [array timings](foreach-benchmark.md).

### Choosing a TThreadList mode

For a typed thread list, add `Generics.Collections` and `ThreadPool.Simple`
to `uses`. Your callback receives a value of type `T`. For example, declare
`procedure AddAmount(Amount: Integer)` for `specialize TThreadList<Integer>`.
Only the **item type** goes between the angle brackets on the call.

```pascal
// Default. Keep the live list fixed for the whole loop.
specialize ParallelForEach<Integer>(Pending, @AddAmount);

// Snapshot. RemoveSmallOrder may take the list lock.
specialize ParallelForEach<Integer>(Pending, @RemoveSmallOrder, ListSnapshot);

// Use an object method on a private pool, 32 entries per chunk.
specialize ParallelForEach<Integer>(Pending, @Worker.Visit, ListSnapshot, 32, Pool);
```

The [typed example](../../examples/documentation/16_typed_thread_list.pas)
sums the amounts, removes small orders, then sums the remaining amounts.
The same pattern works for strings and records. Declare the callback
parameter by value, including for `string`. The loop visits each stored
entry once on success. Set the list's `Duplicates` property to `dupAccept`
before adding values if repeated entries should be kept.

If you already have a `Classes.TThreadList`, use `procedure VisitPointer(Item: Pointer)`.

```pascal
ParallelForEach(Shared, @VisitPointer);
Pool.ParallelForEach(Shared, @Worker.VisitPointer, ListSnapshot, 32);
```

**Keep the default** when the live list must stay fixed, the work is
short and other callers can wait. This avoids a copy. The caller holds
the exclusive lock until the workers finish, even when a callback fails.
Keep callbacks, error handlers and other jobs on the target pool independent
of that lock. A worker waiting for the list can deadlock the caller.

**Choose `ListSnapshot`** when other threads need prompt access, or when
a callback calls a locking method such as `Pending.Remove`. The caller
copies each entry under the lock, then unlocks before submitting any work.
Later additions are outside this pass. Removing or reordering entries
leaves the snapshot unchanged. The loop still waits for completion.

**What stays alive?** The snapshot retains managed values such as strings
and copies records using ordinary Pascal assignment. A record containing
an object reference still refers to the same object. Keep objects and
pointer targets alive until the loop returns, even after removing their
entries. Synchronize writes to shared data in either mode.

See the [pointer example](../../examples/documentation/15_thread_list_snapshot.pas)
and the [lock timeline and measured waits](thread-list-benchmark.md).

Every pass copies the current entries. Even if the
[list shrinks or grows](resizing-thread-list-benchmark.md), callbacks
see exactly the entries present at capture.

By default a pool keeps up to four idle arrays for
[overlapping calls](concurrent-thread-list-benchmark.md). Snapshots
from 64 KiB through 4 MiB can reuse an array of the same type.
See [snapshot cache settings](snapshot-cache-benchmark.md) to change
the count and byte limits.

For [strings and records with string fields](managed-thread-list-benchmark.md),
the pool releases the references before returning the array. For
[plain records](typed-thread-list-benchmark.md) it copies the entries
in bulk.

### Records and typed lists

For other array types, tell Free Pascal the item type. For an ordinary indexed list,
also supply the list type. The generic callbacks take the item by value.

```pascal
// Orders is an array of TOrder. ProcessOrder takes (Order: TOrder).
specialize ParallelForEach<TOrder>(Orders, @ProcessOrder);

// TIntList = specialize TFPGList<Integer> from FGL.
// AddNumber takes (Value: Integer).
specialize ParallelForEach<Integer, TIntList>(Numbers, @AddNumber);

// If Numbers stays unchanged, skip the snapshot.
specialize ParallelForEach<Integer, TIntList>(Numbers, @AddNumber, ReadOnlyList);
```

The generic forms use the global pool by default. Pass the chunk size
and pool last to choose your own workers. Zero selects automatic chunking.

```pascal
specialize ParallelForEach<TOrder>(Orders, @ProcessOrder, 0, Pool);
specialize ParallelForEach<Integer, TIntList>(Numbers, @AddNumber, ReadOnlyList, 0, Pool);
```

See the [callback signatures](../reference/tasks-api.md#parallelforeach)
for the built-in array and list types.

## Why does ParallelFor take an index?

It is the `I` in a normal `for` loop. The caller supplies the first and
last values. The pool supplies the current value to each call.

```pascal
// Serial
for I := Low(Squares) to High(Squares) do
  Square(I);

// Parallel
ParallelFor(Low(Squares), High(Squares), @Square);
```

`Square(Index: Integer)` receives its own copy of the number. The name
`Index` is yours to choose. For an image you might call it `Row`, for a
list of files `FileNumber`. It identifies a piece of work. A single worker
can process many different indexes.

You can ignore the parameter if every iteration does the same thing. For
a standalone job with no index, use `Pool.Queue(@DoWork)` or
`Pool.Submit(@DoWork)`. Avoid a shared counter to select the next item.
Two workers could read the same value.

## A loop you can read in order

```pascal
ParallelFor(1, 6, @Square, 2);
```

![The caller splits indexes 1 through 6 into three pairs, then reads the six squares after all three chunks finish.](../assets/parallel-for.svg)

The last argument groups two indexes into each task, called a **chunk**.
A worker runs the indexes within its chunk in ascending order. Any available
worker can take the next chunk. The pair 5 and 6 could finish first.

The [complete example](../../examples/documentation/13_parallel_for.pas)
leaves out the chunk size so the pool chooses it. Each iteration writes
one array element. The caller prints the array after the loop, so both
versions produce the same line.

```text
Squares = 1 4 9 16 25 36
```

## Choose where to wait

| Call | What you can do next |
| --- | --- |
| `ParallelFor(First, Last, @Visit)` | Read results immediately. Uses `GlobalThreadPool` from `ThreadPool.Simple`. |
| `Pool.ParallelFor(First, Last, @Worker.Visit)` | Read results or free the callback target if no other jobs use it. |
| `Pool.SubmitRange(@Visit, First, Last)` | Keep a batch handle, cancel pending chunks, or wait with a timeout. |

Each blocking loop waits only for its own chunks. Unrelated jobs may still be
running. Avoid blocking the UI thread while a loop runs.

```pascal
Batch := Pool.SubmitRange(@Worker.Visit, First, Last);
PrepareReportHeader;
Batch.WaitFor;
if Batch.FailedCount = 0 then
  PrintResults;
```

Declare `Batch` as `IThreadPoolTaskBatch` from `ThreadPool.Tasks`. Keep
`Worker` and its data alive until the batch finishes. Check `CancelledCount`
too if your application cancels tasks.

## Choose a chunk size

Start with automatic chunking. Measure a representative workload before
changing the size. For very small jobs, an ordinary serial loop can be faster.
See the [image filter benchmark](loop-benchmark.md) for a case where this
changes between thumbnails and full-size images.

| Argument | Behaviour |
| --- | --- |
| Omitted or zero | At most `ThreadCount * 4` tasks for the entire range |
| Positive | That many indexes per chunk, with a shorter final chunk if necessary |
| Negative | Raises `EArgumentOutOfRangeException` |
| `First > Last` with a valid size | No callbacks. `SubmitRange` returns an empty batch. |

For example, four workers processing 200,000 indexes create 16 automatic
chunks of 12,500 indexes each. Smaller chunks can help if the last few
indexes cost much more than the first ones. Each chunk adds a queue entry
and a task handle.

## What if one iteration fails?

In the diagram, suppose `Square(3)` raises. That chunk stops before index 4.
The other chunks continue. Treat the array as incomplete.

- `ParallelFor` and `ParallelForEach` wait for all chunks and then raise `EParallelForError` on the caller. The message identifies the first failed chunk in range order and includes its error text.
- `SubmitRange` lets you inspect each chunk with `Batch[I].State` and `Batch[I].ErrorMessage`. Waiting on a batch does not raise a loop error.
- All three calls record worker errors in the pool. Catch errors inside the callback if every index must be attempted.

## Avoid nested waits

Call `ParallelFor` and `ParallelForEach` from outside the target pool. If every worker waited
for another loop on the same pool, nobody could run the queued chunks.
Both pools reject this case with `EThreadPoolDeadlock`.

The bounded pool also rejects a nonempty `SubmitRange` from its own workers.
An external producer can submit more chunks than the queue holds. It waits
for space as workers take chunks.

See [task contracts](../reference/tasks-api.md), [cancellation](cancellation.md)
and [thread safety](thread-safety.md).
