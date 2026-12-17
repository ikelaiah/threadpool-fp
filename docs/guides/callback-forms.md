# Callback Forms

Use `@` to pass a procedure or object method. Choose its parameter by
what the callback needs to work on.

| Work | Example | Parameter |
| --- | --- | --- |
| A file from a `TStringList` | `ParallelForEach(Files, @ProcessFile)` | `const FileName: string` |
| A typed thread list | `specialize ParallelForEach<Integer>(Numbers, @Visit)` | `Value: Integer` |
| A row of an image | `ParallelFor(0, Height - 1, @FilterRow)` | `Row: Integer` |
| One background job | `Pool.Queue(@Refresh)` | None |

See the [collection guide](ranges.md#work-with-items-directly) for
arrays, records and typed lists.

## Queue and submit callbacks

`ThreadPool.Types` defines four callback types for `Queue` and `Submit`.

```pascal
TThreadProcedure      = procedure;
TThreadMethod         = procedure of object;
TThreadProcedureIndex = procedure(Index: Integer);
TThreadMethodIndex    = procedure(Index: Integer) of object;
```

| Form | Queue call | Index? | Object state? |
| --- | --- | --- | --- |
| Plain procedure | `Pool.Queue(@DoWork)` | no | no |
| Object method | `Pool.Queue(@Worker.DoWork)` | no | yes |
| Indexed procedure | `Pool.Queue(@ProcessItem, Index)` | yes | no |
| Indexed object method | `Pool.Queue(@Worker.ProcessItem, Index)` | yes | yes |

`TryQueue`, `Submit` and `TrySubmit` accept the same four forms.
`SubmitRange` and `ParallelFor` accept the two indexed forms. The pool
passes each index to your callback. See [Tasks & Batches](tasks-and-batches.md).

## Keep method targets alive

An object method carries a pointer to its instance. The pool does not
own that instance. Keep it alive until the callback has finished.

```pascal
Worker := TWorker.Create;
try
  GlobalThreadPool.Queue(@Worker.DoWork);
  GlobalThreadPool.WaitForAll; // wait before freeing the callback target
  WriteLn(Worker.ResultData);
finally
  Worker.Free;
end;
```

Freeing the object before `WaitForAll` is an access-violation hazard, because
a worker may call the method after the object is gone. The same rule applies
to `Submit` and to method targets used by an `OnError` handler.

## Objects you create inside a callback

If a callback creates an object for its own use, free it in a `finally`
block inside that callback. See [Thread Safety](thread-safety.md) when
multiple workers share state.

## Passing structured data

Use `ParallelForEach` when each call needs a record. For example, if
`Orders` is an array of `TOrder`, declare `procedure ProcessOrder(Order: TOrder)`
and pass the array directly.

```pascal
specialize ParallelForEach<TOrder>(Orders, @ProcessOrder);
```

If you need a batch handle, use an indexed callback with `SubmitRange`.
Keep `Orders` and the method target alive until the batch finishes.

```pascal
Batch := Pool.SubmitRange(@Worker.ProcessOrderAt, Low(Orders), High(Orders));
Batch.WaitFor;
```

Here `Worker.ProcessOrderAt(Index: Integer)` reads `Orders[Index]`.
Check `Batch.FailedCount` and `Batch.CancelledCount` before using the results.

## Related

- [Simple Thread Pool](simple-thread-pool.md)
- [Tasks & Batches](tasks-and-batches.md)
- [Common Recipes](recipes.md) contains compiled, tested callback programs.
