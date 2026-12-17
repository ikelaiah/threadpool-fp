<p align="center">
  <img src="docs/assets/threadpool-banner.svg" alt="ThreadPool for Free Pascal — concurrent task queue splitting across parallel worker threads" width="100%">
</p>

# 🧵 ThreadPool for Free Pascal

[![Documentation](https://img.shields.io/badge/docs-ikelaiah.github.io%2Fthreadpool--fp-8B5CF6.svg)](https://ikelaiah.github.io/threadpool-fp/)
[![Version](https://img.shields.io/badge/version-0.10.1-8B5CF6.svg)](CHANGELOG.md)
[![License: MIT](https://img.shields.io/badge/License-MIT-1E3A8A.svg)](LICENSE.md)
[![Free Pascal](https://img.shields.io/badge/Free%20Pascal-3.2.2+-3B82F6.svg)](https://www.freepascal.org/)
[![Lazarus](https://img.shields.io/badge/Lazarus-4.0+-60A5FA.svg)](https://www.lazarus-ide.org/)
[![CI](https://github.com/ikelaiah/threadpool-fp/actions/workflows/ci.yml/badge.svg)](https://github.com/ikelaiah/threadpool-fp/actions/workflows/ci.yml)
![Windows](https://img.shields.io/badge/support-Windows-F59E0B?logo=Windows)
![Linux](https://img.shields.io/badge/support-Linux-F59E0B?logo=Linux)
![No dependencies](https://img.shields.io/badge/dependencies-none-10B981.svg)
[![Part of FP Toolkit](https://img.shields.io/badge/part%20of-FP%20Toolkit-1D3EC2.svg)](https://ikelaiah.github.io/fp-toolkit/)

Run ordinary Pascal procedures on a fixed set of worker threads. Use
`ParallelForEach` to process items, `ParallelFor` to work with indexes,
`Submit` to track a background job, or `Queue` for a pool-wide wait.

[Quick start](#quick-start) · [Beginner guide](docs/getting-started/beginner-guide.md) ·
[Examples](examples/) · [Cheat sheet](docs/getting-started/cheat-sheet.md) ·
[Online manual](https://ikelaiah.github.io/threadpool-fp/)

<a id="quick-start"></a>

## 🚀 Quick start

`ParallelFor` and `ParallelForEach` wait for your loop to finish.
For v0.9.1, use [SubmitRange](#background-range).

[Release notes for v0.10.1](docs/history/release-notes-v0.10.1.md)

Run this [complete example](examples/documentation/13_parallel_for.pas) from
the repository root with Free Pascal 3.2.2 or later.

```sh
fpc "-Fu./src" examples/documentation/13_parallel_for.pas
./examples/documentation/13_parallel_for
```

On Windows, run `.\examples\documentation\13_parallel_for.exe` after compiling.

```pascal
program ParallelSquares;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  ThreadPool.Simple;

var
  Squares: array[1..6] of Integer;
  I: Integer;

procedure Square(Index: Integer);
begin
  Squares[Index] := Index * Index;
end;

begin
  ParallelFor(Low(Squares), High(Squares), @Square);

  Write('Squares =');
  for I := Low(Squares) to High(Squares) do
    Write(' ', Squares[I]);
  WriteLn;
end.
```

```text
Squares = 1 4 9 16 25 36
```

Each call to `Square` writes one array element. `ParallelFor` waits for this
loop, so the caller can print the results in order. Both bounds are included.
If a callback raises, the other chunks finish before `ParallelFor` raises
`EParallelForError` on the caller. See [parallel loops and ranges](docs/guides/ranges.md).

> [!IMPORTANT]
> On Linux and macOS, put `cthreads` first in `uses`. The `ThreadPool.Simple`
> unit owns `GlobalThreadPool`, which runs the loop. Never free it yourself.

### Work directly with each item

If you already have an array of strings or a `TStringList`, pass it straight
to `ParallelForEach`. Each call receives one file name.

```pascal
ParallelForEach(FileNames, @ProcessFile);
```

Declare `procedure ProcessFile(const FileName: string)`. Workers read arrays
directly, so keep the array alive and unchanged until the call returns.
Ordinary lists default to a shallow snapshot. For a stable `TStringList`,
use `ParallelForEach(FileNames, @ProcessFile, ReadOnlyList)` to skip the
copy. Try the [CSV example](examples/documentation/14_parallel_for_each.pas).

### Work with a typed thread list

For `TThreadList<Integer>` from `Generics.Collections`, declare
`procedure Visit(Value: Integer)`. Supply only the item type.

```pascal
// Hold the lock while workers read the list.
specialize ParallelForEach<Integer>(Numbers, @Visit);

// Release the lock before callbacks run.
specialize ParallelForEach<Integer>(Numbers, @Visit, ListSnapshot);
```

Choose `ListSnapshot` if the callback needs to add or remove entries.
Both forms wait for completion. The same modes are available for
`Classes.TThreadList` with a `Pointer` callback.
[Choose a mode](docs/guides/ranges.md#choosing-a-tthreadlist-mode) ·
[Typed example](examples/documentation/16_typed_thread_list.pas) ·
[Pointer example](examples/documentation/15_thread_list_snapshot.pas)

By default each pool can keep four idle snapshot arrays, up to 16 MiB
combined. Use `Pool.ConfigureSnapshotCache(2, 6 * 1024 * 1024)` to keep
at most two arrays within 6 MiB. Read `Pool.SnapshotCacheInfo` to check
hits, misses, evictions and memory use.
[Choose a budget](docs/guides/snapshot-cache-benchmark.md) ·
[Read the statistics](docs/guides/snapshot-stats-benchmark.md)

## 📦 Installation

The library has no external dependencies.

1. Add [`src`](src/) to your project's unit search path, or install
   [`package/lazarus/threadpool_fp.lpk`](package/lazarus/threadpool_fp.lpk) in
   Lazarus.
2. Add `ThreadPool.Simple` to your `uses` clause.
3. Add `ThreadPool.Tasks` when you declare task or batch interfaces.

Requirements are Free Pascal 3.2.2 or later, plus Lazarus 4.0 or later when
using the package or project files.

## 🧭 Choose a pool

| If you need... | Start with... |
| --- | --- |
| Ordinary parallel work with the least setup | `ThreadPool.Simple` |
| A ready-to-use process-wide pool | `GlobalThreadPool` |
| A private unbounded pool | `TSimpleThreadPool.Create` |
| A fixed queue capacity and submission backpressure | `ThreadPool.ProducerConsumer` |

The Simple pool uses a dynamically growing queue. Choose the bounded pool only
when queue growth must be controlled or producers need a submission deadline.

## 🧰 Common recipes

### Observe one task

Use `Submit` instead of `Queue` when you need a handle for waiting, failure
inspection, or best-effort cancellation:

```pascal
uses
  ThreadPool.Tasks, ThreadPool.Simple;

Task := GlobalThreadPool.Submit(@DoWork);
if Task.WaitFor(250) and (Task.State = ttsFailed) then
  WriteLn(Task.ErrorMessage);
```

`Task.Cancel` succeeds only while work is pending. It never interrupts a
running callback.

<a id="background-range"></a>

### Process a range in the background

Use `SubmitRange` when you need to keep working or cancel pending chunks.
Declare `Batch` as `IThreadPoolTaskBatch` from `ThreadPool.Tasks`.

```pascal
Batch := GlobalThreadPool.SubmitRange(@ProcessItem, 0, High(Items));
Batch.WaitFor;
if Batch.FailedCount > 0 then
  WriteLn(Batch.FailedCount, ' chunks failed');
```

The bounds are inclusive. Automatic mode creates a small number of chunks
instead of one queue entry per index.

### Use a bounded queue

```pascal
Pool := TProducerConsumerThreadPool.Create(0, 1024);
try
  if not Pool.TryQueue(@DoWork, 50) then
    WriteLn('Queue remained full for 50 ms');
finally
  Pool.Free; // drains accepted work and joins workers
end;
```

Import `ThreadPool.ProducerConsumer` for this example. The first constructor
argument is the requested worker count. `0` selects the processor count, with
the library's minimum of four workers; positive requests are capped at twice
the processor count before that minimum is applied.

## ⚠️ Five rules worth knowing

- Call `WaitForAll` before freeing objects referenced by queued methods.
- `WaitForAll` does not stop other producer threads from submitting more work.
- `Shutdown` closes admission, drains accepted work, and joins the workers.
- Worker exceptions are captured in `LastError` and `Errors`; they do not stop
  the pool.
- Callbacks have no automatic execution deadline. Add application-level
  cancellation or timeouts to operations that may block.

The [cheat sheet](docs/getting-started/cheat-sheet.md) covers callback forms,
timeout values, error handling, cancellation, and lifecycle rules on one page.

## 🧪 Examples

Start with these:

| Example | What it teaches |
| --- | --- |
| [`Starter`](examples/Starter/) | The smallest complete program |
| [`SimpleDemo`](examples/SimpleDemo/) | Procedures, methods, and indexed callbacks |
| [`ProdConSimpleDemo`](examples/ProdConSimpleDemo/) | Owning and using a bounded pool |
| [`TaskCoordination`](examples/TaskCoordination/) | Tasks, batches, ranges, and cancellation |
| [`CoordinatedFileBackup`](examples/CoordinatedFileBackup/) | A complete failure-aware workflow |

The [examples guide](examples/README.md) organizes all samples by learning goal.

Build every example in Release mode from the repository root:

```powershell
.\build-examples.ps1
```

```sh
sh ./build-examples.sh
```

Executables are written to the ignored `example-bin/` directory.

<a id="documentation"></a>

## 📚 Documentation

The full documentation site,
[**ikelaiah.github.io/threadpool-fp**](https://ikelaiah.github.io/threadpool-fp/),
adds guides, recipes, a cheat sheet, versioned pages, and search. The Markdown
below is the same source the site is built from.

| Document | Use it for |
| --- | --- |
| [Online documentation](https://ikelaiah.github.io/threadpool-fp/) | Guides, recipes, reference, search |
| [Cheat sheet](docs/getting-started/cheat-sheet.md) | Calls and safety rules at a glance |
| [Simple API](docs/reference/simple-api.md) | Complete unbounded-pool contract |
| [Producer-Consumer API](docs/reference/producer-consumer-api.md) | Bounded queues and backpressure |
| [Tasks API](docs/reference/tasks-api.md) | Task handles, batches, ranges, and cancellation |
| [Simple internals](docs/internals/simple-internals.md) | Unbounded-pool implementation |
| [Producer-Consumer internals](docs/internals/producer-consumer-internals.md) | Bounded-queue implementation |
| [Snapshot cache statistics](docs/guides/snapshot-stats-benchmark.md) | Diagnose misses and evictions and compare the cost of collecting and reading statistics |
| [Snapshot cache settings](docs/guides/snapshot-cache-benchmark.md) | Choose a memory budget using measured results for eight settings |
| [Concurrent snapshots](docs/guides/concurrent-thread-list-benchmark.md) | Compare loop times and lock waits with one, two and four callers sharing a pool |
| [Growing and shrinking lists](docs/guides/resizing-thread-list-benchmark.md) | See how snapshot capacity, loop time and writer waits change across three batch sizes |
| [Shared lists with strings](docs/guides/managed-thread-list-benchmark.md) | Compare fresh and reused snapshots, including the cost of releasing strings |
| [Shared lists of plain records](docs/guides/typed-thread-list-benchmark.md) | Compare locked traversal, fresh snapshots and buffer reuse with concurrent readers and writers |
| [Shared lists of pointers](docs/guides/thread-list-benchmark.md) | Compare loop time and lock waits for concurrent readers and writers |
| [List benchmark](docs/guides/list-benchmark.md) | Compare direct reads and snapshots with `for..in` and `ParallelFor` |
| [ParallelForEach benchmark](docs/guides/foreach-benchmark.md) | Compare `for..in`, `ParallelFor` and `ParallelForEach` on 8 MiB of data |
| [Image filter benchmark](docs/guides/loop-benchmark.md) | Compare `for`, `ParallelFor`, and `SubmitRange` on an image filter |
| [Benchmark](benchmarks/README.md) | Compare queue, task, and range timings |
| [Changelog](CHANGELOG.md) | Version history |

## 🛠️ Build and test

```bash
lazbuild package/lazarus/threadpool_fp.lpk
lazbuild tests/TestRunner.lpi
./tests/TestRunner -a -p --format=plain
```

On Windows, run `tests/TestRunner.exe` in the final command. CI builds the
package, tests, benchmark, and every example on Windows and Linux.

## Contributing

Bug reports, documentation improvements, examples, and code contributions are
welcome. See [CONTRIBUTING.md](CONTRIBUTING.md) for the workflow.

## License

ThreadPool for Free Pascal is available under the [MIT License](LICENSE.md).
