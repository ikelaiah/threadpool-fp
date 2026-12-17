# Installation & Quick Start

ThreadPool-FP only needs the Free Pascal run-time library and FCL.

## Requirements

| Tool | Minimum |
| --- | --- |
| Free Pascal | 3.2.2 or later |
| Lazarus | 4.0 or later (only when you use the package or project files) |

The library is CI-tested on Windows and Linux and follows Free Pascal's
thread model, so it also works on macOS when `cthreads` is enabled (see
[Platform Requirements](../guides/runtime-requirements.md)). There are no external package
dependencies.

> [!IMPORTANT]
> On Linux and macOS the `cthreads` unit **must be the first unit** in your
> program's `uses` clause. A program can compile without it and still crash at
> run time when the first worker thread starts, usually with exit code 217.
> Windows does not need it.

## Install

1. Add the unit search path to [`src/`](../../src/ThreadPool.Simple.pas) (the library source), or install [`threadpool_fp.lpk`](../../package/lazarus/threadpool_fp.lpk) in Lazarus.
2. Add `ThreadPool.Simple` to your `uses` clause.
3. Add `ThreadPool.Tasks` when you declare task or batch interface variables.

In Lazarus, open `package/lazarus/threadpool_fp.lpk` from the package manager
and click **Install**. The package adds the library units to the compiler path
automatically.

## Quick start

Run this [complete example](../../examples/documentation/13_parallel_for.pas) from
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
`EParallelForError` on the caller. See [parallel loops and ranges](../guides/ranges.md).

## What just happened?

- `Low(Squares)` and `High(Squares)` give the first and last valid indexes.
- `@Square` passes a procedure to the pool. A worker calls it once for each assigned index.
- The unit owns `GlobalThreadPool`. You can use `ParallelFor` without creating or freeing a pool.
- On a checkout of v0.9.1, use [SubmitRange](../guides/ranges.md) followed by `Batch.WaitFor`. `ParallelFor` requires v0.10.0 or later.

## Next steps

- [Beginner Guide](beginner-guide.md) — the same ideas in a longer sequence.
- [Choose a Pool](choosing-a-pool.md) — when to use the bounded pool instead.
- [Common Recipes](../guides/recipes.md) — compiled, tested programs.

## Build and test

Build the package, tests, and run the suite:

```bash
lazbuild package/lazarus/threadpool_fp.lpk
lazbuild tests/TestRunner.lpi
./tests/TestRunner -a -p --format=plain
```

On Windows, run `tests/TestRunner.exe` in the final command.

The library and every example also build through the example build scripts
([PowerShell](../../build-examples.ps1) on Windows, `build-examples.sh` on
Linux) from the repository root:

```powershell
.\build-examples.ps1
```

```sh
sh ./build-examples.sh
```

Executables are written to the ignored `example-bin/` directory.

## Sources of examples

Copy the fully worked, compiled programs under [Common
Recipes](../guides/recipes.md), or browse the [examples guide](../../examples/README.md)
directory and the [library README](../../README.md).
