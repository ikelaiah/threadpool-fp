# ThreadPool-FP

Use `ThreadPool.Simple` to run Pascal procedures or object methods on a
shared set of workers. Choose the call based on when you need the results.

| I want to… | Start with |
| --- | --- |
| Work with each value in an array or list | [ParallelForEach](guides/ranges.md#work-with-items-directly) |
| Work with indexes and read results immediately | [ParallelFor](guides/ranges.md) |
| Start several jobs and wait for the whole pool | [Queue and WaitForAll](guides/simple-thread-pool.md) |
| Wait for one job or inspect its failure | [Submit](guides/tasks-and-batches.md) |
| Start a loop and wait later | [SubmitRange](guides/ranges.md) |
| Limit the number of jobs waiting for workers | [TryQueue](guides/backpressure.md) |

## Getting started

- [Installation & Quick Start](getting-started/installation.md) — add the units to your project and run the smallest complete program
- [Beginner Guide](getting-started/beginner-guide.md) — learn the core ideas in order, from one queued callback to observable tasks and batches
- [Choose a Pool](getting-started/choosing-a-pool.md) — decide between the unbounded `ThreadPool.Simple` pool and the bounded `ThreadPool.ProducerConsumer` pool
- [Cheat Sheet](getting-started/cheat-sheet.md) — the operational rules on one page

## Guides

- [Callback Forms](guides/callback-forms.md) — the four callback signatures
- [Simple Thread Pool](guides/simple-thread-pool.md) — `GlobalThreadPool`, `TSimpleThreadPool`, and the fire-and-forget `Queue` workflow
- [Tasks & Batches](guides/tasks-and-batches.md) — submit observable work, inspect states, and coordinate groups of handles
- [Parallel loops and ranges](guides/ranges.md) — choose between `ParallelForEach`, `ParallelFor` and `SubmitRange`
- [Shared lists of plain records](guides/typed-thread-list-benchmark.md) — see when buffer reuse pays off
- [Snapshot cache statistics](guides/snapshot-stats-benchmark.md) — interpret hits, misses, evictions and peak idle memory, and see what counting costs
- [Snapshot cache settings](guides/snapshot-cache-benchmark.md) — choose a per-pool memory budget and see how it affects lock waits
- [Concurrent snapshots](guides/concurrent-thread-list-benchmark.md) — compare one and four idle buffers with several callers sharing a pool
- [Growing and shrinking lists](guides/resizing-thread-list-benchmark.md) — see what happens when the next batch is smaller or larger
- [Shared lists with strings](guides/managed-thread-list-benchmark.md) — compare creating, clearing and reusing arrays for strings and records with string fields
- [Shared lists of pointers](guides/thread-list-benchmark.md) — compare loop time and reader and writer waits
- [ParallelForEach on lists](guides/list-benchmark.md) — compare direct list reads, snapshots and indexed traversal
- [ParallelForEach on arrays](guides/foreach-benchmark.md) — compare `for..in`, `ParallelFor` and `ParallelForEach` on CRC-32 checksums
- [Image filter benchmark](guides/loop-benchmark.md) — compare serial and parallel image filtering at three resolutions
- [Cancellation](guides/cancellation.md) — what cancellation can and cannot do
- [Error Handling](guides/error-handling.md) — worker failures, `LastError`, `Errors`, and `OnError`
- [Producer-Consumer Queue](guides/producer-consumer.md) — bounded work queues
- [Backpressure](guides/backpressure.md) — submission deadlines and queue monitoring
- [Lifecycle & Shutdown](guides/lifecycle-and-shutdown.md) — waiting, draining, and stopping a pool cleanly
- [Thread Safety](guides/thread-safety.md) — the concurrency contracts you can rely on, and the hazards to avoid
- [Platform Requirements](guides/runtime-requirements.md) — `cthreads`, FPC and Lazarus versions, and platform notes
- [Common Recipes](guides/recipes.md) — compiled programs for real tasks

## Reference

- [Simple API](reference/simple-api.md)
- [Tasks API](reference/tasks-api.md)
- [Producer-Consumer API](reference/producer-consumer-api.md)
- [Types & Interfaces](reference/types-and-interfaces.md)
- [Contracts & Limitations](reference/contracts-and-limitations.md)

## Internals

- [Simple Pool Internals](internals/simple-internals.md)
- [Producer-Consumer Internals](internals/producer-consumer-internals.md)
- [Interface Reference Counting in FPC](internals/interface-reference-counting.md)

## Project

- [What’s new in v0.10.1](history/release-notes-v0.10.1.md)
- [Changelog](../CHANGELOG.md)
- [Contributing](../CONTRIBUTING.md)

This online documentation is versioned. The top-level site opens the current
release under `/0.10.1/`, and the version selector in the header switches
between published documentation releases.