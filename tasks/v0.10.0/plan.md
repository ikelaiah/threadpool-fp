# v0.10.0 release plan

Ship blocking loops for independent work while preserving the existing
queue, asynchronous range and interface APIs. Keep the [upgrade guide](../../docs/history/release-notes-v0.10.0.md)
and [review notes](../../docs/history/pr-notes-v0.10.0.md) alongside the manual.

## Acceptance criteria

- Recompile the v0.9.1 suite against the new units. Require existing callers
  and third-party interface implementations to work after a clean rebuild.
- Exercise callback failure, partial submission, lock lifetime, concurrent
  snapshots, cache limits and managed cleanup. Check for leaks in Debug.
- Build both manuals and verify the offline archive. Pin historical source
  to the commit that introduced the v0.9.1 web manual.
- Require passing Windows and Linux CI on the reviewed candidate before
  merging. Tag the merged commit and publish the matching documentation.

Follow the [checklist](todo.md) for progress. The
[v0.9.1 plan](../../docs/history/v0.9.1-plan.md) is archived.
