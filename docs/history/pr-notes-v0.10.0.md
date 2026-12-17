# Prepare v0.10.0 for review

The new [parallel loops](../guides/ranges.md) use the same chunk submission
and task tracking as `SubmitRange`. Each blocking call waits for its own
batch. The [release notes](release-notes-v0.10.0.md) cover the upgrade.

## Review priorities

- Check that rejected submissions cancel pending work and join running
  callbacks before releasing their targets.
- Verify that a locked list stays protected until completion and that
  `ListSnapshot` releases the lock before invoking callbacks.
- Check that concurrent calls borrow distinct arrays, release managed
  references on failure and respect limits lowered during active work.
- Check both manuals and the offline selector. The v0.9.1 web manual
  comes from the commit that introduced it after the library tag.

## Compatibility checks

Recompile the tests from the v0.9.1 tag against the candidate units.
Include the third-party interface implementation and the twelve programs
from the v0.9.1 web manual. Run the current Debug and Release suites,
the package and example builds, the benchmark smoke test and the
[documentation checks](../../tools/DOCUMENTATION.md).

Use the [release checklist](../../tasks/todo.md) to track the remaining
CI, merge and publication steps.
