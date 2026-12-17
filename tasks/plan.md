# One-input release plan

A maintainer supplies a stable version on main. Prepare the release in an
isolated checkout and run the same tests as a pull request. Only a successful
live run may update main, tag its tested commit and publish the release.
Keep the existing manual and offline asset jobs responsible for publication.

## Verification points

1. Check version ordering, package metadata, notes and preserved manual refs
   with fixture tests. Build a real candidate locally in a disposable clone.
2. Transfer the commit to all CI jobs without pushing a candidate branch.
   Test a local atomic push and reject an intervening commit.
3. After CI and merge, rehearse the release on GitHub. Confirm the remote
   branch, tags, latest release and documentation remain unchanged.

See the [checklist](todo.md) and [previous plan](v0.10.0/plan.md).
