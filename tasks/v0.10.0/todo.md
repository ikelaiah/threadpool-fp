# v0.10.0 release checklist

## Candidate

- [x] Create `codex/release-v0.10.0`.
- [x] Review the public API and lifetime of callbacks, locks and snapshot buffers.
- [x] Run all 81 tests from the v0.9.1 tag and all 12 historical manual examples against the new sources.
- [x] Build the Win64 package and run all 141 tests in Debug and Release. Verify zero unfreed blocks in Debug.
- [x] Update the package, changelog, release notes, review notes and manual versions.
- [x] Build the examples and benchmark. Verify the default and concurrent cache workloads.
- [x] Verify 21 documentation tests, 17 runnable recipes, 85 pages across two versions and the offline ZIP checksum.
- [x] Check the staged diff and commit the candidate.

## Publication

- [x] Open [PR #16](https://github.com/ikelaiah/threadpool-fp/pull/16) against `main`.
- [x] Verify [Windows, Linux and documentation CI](https://github.com/ikelaiah/threadpool-fp/actions/runs/49975127043) on the candidate.
- [x] Record the release date in the changelog.

Follow the [live checklist in PR #16](https://github.com/ikelaiah/threadpool-fp/pull/16)
for final CI, merge, tagging, publication and verification of both manuals
and the offline ZIP checksum.
