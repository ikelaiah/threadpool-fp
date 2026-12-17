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

## Before publication

- [ ] Open a pull request against `main` and verify Windows, Linux and documentation CI on the final revision.
- [ ] Review and merge the candidate with the release date recorded in the changelog.
- [ ] Tag the reviewed merge commit `v0.10.0` and publish the GitHub release with the release notes.
- [ ] Verify Pages opens v0.10.0, v0.9.1 remains accessible and the published offline ZIP matches its SHA-256.
