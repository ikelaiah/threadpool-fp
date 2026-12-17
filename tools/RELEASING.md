# Release ThreadPool-FP

Open [Actions → Release](https://github.com/ikelaiah/threadpool-fp/actions/workflows/release.yml)
and choose **Run workflow** on `main`. Enter the next stable version, for
example `0.10.1`. A leading `v` is optional.

**The default run publishes a real release.** Select **Rehearse only** to
run the same preparation and tests without pushing a commit, tag or release.
Find the release notes in the run summary and the offline ZIP and checksum
in the `preview-v…` artifact.

From the repository root, choose one command.

```sh
# Preview only
gh workflow run release.yml --ref main -f version=0.10.1 -f dry_run=true

# Publish
gh workflow run release.yml --ref main -f version=0.10.1
```

## What runs

| Stage | Result |
| --- | --- |
| Prepare | Check version order and existing tags. Update the Lazarus package, README, changelog, manual links and version history. Save a local commit and tag in a Git bundle. |
| Check | Restore the same commit on every runner. Build the package and examples, run Windows and Linux tests and benchmark smoke checks, then build and validate all manuals from pinned sources. |
| Publish | Push the tested commit and tag together, then create the GitHub release with its notes. |
| Documentation | [Deploy Pages and attach the ZIP and checksum](DOCUMENTATION.md#publish-a-release). Check both jobs before announcing the release. |

The workflow uses the repository token and requires permission to update
`main` and create tags. It does not bypass branch or tag rules. Only the
publication jobs receive write access. Manual releases still trigger the
separate documentation workflow.

## Writing useful release notes

As changes land, add short user-facing bullets under `## [Unreleased]` in
`CHANGELOG.md`. Use absolute links so the same text works in the changelog,
the manual and the GitHub release. The workflow moves those entries into a
dated section using UTC and leaves an empty heading for the next cycle.
If the section is empty, it uses the first-parent commit summaries since
the previous release. Review the preview if those summaries are technical.

## Recovery

| What happened | What to do |
| --- | --- |
| Preparation or checks failed | Fix the issue on `main` and run Release again. Nothing has been pushed. |
| Someone pushed to `main` during the checks | Start a fresh run on the latest commit. The old candidate cannot overwrite it. |
| The commit and tag were pushed, but release creation failed | Use **Re-run failed jobs** on the same run. The publisher checks the remote tag against the tested commit. If a draft exists, inspect it before publishing. |
| The release exists, but the manual or downloads failed | Rerun the failed jobs or [replay documentation](DOCUMENTATION.md#retry-publication) for the existing tag. Leave the tag in place. |

Stable versions have three numeric components with no leading zeros.
Choose a version greater than the current one. The workflow rejects
prerelease suffixes and existing tags.
