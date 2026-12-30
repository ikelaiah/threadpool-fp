# Maintaining the ThreadPool-FP documentation site

## Publishing with DocSprout 1.22.0

Use Python 3.13 and a full clone with all tags. In a virtual environment
at the repository root, run the following commands with a fresh output directory.

~~~sh
python -m pip install -r tools/docs-requirements.txt
python tools/publish_docs.py --site-root site --offline-dir artifacts
python tools/check_built_docs.py --site site
python -m http.server --directory site --bind 127.0.0.1 8000
~~~

Open [the local site](http://127.0.0.1:8000/). Choose **Style** to switch
between Classic, Paper, E-ink and Glassmorphic. On phones, open **Display**
first. **Mode** controls light, dark and system colours independently.

The publisher stages the catalogue in temporary native DocSprout layouts.
It reads Markdown from the refs in `docs/versions.json` and applies the
branding in `docs/docsprout.json` across all editions. Add `--preview` to use
the checkout for the edition under development. The ZIP and its SHA-256 file
in `artifacts/` cover the whole catalogue. Extract the ZIP before opening
`index.html` offline.

The older builder remains available for historical layout parsing, regression
tests and compatibility checks. Use `tools/publish_docs.py` for the Pages site.

## Layout

- `docs/` — the Markdown source. Every `.md` file here is either a first-class
  navigation page or a hidden page (still generated, indexed, and reachable,
  but not in the sidebar).
- `docs/layout.json` — the curated documentation tree. It declares the site
  identity, navigation sections, hidden pages, project links, and the
  homepage hero/cards/banner. The builder rejects layouts that do not cover
  every Markdown file in `docs/`.
- `docs/versions.json` — version metadata: the current release, the site and
  repository URLs, and the ordered list of published documentation releases.
- `tools/publish_docs.py` builds versioned HTML, search and the offline ZIP.
- `tools/check_docs.py` — verifies that recipe code blocks in
  `docs/guides/recipes.md` exactly match their source programs.
- `tools/check_built_docs.py` — validates generated HTML: internal links,
  anchors, duplicate ids, release metadata, search index, and assets.
- `tools/test_*.py` — regression tests for the tooling.

## Add or reorganise a page

1. Add the Markdown page under `docs/`.
2. Add its path to `required_pages` in `docs/layout.json`.
3. Add it to a `navigation` section for a primary page, or to `hidden_pages`
   when keeping an existing URL without placing it in the main sidebar.
4. Update cross-links in relevant pages (internal links are validated at build
   time, so a broken link fails the build).
5. Run the tooling checks below.

`hidden_pages` are still generated and indexed so existing bookmarks remain
useful; they are simply not first-class navigation. Historical material such
as release notes, archived plans, and decision records should land there.

## Add a documentation recipes program

1. Add a self-contained program under `examples/documentation/` with a
   matching `<name>.output` file containing its deterministic stdout.
2. Build and run it (`python tools/test_docs_examples.py`) so the `.output`
   file is correct, and run it a few times to confirm the output is stable.
3. Add a section to `docs/guides/recipes.md` whose Pascal block is
   byte-identical to the program. Put the closing fence on its own line.
  Follow it with a `text` block matching the `.output` file and end with a
   `[Source program](../../examples/documentation/<name>.pas)` link.
4. `tools/check_docs.py` fails if the program or its displayed result drifts.

## Add a version

The [Release workflow](RELEASING.md) adds the `release` and `source_ref`
entry to `docs/versions.json` and updates `current` automatically.
A release is only published from this file after its `source_ref`
actually contains the compatible documentation source tree (including
`layout.json` and `versions.json`). Because ThreadPool-FP's documentation
source was introduced with the 0.9.1 web documentation, earlier tags cannot
yet be exposed as historical documentation; re-tagging is not used to fake
history. The v0.9.1 tag predates the web manual, so that version uses
`17ad118`, the merge that added its manual. Keep that commit pinned.
The offline archive includes every version so the selector works locally.

Use `publish_docs.py --preview` to build the working tree and tagged history.

## Publish a release

For normal releases, [enter the version once](RELEASING.md). The Release
workflow calls **Publish documentation** directly after creating the GitHub
release because the built-in token does not trigger the release event.

If tagging manually, set `current` in `docs/versions.json` and `release` in
`docs/layout.json` to the new version. The current manifest entry must
point to the matching tag, for example `0.10.0` and `v0.10.0`.

Publishing a release manually from the merged commit starts two Actions runs.

1. **Queue release documentation** passes the full tag ref to the publisher
   using the repository's built-in token. This job alone needs `actions: write`.
2. **Publish documentation** runs on `main`, the branch allowed to deploy
   to the `github-pages` environment. It checks out the tag, verifies the
   manifest, builds with `--released` and checks the site. Two independent
   jobs then deploy Pages and attach the offline ZIP and SHA-256 checksum
   to the published release. Check both jobs in this second run.

The attachment job runs only for a full tag ref such as `refs/tags/v0.10.0`.
It downloads the build artifact and runs `tools/publish_docs_assets.py`
from the workflow commit on `main`. Only this job needs `contents: write`.
It checks the ZIP's embedded release metadata and verifies the uploaded
files by downloading them again.

### Verify a download

Download both files from **Assets** on the GitHub release. In the download
directory, run the command for your version.

```sh
sha256sum -c threadpool-fp-docs-0.10.0.zip.sha256
```

### Retry publication

If only the attachment job failed, rerun that job in the original run.
A retry leaves an existing valid pair alone, even if a rebuild produced
different ZIP bytes. It fills a missing file only when the resulting pair
passes verification. If the files conflict, inspect the published files
and the Actions artifact before retrying. The job never deletes or replaces
existing downloads.

To retry after a failure, open **Actions → Queue release documentation →
Run workflow** on `main` and enter the published tag. This republishes the
site using that version as current. The equivalent CLI command is

```sh
gh workflow run release-docs.yml --ref main -f tag=v0.10.0
```

For a local preview of untagged changes, use the commands below. Running
**Publish documentation** manually with `source_ref=main` updates the live
site from the branch and leaves release assets untouched.

## Local verification

```text
python tools/test_build_docs.py
python tools/test_build_all_docs.py
python tools/test_check_built_docs.py
python tools/test_check_docs.py
python tools/test_publish_docs_assets.py
python tools/test_prepare_release.py
python tools/check_docs.py
python tools/test_docs_examples.py
python tools/publish_docs.py --preview --site-root site --offline-dir artifacts
python tools/check_built_docs.py --site site
```

The resulting archive is `artifacts/threadpool-fp-docs-<version>.zip`, with a
matching `.sha256` checksum. Open `site/index.html` through a local web server
when visually checking the site (the asset and search paths are relative, so
a plain double-click also works).
