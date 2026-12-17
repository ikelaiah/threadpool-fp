"""Prepare a stable ThreadPool-FP release in a clean, disposable checkout."""

import argparse
import json
import os
import re
import subprocess
from datetime import datetime, timezone
from pathlib import Path
from xml.etree import ElementTree


def next_version(value: str, current: str) -> str:
    version = value.removeprefix("v")
    if not re.fullmatch(r"(?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*)", version):
        raise ValueError("Use a stable version such as 0.10.1 or v0.10.1")
    if tuple(map(int, version.split("."))) <= tuple(map(int, current.split("."))):
        raise ValueError(f"Version {version} must be newer than {current}")
    return version


def replace_once(text: str, old: str, new: str) -> str:
    if text.count(old) != 1:
        raise ValueError(f"Expected exactly one occurrence of {old!r}")
    return text.replace(old, new)


def package_version(text: str, old: str, version: str) -> str:
    fields = ("Major", "Minor", "Release")
    entry = ElementTree.fromstring(text).find("Package/Version")
    if entry is None or ".".join(entry.get(key, "0") for key in fields) != old:
        raise ValueError(f"Lazarus package version disagrees with {old}")
    attributes = " ".join(f'{key}="{v}"' for key, v in zip(fields, version.split(".")) if v != "0")
    match = re.search(r'<Version\s+(?:Major|Minor|Release)="[^"]+"[^>]*/>', text)
    if not match:
        raise ValueError("Cannot locate the Lazarus package version")
    return replace_once(text, match.group(), f"<Version {attributes}/>")


def prepare(root: Path, requested: str, day: str, summaries: list[str]) -> str:
    """Validate every edit in memory before writing the release files."""
    def read(path):
        return (root / path).read_text(encoding="utf-8")

    manifest = json.loads(read("docs/versions.json"))
    old = manifest["current"]
    version = next_version(requested, old)
    tag = f"v{version}"
    previous = f"history/release-notes-v{old}.md"
    notes = f"history/release-notes-{tag}.md"
    entries = manifest["versions"]
    if (root / "docs" / notes).exists() or any(v["release"] == version for v in entries):
        raise ValueError(f"{tag} already has documentation")
    if not any(v["release"] == old and v["source_ref"] == f"v{old}" for v in entries):
        raise ValueError(f"Expected a pinned manual for v{old}")

    edits = {}
    manifest["current"] = version
    entries.insert(0, {"release": version, "source_ref": tag})
    edits["docs/versions.json"] = json.dumps(manifest, indent=2) + "\n"
    layout = replace_once(read("docs/layout.json"), f'"release": "{old}"', f'"release": "{version}"')
    # Preserve the curated layout's compact formatting and historical links.
    marker = f'    "{previous}",'
    layout = layout.replace(marker, marker + f'\n    "{notes}",')
    parsed = json.loads(layout)
    if any(parsed[key].count(notes) != 1 for key in ("required_pages", "hidden_pages")):
        raise ValueError("Release notes must appear in both documentation lists")
    edits["docs/layout.json"] = layout

    package = "package/lazarus/threadpool_fp.lpk"
    edits[package] = package_version(read(package), old, version)
    for path, extra, prefix in (
        ("README.md", "badge/version-{}-", "docs/"),
        ("docs/index.md", "/{}/", ""),
        ("docs/getting-started/cheat-sheet.md", "Quick reference for v{}.", "../"),
    ):
        text = replace_once(read(path), extra.format(old), extra.format(version))
        edits[path] = replace_once(text, f"v{old}]({prefix}{previous})", f"{tag}]({prefix}{notes})")

    changelog = read("CHANGELOG.md")
    limit = f"## [{old}] - "
    intro, changes = changelog.split("## [Unreleased]\n")
    changes, history = changes.split(limit, 1)
    if re.search(r"^## \[", changes, re.MULTILINE):
        raise ValueError("The newest changelog entry disagrees with the manual")
    changes = changes.strip()
    if not changes:
        if not summaries:
            raise ValueError("No changes since the previous release")
        changes = "### Changes\n\n" + "\n".join(f"- {item}" for item in summaries)
    edits["CHANGELOG.md"] = (
        f"{intro}## [Unreleased]\n\n## [{version}] - {day}\n\n"
        f"[Release notes](docs/{notes})\n\n{changes}\n\n{limit}{history}"
    )
    edits["docs/" + notes] = (
        f"# ThreadPool for Free Pascal {tag}\n\n{changes}\n\n"
        f"[Online manual]({manifest['site_url']}/{version}/) · "
        f"[Compare with v{old}]({manifest['repository_url']}/compare/v{old}...{tag})\n\n"
        "The release includes an offline manual and its SHA-256 checksum.\n"
    )
    for path, content in edits.items():
        (root / path).write_text(content, encoding="utf-8")
    return tag


def git(*args: str) -> str:
    return subprocess.check_output(["git", *args], text=True, encoding="utf-8").strip()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("version")
    args = parser.parse_args()
    if git("status", "--porcelain"):
        raise ValueError("Release preparation needs a clean checkout")
    old = json.loads(Path("docs/versions.json").read_text(encoding="utf-8"))["current"]
    version = next_version(args.version, old)
    if git("tag", "--list", "v" + version):
        raise ValueError(f"Tag v{version} already exists")
    git("merge-base", "--is-ancestor", "refs/tags/v" + old, "HEAD")
    log = git("log", "--first-parent", "--format=%s%x1f%b%x1e", f"refs/tags/v{old}..HEAD")
    summaries = []
    for record in log.split("\x1e"):
        if not record.strip():
            continue
        title, _, body = record.strip().partition("\x1f")
        if title.startswith("Merge pull request #") and body.strip():
            title = body.strip().splitlines()[0]
        summaries.append(title)
    today = datetime.now(timezone.utc).date().isoformat()
    tag = prepare(Path.cwd(), version, today, summaries)
    print(f"Prepared {tag}")
    if "GITHUB_OUTPUT" in os.environ:
        with open(os.environ["GITHUB_OUTPUT"], "a", encoding="utf-8") as output:
            print(f"tag={tag}", file=output)


if __name__ == "__main__":
    try:
        main()
    except ValueError as error:
        raise SystemExit(f"Cannot prepare release: {error}") from error
