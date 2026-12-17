"""Attach a verified offline manual to an existing GitHub release."""

import argparse
import hashlib
import json
import re
import subprocess
import tempfile
import zipfile
from pathlib import Path


def gh(*args: str) -> str:
    return subprocess.run(
        ["gh", "release", *args], check=True, stdout=subprocess.PIPE, text=True
    ).stdout


def verify(archive: Path, checksum: Path, tag: str) -> None:
    digest = hashlib.sha256(archive.read_bytes()).hexdigest()
    if checksum.read_text(encoding="ascii").split() != [digest, archive.name]:
        raise ValueError(f"SHA-256 checksum mismatch for {archive.name}")

    version = tag[1:]
    with zipfile.ZipFile(archive) as bundle:
        info = json.loads(bundle.read(f"{archive.stem}/{version}/release.json"))
        if info["release"] != version or info["source_ref"] != tag:
            raise ValueError(f"Manual does not match release tag {tag}")


def publish(tag: str, directory: Path) -> None:
    if not re.fullmatch(r"v[0-9][0-9A-Za-z.+-]*", tag):
        raise ValueError(f"Invalid release tag {tag!r}")
    archive = directory / f"threadpool-fp-docs-{tag[1:]}.zip"
    checksum = archive.with_suffix(".zip.sha256")
    verify(archive, checksum, tag)

    release = json.loads(gh("view", tag, "--json", "tagName,isDraft,assets"))
    if release["isDraft"] or release["tagName"] != tag:
        raise ValueError(f"Expected a published release for {tag}")
    existing = {asset["name"] for asset in release["assets"]}
    missing = [file for file in (archive, checksum) if file.name not in existing]

    # A rebuild can differ across platforms. A complete, valid published pair
    # stays authoritative. A partial pair must match before filling the gap.
    with tempfile.TemporaryDirectory() as tmp:
        def download_or_local(file: Path) -> Path:
            if file.name not in existing:
                return file
            gh("download", tag, "--pattern", file.name, "--dir", tmp)
            return Path(tmp) / file.name

        if existing.intersection({archive.name, checksum.name}):
            verify(download_or_local(archive), download_or_local(checksum), tag)
        if not missing:
            print(f"Verified existing manual and checksum for {tag}")
            return

        # Never use --clobber. A concurrent upload must not replace a download.
        gh("upload", tag, *(str(file) for file in missing))
        for file in missing:
            gh("download", tag, "--pattern", file.name, "--dir", tmp)
        verify(Path(tmp) / archive.name, Path(tmp) / checksum.name, tag)
        print(f"Published and verified {', '.join(file.name for file in missing)} on {tag}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("tag")
    parser.add_argument("directory", type=Path)
    args = parser.parse_args()
    publish(args.tag, args.directory)
