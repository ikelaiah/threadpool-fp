"""Exercise release uploads without network access or a GitHub token."""

import hashlib
import json
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest.mock import patch

from publish_docs_assets import publish


TAG = "v0.10.0"
ZIP = "threadpool-fp-docs-0.10.0.zip"
SHA = ZIP + ".sha256"


class PublishDocsAssetsTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.directory = Path(tmp.name)
        self.remote = {}
        self.uploads = []
        self.release = {"tagName": TAG, "isDraft": False}
        self.build("Current manual")
        cli = patch("publish_docs_assets.gh", side_effect=self.github)
        cli.start()
        self.addCleanup(cli.stop)

    def build(self, title, source_ref=TAG):
        archive = self.directory / ZIP
        with zipfile.ZipFile(archive, "w") as bundle:
            folder = f"{archive.stem}/0.10.0"
            bundle.writestr(f"{folder}/index.html", title)
            bundle.writestr(f"{folder}/release.json", json.dumps({
                "release": "0.10.0", "source_ref": source_ref,
            }))
        digest = hashlib.sha256(archive.read_bytes()).hexdigest()
        (self.directory / SHA).write_bytes(f"{digest}  {ZIP}\n".encode("ascii"))
        self.files = {name: (self.directory / name).read_bytes() for name in (ZIP, SHA)}

    def github(self, command, tag, *args):
        self.assertEqual(TAG, tag)
        if command == "view":
            return json.dumps({**self.release, "assets": [{"name": name} for name in self.remote]})
        if command == "download":
            name = args[args.index("--pattern") + 1]
            target = Path(args[args.index("--dir") + 1])
            (target / name).write_bytes(self.remote[name])
        elif command == "upload":
            for file in map(Path, args):
                self.assertNotIn(file.name, self.remote)
                self.remote[file.name] = file.read_bytes()
                self.uploads.append(file.name)
        else:
            self.fail(f"Unexpected release operation {command}")

    def test_fresh_release_uploads_only_the_two_files(self):
        (self.directory / "extra.txt").write_text("ignored", encoding="ascii")
        self.remote["other.zip"] = b"unrelated"
        publish(TAG, self.directory)
        self.assertEqual(self.remote, {"other.zip": b"unrelated", **self.files})

    def test_retry_preserves_valid_published_pair_even_after_a_different_build(self):
        original = self.files
        self.remote.update(original)
        self.build("Rebuilt manual")
        publish(TAG, self.directory)
        self.assertEqual(self.remote, original)
        self.assertEqual(self.uploads, [])

    def test_recovers_either_missing_file(self):
        for missing in (ZIP, SHA):
            with self.subTest(missing=missing):
                self.remote = self.files.copy()
                del self.remote[missing]
                self.uploads.clear()
                publish(TAG, self.directory)
                self.assertEqual(self.uploads, [missing])
                self.assertEqual(self.remote, self.files)

    def test_conflicting_partial_upload_is_left_untouched(self):
        self.remote[ZIP] = self.files[ZIP]
        self.build("Different bytes")
        with self.assertRaisesRegex(ValueError, "checksum"):
            publish(TAG, self.directory)
        self.assertEqual(self.uploads, [])

    def test_recovers_zip_when_published_checksum_uses_windows_newlines(self):
        self.remote[SHA] = self.files[SHA].replace(b"\n", b"\r\n")
        publish(TAG, self.directory)
        self.assertEqual(self.uploads, [ZIP])

    def test_invalid_published_pair_is_reported_without_replacement(self):
        self.remote.update(self.files)
        self.remote[SHA] = b"incorrect"
        with self.assertRaisesRegex(ValueError, "checksum"):
            publish(TAG, self.directory)
        self.assertEqual(self.uploads, [])

    def test_non_tag_input_is_rejected_before_contacting_github(self):
        with patch("publish_docs_assets.gh") as cli:
            with self.assertRaises(ValueError):
                publish("main", self.directory)
            cli.assert_not_called()

    def test_bad_checksum_or_wrong_source_is_rejected(self):
        (self.directory / SHA).write_text("wrong", encoding="ascii")
        with self.assertRaisesRegex(ValueError, "checksum"):
            publish(TAG, self.directory)
        self.build("Wrong version", source_ref="main")
        with self.assertRaisesRegex(ValueError, "tag"):
            publish(TAG, self.directory)
        self.assertEqual(self.uploads, [])

    def test_never_uploads_to_a_draft_or_different_release(self):
        for release in ({"tagName": TAG, "isDraft": True}, {"tagName": "v0.9.1", "isDraft": False}):
            self.release = release
            with self.assertRaises(ValueError):
                publish(TAG, self.directory)
        self.assertEqual(self.uploads, [])


if __name__ == "__main__":
    unittest.main()
