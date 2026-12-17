"""Release preparation must also work on an untagged development checkout."""

import json
import shutil
import tempfile
import unittest
from pathlib import Path
from xml.etree import ElementTree

from prepare_release import next_version, prepare


class ReleaseTests(unittest.TestCase):
    def test_versions_are_numeric_and_strictly_increasing(self):
        self.assertEqual(next_version("v0.10.0", "0.9.9"), "0.10.0")
        self.assertEqual(next_version("1.0.0", "0.10.0"), "1.0.0")
        for value in ("", "1.0", "01.0.0", "0.10.0", "0.9.9", "1.0.0-rc1", "v1.2.3\n", "1.2.3; echo"):
            with self.subTest(value=value), self.assertRaises(ValueError):
                next_version(value, "0.10.0")

    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        source = Path(__file__).resolve().parents[1]
        for path in ("CHANGELOG.md", "README.md", "docs/index.md", "docs/layout.json",
                     "docs/versions.json", "docs/getting-started/cheat-sheet.md",
                     "package/lazarus/threadpool_fp.lpk"):
            (self.root / path).parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(source / path, self.root / path)
        (self.root / "docs/history").mkdir()
        self.versions = json.loads(self.read("docs/versions.json"))
        self.old = self.versions["current"]
        self.version = f"{int(self.old.split('.')[0]) + 1}.0.1"
        self.notes = f"history/release-notes-v{self.version}.md"

    def read(self, name):
        return (self.root / name).read_text(encoding="utf-8")

    def release(self, changes=""):
        (self.root / "CHANGELOG.md").write_text(
            f"# Changelog\n\n## [Unreleased]\n\n{changes}\n\n## [{self.old}] - 2026-01-01\n\nEarlier notes.\n",
            encoding="utf-8",
        )
        prepare(self.root, self.version, "2026-12-18", ["Fix the queue"])

    def test_updates_package_and_manual_without_rewriting_history(self):
        self.release("### Fixed\n\n- Correct a timeout.")
        manifest = json.loads(self.read("docs/versions.json"))
        self.assertEqual(manifest["current"], self.version)
        self.assertEqual(manifest["versions"][1:], self.versions["versions"])
        self.assertEqual(manifest["versions"][0]["source_ref"], "v" + self.version)
        layout = json.loads(self.read("docs/layout.json"))
        self.assertEqual(layout["release"], self.version)
        for key in ("required_pages", "hidden_pages"):
            self.assertEqual(layout[key].count(self.notes), 1)
        package = ElementTree.fromstring(self.read("package/lazarus/threadpool_fp.lpk"))
        fields = package.find("Package/Version").attrib
        self.assertEqual(".".join(fields.get(k, "0") for k in ("Major", "Minor", "Release")), self.version)
        self.assertIn("Correct a timeout.", self.read("docs/" + self.notes))
        self.assertNotIn("Fix the queue", self.read("docs/" + self.notes))
        self.assertIn(f"## [Unreleased]\n\n## [{self.version}] - 2026-12-18", self.read("CHANGELOG.md"))
        self.assertIn("Earlier notes.", self.read("CHANGELOG.md"))
        for page in ("README.md", "docs/index.md", "docs/getting-started/cheat-sheet.md"):
            self.assertIn(self.notes, self.read(page))

    def test_empty_unreleased_uses_commit_summary(self):
        self.release()
        self.assertIn("Fix the queue", self.read("docs/" + self.notes))
        self.assertIn("Fix the queue", self.read("CHANGELOG.md"))

    def test_next_patch_keeps_the_previous_notes_and_resets_unreleased(self):
        self.release("- First change.")
        first = self.read("docs/" + self.notes)
        patch = self.version.removesuffix(".1") + ".2"
        self.assertEqual(prepare(self.root, "v" + patch, "2026-12-19", ["Second change."]), "v" + patch)
        self.assertEqual(self.read("docs/" + self.notes), first)
        self.assertIn("Second change.", self.read(f"docs/history/release-notes-v{patch}.md"))
        self.assertEqual(self.read("CHANGELOG.md").count("First change."), 1)
        self.assertIn(f"## [Unreleased]\n\n## [{patch}]", self.read("CHANGELOG.md"))

    def test_no_changes_are_rejected_before_writing(self):
        self.release()
        before = self.read("docs/versions.json")
        with self.assertRaisesRegex(ValueError, "No changes"):
            prepare(self.root, self.version + "0", "2026-12-19", [])
        self.assertEqual(before, self.read("docs/versions.json"))

    def test_existing_notes_or_inconsistent_metadata_stop_before_writing(self):
        notes = self.root / "docs" / self.notes
        notes.write_text("Existing text", encoding="utf-8")
        with self.assertRaises(ValueError):
            self.release()
        self.assertEqual(notes.read_text(encoding="utf-8"), "Existing text")
        notes.unlink()
        (self.root / "README.md").write_text("Unexpected format", encoding="utf-8")
        with self.assertRaises(ValueError):
            self.release()
        self.assertEqual(json.loads(self.read("docs/versions.json")), self.versions)
        self.assertFalse(notes.exists())


if __name__ == "__main__":
    unittest.main()
