#!/usr/bin/env python3
"""Regression tests for documentation source checks."""

from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path


TOOLS = Path(__file__).resolve().parent
sys.path.insert(0, str(TOOLS))

from check_docs import OUTPUT_PATTERN, PASCAL_BLOCK_PATTERN, check_recipe_examples  # noqa: E402


class CheckDocsTests(unittest.TestCase):
    def test_quick_starts_match_the_compiled_parallel_loop(self) -> None:
        root = TOOLS.parent
        example = root / "examples/documentation/13_parallel_for.pas"
        program = example.read_text(encoding="utf-8")
        expected = example.with_suffix(".output").read_text(encoding="utf-8")
        for path in ("README.md", "docs/getting-started/installation.md"):
            with self.subTest(path=path):
                page = (root / path).read_text(encoding="utf-8")
                self.assertIn(program, PASCAL_BLOCK_PATTERN.findall(page))
                self.assertIn(expected, OUTPUT_PATTERN.findall(page))

    def test_rejects_stale_example_output(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            program = "program Hello;\nbegin\n  WriteLn(42);\nend.\n"
            (root / "hello.pas").write_text(program, encoding="utf-8")
            (root / "hello.output").write_text("42\n", encoding="utf-8")
            recipe = root / "recipes.md"
            recipe.write_text(
                "## Hello\n\n```pascal\n" + program + "```\n\n"
                "```text\n41\n```\n\n[Source program](hello.pas)\n",
                encoding="utf-8",
            )
            self.assertTrue(any("hello.output" in e for e in check_recipe_examples(recipe, root)))

    def test_rejects_a_closing_fence_on_the_last_line_of_pascal(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            program = "program Hello;\nbegin\nend."
            (root / "hello.pas").write_text(program, encoding="utf-8")
            recipe = root / "recipes.md"
            recipe.write_text(
                "## Hello\n\n```pascal\n" + program + "```\n\n[Source program](hello.pas)\n",
                encoding="utf-8",
            )
            self.assertTrue(check_recipe_examples(recipe, root))

    def test_accepts_a_recipe_block_that_matches_its_source_program(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            example = root / "examples" / "documentation" / "hello.pas"
            example.parent.mkdir(parents=True)
            program = "program Hello;\nbegin\nend.\n"
            example.write_text(program, encoding="utf-8")
            recipe = root / "docs" / "guides" / "recipes.md"
            recipe.parent.mkdir(parents=True)
            recipe.write_text(
                "## Hello\n\n```pascal\n" + program + "```\n\n"
                "[Source program](../../examples/documentation/hello.pas)\n",
                encoding="utf-8",
            )
            self.assertEqual([], check_recipe_examples(recipe, root))

    def test_reports_recipe_code_that_has_drifted_from_its_source_program(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            example = root / "examples" / "documentation" / "hello.pas"
            example.parent.mkdir(parents=True)
            example.write_text("program Hello;\nbegin\nend.\n", encoding="utf-8")
            recipe = root / "docs" / "start" / "recipes.md"
            recipe.parent.mkdir(parents=True)
            recipe.write_text(
                "## Hello\n\n```pascal\nprogram Hello;\nbegin\n  Writeln('drift');\nend.\n```\n\n"
                "[Source program](../../examples/documentation/hello.pas)\n",
                encoding="utf-8",
            )
            self.assertTrue(any("does not match" in error for error in check_recipe_examples(recipe, root)))


if __name__ == "__main__":
    unittest.main()
