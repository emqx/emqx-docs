"""Verify that production pruning keeps legacy entry points outside the sidebar."""

import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


REPO = Path(__file__).resolve().parents[1]


class LegacyEntryPointTests(unittest.TestCase):
    def test_preserves_legacy_entry_points_without_retaining_unlisted_pages(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "directory.json").write_text(
                json.dumps({"en": [], "cn": [], "ja": []}), encoding="utf-8"
            )
            legacy_pages = [
                root / locale / page
                for locale in ("en_US", "zh_CN")
                for page in (
                    "develop/data-integration/introduction.md",
                    "guides/access-control/overview.md",
                )
            ]
            unlisted_page = root / "en_US/develop/data-integration/unlisted.md"
            for page in [*legacy_pages, unlisted_page]:
                page.parent.mkdir(parents=True, exist_ok=True)
                page.write_text("# Test page\n", encoding="utf-8")

            subprocess.run(
                [
                    sys.executable,
                    str(REPO / ".github/scripts/remove_unused.py"),
                    "directory.json",
                    str(root),
                ],
                check=True,
                capture_output=True,
            )

            for page in legacy_pages:
                with self.subTest(page=page):
                    self.assertTrue(page.is_file())
            self.assertFalse(unlisted_page.exists())
