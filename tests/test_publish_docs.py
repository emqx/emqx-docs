"""Test publication ordering and interrupted uploads without any cloud access."""

from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / ".github/scripts"))
from publish_docs import PHASES, plan_uploads, publish


class PublishDocsTests(unittest.TestCase):
    def setUp(self):
        tmp = TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.dist = self.root / "dist"
        self.old = Path("en/emqx/v6.3/develop/data-integration/rules.html")
        self.compat = Path("en/emqx/v6.3/develop/_legacy/data-integration/rules.html")
        self.new = Path("en/emqx/v6.3/develop/integrations/rule-engine.html")
        self.ja = Path("ja/emqx/v6.3/develop/data-integration/rules.html")
        self.source = {
            Path("assets/app.new.js"): b"new asset",
            self.new: b"new page",
            self.compat: b"new redirect",
            self.old: b"new redirect",
            self.ja: b"updated Japanese",
            self.new.with_suffix(".md"): b"markdown content",
            Path("api/emqx_v6.3_directory.json"): b"new navigation",
            Path("hashmap.json"): b"new hashmap",
        }
        for path, content in self.source.items():
            target = self.dist / path
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(content)

    def setup_store(self):
        return {
            self.old: b"old page",
            self.compat: b"old redirect",
            self.ja: b"old Japanese",
            Path("assets/app.old.js"): b"old asset",
            Path("en/emqx/v6.2/develop/old.html"): b"other version",
        }

    def test_each_path_is_planned_once(self):
        plan = plan_uploads(self.dist)
        self.assertEqual(tuple(plan), PHASES)
        self.assertCountEqual([p for paths in plan.values() for p in paths], self.source)
        self.assertIn(self.new, plan["pages"])
        self.assertEqual(plan["compatibility"], [self.compat])
        self.assertEqual(plan["redirects"], [self.old])

    def test_uploads_preserve_old_objects_and_order(self):
        for destination in ("s3://test-bucket/", "cos://test-bucket/"):
            with self.subTest(destination=destination):
                store = self.setup_store()
                original = store.copy()
                phases = []

                def fake_upload(command, cwd, check):
                    self.assertTrue(check)
                    self.assertNotIn("rm", command)
                    self.assertNotIn("--delete", command)
                    self.assertEqual(command[-2:], ["./", destination])
                    phases.append(cwd.name)
                    if cwd.name in ("compatibility", "redirects"):
                        self.assertEqual(store[self.new], self.source[self.new])
                    if cwd.name == "redirects":
                        self.assertEqual(store[self.compat], self.source[self.compat])
                    if destination.startswith("cos://"):
                        self.assertEqual("--meta" in command, cwd.name == "markdown")

                    for path in cwd.rglob("*"):
                        if path.is_file():
                            store[path.relative_to(cwd)] = path.read_bytes()
                            self.assertTrue(original.keys() <= store.keys())

                with patch("publish_docs.subprocess.run", side_effect=fake_upload):
                    publish(self.dist, destination)
                self.assertEqual(tuple(phases), PHASES)
                self.assertEqual(store, original | self.source)
                self.assertEqual(
                    {p: (self.dist / p).read_bytes() for p in self.source},
                    self.source,
                )

    def test_interrupted_upload_preserves_objects_and_allows_retry(self):
        for destination in ("s3://test-bucket/", "cos://test-bucket/"):
            for failed_phase in PHASES:
                with self.subTest(destination=destination, failed_phase=failed_phase):
                    store = self.setup_store()
                    original = store.copy()
                    phases = []

                    def fake_upload(command, cwd, check):
                        phases.append(cwd.name)
                        for path in sorted(cwd.rglob("*")):
                            if path.is_file():
                                store[path.relative_to(cwd)] = path.read_bytes()
                                if cwd.name == failed_phase:
                                    raise subprocess.CalledProcessError(2, command)

                    with patch("publish_docs.subprocess.run", side_effect=fake_upload):
                        with self.assertRaises(subprocess.CalledProcessError):
                            publish(self.dist, destination)
                    self.assertEqual(phases, list(PHASES[:PHASES.index(failed_phase) + 1]))
                    self.assertTrue(original.keys() <= store.keys())
                    if store[self.old] != original[self.old]:
                        self.assertEqual(store[self.new], self.source[self.new])
                        self.assertEqual(store[self.compat], self.source[self.compat])
                    else:
                        self.assertEqual(store[self.old], original[self.old])

                    def retry(command, cwd, check):
                        for path in cwd.rglob("*"):
                            if path.is_file():
                                store[path.relative_to(cwd)] = path.read_bytes()

                    with patch("publish_docs.subprocess.run", side_effect=retry):
                        publish(self.dist, destination)
                    self.assertEqual(store, original | self.source)

    def test_missing_legacy_copy_fails_before_upload(self):
        (self.dist / self.old).unlink()
        with patch("publish_docs.subprocess.run") as run:
            with self.assertRaises(ValueError):
                publish(self.dist, "s3://test-bucket/")
            run.assert_not_called()


if __name__ == "__main__":
    unittest.main()
