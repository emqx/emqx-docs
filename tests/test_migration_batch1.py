"""Check legacy entry retention during the first migration batch."""
from pathlib import Path
import sys
import unittest

REPO = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO / ".github/scripts"))
import yaml


class MigrationCompatibilityTests(unittest.TestCase):
    def test_old_pages_and_navigation_are_retained(self):
        tree = yaml.safe_load((REPO / "dir.yaml").read_text())
        def paths(value):
            if isinstance(value, str):
                yield value
            elif isinstance(value, list):
                for item in value:
                    yield from paths(item)
            elif isinstance(value, dict):
                if "path" in value:
                    yield value["path"]
                for key, item in value.items():
                    if key != "path":
                        if isinstance(item, (dict, list)):
                            yield from paths(item)
        entries = set(paths(tree))
        for name in (
            "get-started/getting-started", "get-started/messaging/publish-and-subscribe",
            "get-started/mqtt-basics", "guides/network/emqx-mqtt-tls",
            "guides/network/crl", "guides/network/ocsp",
            "guides/network/psk-authentication", "guides/network/mqtt-client-tls",
        ):
            for locale in ("en_US", "zh_CN"):
                self.assertFalse((REPO / locale / (name + ".md")).exists())
            self.assertTrue((REPO / "ja_JP" / (name + ".md")).is_file())
            self.assertIn(name, entries)
        entry = next(item for item in tree["/"] if isinstance(item, dict)
                     and item.get("path") == "get-started/getting-started")
        self.assertEqual(entry["lang"], "ja")
        for locale, heading in (("en_US", "EMQX Overview and Use Cases"),
                                ("zh_CN", "EMQX 概览和使用场景")):
            self.assertNotIn("::: details " + heading, (REPO / locale / "index.md").read_text())


if __name__ == "__main__":
    unittest.main()
