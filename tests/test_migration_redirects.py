"""Verify that compatibility pages require real destinations and fragments."""

import json
from pathlib import Path
from shutil import copytree
import sys
from tempfile import TemporaryDirectory
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / ".github/scripts"))
from build_migration_redirects import WEBHOOK_FRAGMENTS, build_redirects, write_redirect


class MigrationRedirectTests(unittest.TestCase):
    def setUp(self):
        workspace = TemporaryDirectory()
        self.addCleanup(workspace.cleanup)
        self.dist = Path(workspace.name)
        for locale, fragments in WEBHOOK_FRAGMENTS.items():
            target = self.dist / locale / "emqx/v6.3/develop/data-integration/webhook.html"
            target.parent.mkdir(parents=True)
            target.write_text(
                "<html><head></head><body>" + "".join(f'<h2 id="{name}"></h2>' for name in set(fragments.values())) + "</body></html>",
                encoding="utf-8",
            )

        manifest = Path(__file__).resolve().parents[1] / ".github/scripts/integration_redirects.json"
        for locale, routes in json.loads(manifest.read_text(encoding="utf-8")).items():
            anchors_by_page = {}
            for route in routes.values():
                anchors_by_page.setdefault(route["target"], set())
                pages = route.get("fragment_pages", {})
                for old_anchor, anchor in route["fragments"].items():
                    page = pages.get(old_anchor, route["target"])
                    anchors_by_page.setdefault(page, set()).add(anchor)
            for page, anchors in anchors_by_page.items():
                target = self.dist / locale / "emqx/v6.3/develop" / page
                target.parent.mkdir(parents=True, exist_ok=True)
                target.write_text(
                    "<html><head></head><body>" + "".join(f'<h2 id="{name}"></h2>' for name in anchors if name) + "</body></html>",
                    encoding="utf-8",
                )

    def test_restored_pages_keep_document_and_historical_fragments(self):
        build_redirects(self.dist, "emqx", "v6.3")
        for locale in ("en", "zh", "ja"):
            base = self.dist / locale / "emqx/v6.3/develop"
            webhook = (base / "data-integration/webhook.html").read_text()
            self.assertIn('<h2 id=', webhook)
            rule_start = (base / "data-integration/rule-get-started.html").read_text()
            self.assertIn('<h2 id=', rule_start)
            self.assertIn("/data-integration/manage-rules.html", rule_start)
            introduction = (base / "data-integration/introduction.html").read_text()
            self.assertIn("/data-integration/data-bridges.html", introduction)
            self.assertFalse((base / "_legacy").exists())

    def test_azure_upload_tabs_keep_legacy_links(self):
        build_redirects(self.dist, "emqx", "v6.3")
        for locale in ("en", "zh", "ja"):
            with self.subTest(locale=locale):
                base = self.dist / locale / "emqx/v6.3/develop/data-integration"
                page = (base / "azure-blob-storage.html").read_text()
                self.assertIn('window.addEventListener("hashchange", showPanel)', page)
                self.assertNotIn('showPanel', (base / "s3.html").read_text())
                if locale == "ja":
                    for old, current in (("direct-upload-pane", "直接アップロード-pane"),
                                         ("aggregate-upload-pane", "集約アップロード-pane")):
                        self.assertIn(f'"{old}": "/ja/emqx/v6.3/develop/data-integration/'
                                      f'azure-blob-storage.html#{current}"', page)
                        self.assertNotIn(f'id="{old}"', page)

    def test_original_paths_exist_for_both_versions(self):
        manifest = Path(__file__).resolve().parents[1] / ".github/scripts/integration_redirects.json"
        routes = json.loads(manifest.read_text(encoding="utf-8"))
        for locale in routes:
            copytree(self.dist / locale / "emqx/v6.3", self.dist / locale / "emqx/latest")
        for version in ("v6.3", "latest"):
            build_redirects(self.dist, "emqx", version)
            for locale, locale_routes in routes.items():
                base = self.dist / locale / "emqx" / version / "develop"
                for old_path in (*locale_routes, "data-integration/webhook.html"):
                    with self.subTest(version=version, locale=locale, path=old_path):
                        self.assertTrue((base / old_path).is_file())
                self.assertFalse((base / "_legacy").exists())

    def test_original_resources_remain_in_place(self):
        base = self.dist / "en/emqx/v6.3/develop"
        resource = base / "data-integration/assets/example.png"
        resource.parent.mkdir(parents=True)
        resource.write_bytes(b"image")
        build_redirects(self.dist, "emqx", "v6.3")
        self.assertEqual(resource.read_bytes(), b"image")

    def test_rule_udf_redirect_targets_the_plugin_catalog(self):
        build_redirects(self.dist, "emqx", "v6.3")
        for locale, old_anchor in (("en", "user-defined-function"), ("zh", "自定义函数")):
            with self.subTest(locale=locale):
                prefix = f"{locale}/emqx/v6.3"
                old_page = self.dist / prefix / "develop/data-integration/rule-sql-user-defined-function.html"
                redirect = old_page.read_text(encoding="utf-8")
                target = f"/{prefix}/guides/extensions/plugin-catalog/6.3/emqx-rule-udf.html"
                self.assertIn(f'<link rel="canonical" href="{target}">', redirect)
                self.assertIn(f'const fragments = {json.dumps({old_anchor: ""}, ensure_ascii=False)};', redirect)

    def test_translated_japanese_heading_preserves_historical_fragment(self):
        for locale, anchor in (("en", "new-heading"), ("ja", "新しい見出し")):
            page = self.dist / locale / "emqx/v6.3/develop/data-integration/example.html"
            page.parent.mkdir(parents=True, exist_ok=True)
            page.write_text(f'<html><head></head><body><h2 id="{anchor}">Example</h2></body></html>')
        route = {"target": "data-integration/example.html", "fragments": {"old-heading": "new-heading", "": ""}}
        write_redirect(self.dist, "ja/emqx/v6.3/develop", "data-integration/example.html", route, "ja")
        self.assertIn('/data-integration/example.html#新しい見出し', page.read_text())
        self.assertIn('<h2 id="新しい見出し">', page.read_text())
        self.assertNotIn('"":', page.read_text())

    def test_fail_if_target_anchor_is_missing(self):
        target = self.dist / "en/emqx/v6.3/develop/data-integration/webhook.html"
        target.write_text("", encoding="utf-8")
        with self.assertRaisesRegex(ValueError, "Missing redirect fragments"):
            build_redirects(self.dist, "emqx", "v6.3")
