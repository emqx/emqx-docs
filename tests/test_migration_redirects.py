"""Verify that compatibility pages require real destinations and fragments."""

import json
from pathlib import Path
from shutil import copytree
import sys
from tempfile import TemporaryDirectory
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / ".github/scripts"))
from build_migration_redirects import WEBHOOK_FRAGMENTS, build_redirects


class MigrationRedirectTests(unittest.TestCase):
    def setUp(self):
        workspace = TemporaryDirectory()
        self.addCleanup(workspace.cleanup)
        self.dist = Path(workspace.name)
        for locale, fragments in WEBHOOK_FRAGMENTS.items():
            target = self.dist / locale / "emqx/v6.3/develop/integrations/http/webhook.html"
            target.parent.mkdir(parents=True)
            target.write_text(
                "".join(f'<h2 id="{name}"></h2>' for name in set(fragments.values())),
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
                    "".join(f'<h2 id="{name}"></h2>' for name in anchors if name),
                    encoding="utf-8",
                )

    def test_build_only_english_and_chinese_redirects(self):
        build_redirects(self.dist, "emqx", "v6.3")
        for locale in WEBHOOK_FRAGMENTS:
            redirect = self.dist / locale / "emqx/v6.3/develop/data-integration/webhook.html"
            self.assertIn(f'/{locale}/emqx/v6.3/develop/integrations/http/webhook.html',
                          redirect.read_text(encoding="utf-8"))
            json_example = redirect.with_name("schema-registry-example-json.html")
            self.assertIn("/integrations/data-quality/json-schema.html",
                          json_example.read_text(encoding="utf-8"))
            rule_start = redirect.with_name("rule-get-started.html").read_text(encoding="utf-8")
            self.assertIn("/integrations/rules/create.html", rule_start)
            self.assertIn("/integrations/manage-rules.html", rule_start)
        self.assertFalse((self.dist / "ja").exists())

    def test_edge_compatibility_pages_match_legacy_routes(self):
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
                        old = base / old_path
                        compatibility = base / "_legacy" / old_path
                        self.assertEqual(old.read_bytes(), compatibility.read_bytes())
                        self.assertIn(f"/{locale}/emqx/{version}/", compatibility.read_text())

    def test_directory_redirect_keeps_published_resources(self):
        base = self.dist / "en/emqx/v6.3/develop"
        resource = base / "data-integration/assets/example.png"
        resource.parent.mkdir(parents=True)
        resource.write_bytes(b"image")
        build_redirects(self.dist, "emqx", "v6.3")
        self.assertEqual(
            resource.read_bytes(),
            (base / "_legacy/data-integration/assets/example.png").read_bytes(),
        )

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

    def test_fail_if_target_anchor_is_missing(self):
        target = self.dist / "en/emqx/v6.3/develop/integrations/http/webhook.html"
        target.write_text("", encoding="utf-8")
        with self.assertRaisesRegex(ValueError, "Missing redirect fragments"):
            build_redirects(self.dist, "emqx", "v6.3")
