"""Check documentation roles, navigation, and learning-path continuity."""
from pathlib import Path
import json
import subprocess
import sys
import unittest

REPO = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO / ".github/scripts"))
import yaml


class DocumentationStructureTests(unittest.TestCase):
    def test_migrated_pages_have_descriptions_without_redundant_titles(self):
        from test_documentation_links import PAGES
        from markdown_sections import expand_markdown
        root = REPO / "en_US"
        for name in PAGES:
            with self.subTest(page=name):
                path = root / name
                text = path.read_text()
                metadata = yaml.safe_load(text.split("---", 2)[1])
                self.assertIsInstance(metadata["description"], str)
                self.assertTrue(metadata["description"].strip())
                self.assertNotIn("title", metadata)
                self.assertFalse(set(metadata) - {
                    "description", "prev", "next", "aside", "pageClass",
                })
                expanded = expand_markdown(path, root, project_root=root).text
                self.assertEqual(expanded.count("\ndescription:"), 1)

    def test_wildcard_tutorial_and_reference_have_distinct_roles(self):
        tutorial = (REPO / "en_US/get-started/topics-and-wildcards.md").read_text()
        reference = (REPO / "en_US/develop/mqtt/wildcard-subscriptions.md").read_text()
        self.assertNotIn("<!-- include:", tutorial)
        self.assertIn("## Wildcard Basics", tutorial)
        self.assertIn("## Verify Single-Level Matching", tutorial)
        self.assertIn("## Verify Multi-Level Matching", tutorial)
        self.assertIn("reading-003", tutorial)
        self.assertNotIn("```bash", reference)
        self.assertIn("## Choose a Filter", reference)
        self.assertIn("## Design and Troubleshoot Filters", reference)
        self.assertIn("topics-and-wildcards.md#verify-single-level-matching", reference)
        self.assertIn("topics-and-wildcards.md#verify-multi-level-matching", reference)

    def test_file_transfer_has_one_standalone_group(self):
        def file_transfer_paths(items):
            for item in items:
                if item.get("path", "").startswith("develop/file-transfer/"):
                    yield item["path"]
                yield from file_transfer_paths(item.get("children", []))

        expected = ["develop/file-transfer/" + page for page in
                    ("introduction", "quick-start", "broker", "client")]
        for edition in ("ce", "ee"):
            generated = json.loads(subprocess.check_output([sys.executable, "-B", "gen.py", edition], cwd=REPO))
            for lang, title in (("en", "File Transfer"), ("cn", "文件传输"), ("ja", "ファイル転送")):
                with self.subTest(edition=edition, lang=lang):
                    develop = generated[lang]["/develop/"]
                    groups = [item for item in develop if item.get("path") == expected[0]]
                    self.assertEqual(len(groups), 1)
                    group = groups[0]
                    self.assertEqual(group["title"], title)
                    self.assertTrue(group["collapsed"])
                    self.assertEqual([item["path"] for item in group["children"]], expected[1:])
                    self.assertEqual(list(file_transfer_paths(develop)), expected)

    def test_develop_pages_use_canonical_navigation_groups(self):
        tree = yaml.safe_load((REPO / "dir.yaml").read_text())
        groups = {x.get("title_en"): x for x in tree["/develop/"]
                  if isinstance(x, dict) and x.get("lang", "en") == "en"}
        self.assertNotIn("Client Testing and MQTT Basics", groups)
        self.assertNotIn("TLS and Certificates", groups)
        self.assertEqual(groups["Client Connections"]["children"][:2], ["develop/clients/overview", "develop/clients/test-clients"])
        tls = groups["Client Connections"]["children"][2]
        self.assertEqual(tls["title_en"], "MQTT over TLS")
        self.assertEqual(tls["path"], "develop/tls/index")
        self.assertEqual([entry if isinstance(entry, str) else entry["path"]
                          for entry in tls["children"]], [
            "develop/tls/" + name for name in (
                "enable", "client-examples", "certificates", "crl", "ocsp", "psk",
            )
        ])
        self.assertNotIn("lang", groups["Client Connections"])

    def test_mqtt_messaging_navigation(self):
        for edition in ("ce", "ee"):
            generated = json.loads(subprocess.check_output([sys.executable, "-B", "gen.py", edition], cwd=REPO))
            for lang, title in (("en", "MQTT Messaging"), ("cn", "MQTT 消息"), ("ja", "MQTT メッセージングの基礎")):
                with self.subTest(edition=edition, lang=lang):
                    groups = [g for g in generated[lang]["/develop/"]
                              if any(c.get("path") == "develop/mqtt/basics" for c in g.get("children", []))]
                    self.assertEqual(len(groups), 1)
                    group = groups[0]
                    self.assertEqual(group["title"], title)
                    self.assertTrue(group["collapsed"])
                    if lang == "ja":
                        self.assertNotIn("path", group)
                        pages = ["basics", "wildcard-subscriptions"]
                    else:
                        self.assertEqual(group["path"], "develop/mqtt/overview")
                        pages = ["core-concepts", "basics", "message-ordering", "wildcard-subscriptions",
                                 "shared-subscriptions", "exclusive-subscriptions", "retained-messages", "will-messages",
                                 "delayed-publish", "auto-subscribe", "topic-rewrite",
                                 "advanced-messaging", "backend-consumers"]
                        labels = (["MQTT Core Concepts", "MQTT Connection and Delivery Basics",
                                   "Message Ordering", "Wildcard Subscriptions", "Shared Subscriptions",
                                   "Exclusive Subscriptions", "Retained Messages", "Will Messages",
                                   "Delayed Publish", "Auto Subscribe", "Topic Rewrite",
                                   "Choose Advanced Messaging Features", "Design Backend MQTT Consumers"] if lang == "en" else
                                  ["MQTT 核心概念", "MQTT 连接与消息传递基础", "消息顺序", "通配符订阅",
                                   "共享订阅", "排他订阅", "保留消息", "遗嘱消息",
                                   "延迟发布", "自动订阅", "主题重写",
                                   "选择高级消息功能", "设计后端 MQTT 消费者"])
                        queue = group["children"][-1]
                        self.assertEqual(queue["path"], "develop/message-queue/message-queue-concept")
                        self.assertEqual([c["title"] for c in queue["children"]],
                                         ["Consume Messages from a Queue", "Manage Message Queues"]
                                         if lang == "en" else ["从消息队列消费消息", "管理消息队列"])
                        labels.append("Message Queue" if lang == "en" else "消息队列")
                        self.assertEqual([c["title"] for c in group["children"]], labels)
                        self.assertEqual([c["path"] for c in queue["children"]],
                                         ["develop/message-queue/message-queue-" + k for k in ("quick-start", "task")])
                    advanced = next(g for g in generated[lang]["/develop/"]
                                    if g.get("path") == "develop/advanced-features")
                    self.assertEqual(any(c.get("path") == "develop/message-queue/message-queue-concept"
                                         for c in advanced["children"]), lang == "ja")
                    children = group["children"] if lang == "ja" else group["children"][:-1]
                    self.assertEqual([c["path"] for c in children],
                                     ["develop/mqtt/" + page for page in pages])

    def test_essentials_navigation_and_task_sequence(self):
        tree = yaml.safe_load((REPO / "dir.yaml").read_text())
        groups = {x.get("title_en"): x for x in tree["/"]
                  if isinstance(x, dict) and x.get("lang", "en") == "en"}
        self.assertNotIn("First Steps", groups)
        self.assertEqual(groups["Get Started"]["path"], "./")
        self.assertEqual(groups["Get Started"]["title_cn"], "产品概览")
        self.assertEqual(groups["MQTT Essentials"]["title_cn"], "MQTT 基础教程")
        for title in ("Get Started", "MQTT Essentials", "Secure Your Clients"):
            self.assertTrue(groups[title]["collapsed"])
        self.assertEqual(groups["Quick Start"]["path"], "get-started/quick-start")
        quick_start = (REPO / "en_US/get-started/quick-start.md").read_text()
        metadata = yaml.safe_load(quick_start.split("---", 2)[1])
        self.assertNotIn("title", metadata)
        self.assertEqual(metadata["description"], "Run EMQX Enterprise locally, publish a message, and receive it with an MQTT client.")
        self.assertIn("# Quick Start: Send Your First MQTT Message\n", quick_start)
        self.assertNotIn("lang", groups["MQTT Essentials"])
        self.assertEqual(groups["MQTT Essentials"]["children"], [
            "get-started/connect-client", "get-started/publish-subscribe",
            "get-started/topics-and-wildcards", "get-started/qos",
        ])
        self.assertIn("(topics-and-wildcards.md)", (REPO / "en_US/get-started/publish-subscribe.md").read_text())
        self.assertIn("(qos.md)", (REPO / "en_US/get-started/topics-and-wildcards.md").read_text())

    def test_learning_path_pagers_do_not_return_to_legacy_quick_start(self):
        def metadata(name):
            text = (REPO / "en_US" / name).read_text()
            return yaml.safe_load(text.split("---", 2)[1])
        self.assertEqual(metadata("index.md")["next"], {
            "text": "What's New", "link": "./get-started/new-features",
        })
        chinese_home = (REPO / "zh_CN/index.md").read_text()
        self.assertEqual(yaml.safe_load(chinese_home.split("---", 2)[1])["next"], {
            "text": "全新功能", "link": "./get-started/new-features",
        })
        self.assertIs(metadata("get-started/quick-start.md")["prev"], False)
        self.assertNotIn("next: false", (REPO / "en_US/get-started/qos.md").read_text())


if __name__ == "__main__":
    unittest.main()
