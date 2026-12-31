"""Check expanded documentation links, anchors, and source preservation."""
from pathlib import Path
import sys
import unittest
import re
import html

REPO = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO / ".github/scripts"))
from urllib.parse import unquote, urlsplit
from markdown_sections import _code_spans, _headings, _rewrite_links, expand_markdown


def anchor_ids(text):
    """Accept rendered HTML compatibility anchors, but not examples in code."""
    spans = _code_spans(text)
    aliases = {
        html.unescape(match[2])
        for match in re.finditer(r'<a\s+[^>]*\bid\s*=\s*([\x22\x27])(.*?)\1', text)
        if not any(start <= match.start() < end for start, end in spans)
    }
    return {h.slug for h in _headings(text)} | aliases


PAGES = (
    'index.md',
    'get-started/quick-start.md',
    'get-started/connect-client.md',
    'get-started/publish-subscribe.md',
    'develop/clients/test-clients.md',
    'develop/mqtt/overview.md',
    'develop/mqtt/core-concepts.md',
    'develop/mqtt/basics.md',
    'develop/mqtt/message-ordering.md',
    'get-started/topics-and-wildcards.md',
    'get-started/qos.md',
    'develop/mqtt/wildcard-subscriptions.md',
    'develop/mqtt/shared-subscriptions.md',
    'develop/mqtt/exclusive-subscriptions.md',
    'develop/mqtt/retained-messages.md',
    'develop/mqtt/will-messages.md',
    'develop/mqtt/delayed-publish.md',
    'develop/mqtt/auto-subscribe.md',
    'develop/mqtt/topic-rewrite.md',
    'develop/mqtt/advanced-messaging.md',
    'develop/mqtt/backend-consumers.md',
    'develop/message-queue/message-queue-concept.md',
    'develop/message-queue/message-queue-quick-start.md',
    'develop/message-queue/message-queue-task.md',

    'get-started/password-authentication.md',
    'get-started/topic-permissions.md',
    'develop/authentication/index.md',
    'develop/authentication/password-backends.md',
    'develop/authentication/built-in-database.md',
    'develop/authorization/index.md',
    'develop/authorization/built-in-database.md',
    'get-started/connect-over-tls.md',
    'develop/tls/index.md',
    'develop/tls/enable.md',
    'develop/tls/client-examples.md',
    'develop/tls/certificates.md',
    'develop/tls/crl.md',
    'develop/tls/ocsp.md',
    'develop/tls/psk.md',
    'develop/data-integration/alloydb.md',
    'develop/data-integration/apache-doris.md',
    'develop/data-integration/azure-blob-storage.md',
    'develop/data-integration/azure-event-grid-receive.md',
    'develop/data-integration/azure-event-grid-reference.md',
    'develop/data-integration/azure-event-grid.md',
    'develop/data-integration/data-bridge-azure-event-hub.md',
    'develop/data-integration/bigquery.md',
    'develop/data-integration/bigtable.md',
    'develop/data-integration/data-bridge-cassa.md',
    'develop/data-integration/data-bridge-clickhouse.md',
    'develop/data-integration/cockroachdb.md',
    'develop/data-integration/confluent-sink.md',
    'develop/data-integration/data-bridge-couchbase.md',
    'develop/data-integration/databricks.md',
    'develop/data-integration/data-bridge-datalayers.md',
    'develop/data-integration/delivery.md',
    'develop/data-integration/disk-log.md',
    'develop/data-integration/data-bridge-dynamo.md',
    'develop/data-integration/elasticsearch.md',
    'develop/data-integration/emqx-tables.md',
    'develop/data-integration/data-bridge-gcp-pubsub-receive.md',
    'develop/data-integration/data-bridge-gcp-pubsub-reference.md',
    'develop/data-integration/data-bridge-gcp-pubsub.md',
    'develop/data-integration/data-bridge-greptimedb.md',
    'develop/data-integration/data-bridge-webhook.md',
    'develop/data-integration/webhook.md',
    'develop/data-integration/data-bridges.md',
    'develop/data-integration/data-bridge-influxdb.md',
    'develop/data-integration/data-bridge-iotdb.md',
    'develop/data-integration/data-bridge-kafka-receive.md',
    'develop/data-integration/data-bridge-kafka-reference.md',
    'develop/data-integration/data-bridge-kafka.md',
    'develop/data-integration/data-bridge-kinesis.md',
    'develop/data-integration/lindorm.md',
    'develop/data-integration/connector.md',
    'develop/data-integration/manage-rules.md',
    'develop/data-integration/data-bridge-mongodb.md',
    'develop/data-integration/data-bridge-mqtt-receive.md',
    'develop/data-integration/data-bridge-mqtt-reference.md',
    'develop/data-integration/data-bridge-mqtt.md',
    'develop/data-integration/data-bridge-mysql.md',
    'develop/data-integration/data-bridge-opents.md',
    'develop/data-integration/data-bridge-oracle.md',
    'develop/data-integration/data-bridge-pgsql.md',
    'develop/data-integration/data-bridge-pulsar.md',
    'develop/data-integration/quasardb.md',
    'develop/data-integration/data-bridge-rabbitmq-receive.md',
    'develop/data-integration/data-bridge-rabbitmq-reference.md',
    'develop/data-integration/data-bridge-rabbitmq.md',
    'develop/data-integration/data-bridge-redis.md',
    'develop/data-integration/redshift.md',
    'develop/data-integration/data-bridge-rocketmq.md',
    'develop/data-integration/rules.md',
    'develop/data-integration/rule-sql-events-and-fields.md',
    'develop/data-integration/rule-sql-builtin-functions.md',
    'develop/data-integration/rule-sql-syntax.md',
    'develop/data-integration/rule-get-started.md',
    'develop/data-integration/s3-tables.md',
    'develop/data-integration/s3.md',
    'develop/data-integration/snowflake.md',
    'develop/data-integration/data-bridge-sqlserver.md',
    'develop/data-integration/syskeeper.md',
    'develop/data-integration/tablestore.md',
    'develop/data-integration/data-bridge-tdengine.md',
    'develop/data-integration/data-bridge-timescale.md',
    'develop/data-integration/timestream-for-influxdb.md',
    'develop/data-integration/smart-data-hub.md',
    'develop/data-integration/schema-validation.md',
    'develop/data-integration/message-transformation.md',
    'develop/data-integration/schema-registry-example-avro.md',
    'develop/data-integration/schema-registry-example-protobuf.md',
    'develop/data-integration/schema-registry-example-json.md',
    'develop/data-integration/schema-registry-example-external-http.md',
    'develop/data-integration/sparkplug.md',
    'develop/data-integration/schema-registry.md',
    'develop/data-integration/rule-sql-jq.md',
)


class DocumentationLinkTests(unittest.TestCase):
    def test_mqtt_extensions_keep_legacy_headings(self):
        legacy = {
            ("en_US", "delayed-publish"): {
                "delayed-publish",
                "configure-delayed-publish-via-dashboard",
                "publish-delayed-messages-with-mqttx-desktop",
                "publish-delayed-messages-with-mqttx-cli",
                "clear-retained-messages-with-delayed-republish",
            },
            ("en_US", "auto-subscription"): {
                "auto-subscribe",
                "configure-auto-subscribe-via-dashboard",
                "try-auto-subscription-using-mqttx-desktop",
                "try-auto-subscription-using-mqttx-cli",
                "placeholders",
            },
            ("en_US", "topic-rewrite"): {
                "topic-rewrite",
                "configure-topic-rewrite-rules",
                "example",
            },
            ("zh_CN", "delayed-publish"): {
                "延迟发布",
                "通过-dashboard-配置延迟发布",
                "使用-mqttx-desktop-延迟发布",
                "使用-mqttx-cli-延迟发布",
                "通过延迟重新发布清除保留消息",
            },
            ("zh_CN", "auto-subscription"): {
                "自动订阅",
                "通过-dashboard-配置自动订阅",
                "使用-mqttx-desktop-尝试自动订阅",
                "使用-mqttx-cli-尝试自动订阅",
                "占位符",
            },
            ("zh_CN", "topic-rewrite"): {
                "主题重写",
                "配置主题重写规则",
                "示例",
            },
        }
        for (locale, old), expected in legacy.items():
            root = REPO / locale
            new = "auto-subscribe" if old == "auto-subscription" else old
            for path in (f"get-started/messaging/mqtt-{old}.md", f"develop/mqtt/{new}.md"):
                with self.subTest(locale=locale, page=path):
                    text = expand_markdown(root / path, root, project_root=root).text
                    self.assertFalse(expected - anchor_ids(text))

    def test_mqtt_feature_pages_preserve_legacy_title_anchors(self):
        for stem, en, zh in (
            ("shared-subscription", "mqtt-shared-subscription", "共享订阅"),
            ("exclusive-subscription", "exclusive-subscription", "排它订阅"),
            ("retained-message", "mqtt-retained-message", "保留消息"),
            ("will-message", "mqtt-will-message", "遗嘱消息"),
        ):
            for locale, anchor in (("en_US", en), ("zh_CN", zh)):
                root = REPO / locale
                for name in (f"get-started/messaging/mqtt-{stem}.md", f"develop/mqtt/{stem}s.md"):
                    with self.subTest(locale=locale, page=name):
                        text = expand_markdown(root / name, root, project_root=root).text
                        self.assertIn(anchor, anchor_ids(text))

    def test_udf_rule_test_links_target_the_new_sql_test_section(self):
        for locale, anchor in (("en_US", "test-the-sql-before-adding-an-action"),
                               ("zh_CN", "添加动作前测试-sql")):
            with self.subTest(locale=locale):
                root = REPO / locale
                plugin = root / "guides/extensions/plugin-catalog/6.3/emqx-rule-udf.md"
                target = root / "develop/data-integration/rule-get-started.md"
                self.assertIn(f"](../../../../develop/data-integration/rule-get-started.md#{anchor})",
                              plugin.read_text(encoding="utf-8"))
                self.assertIn(anchor, anchor_ids(target.read_text(encoding="utf-8")))

    def test_batch_pages_expand_and_local_links_resolve(self):
        pages = (*PAGES, 'get-started/feature.md')
        for locale, name in [('en_US', page) for page in pages] + [
            ('zh_CN', page) for page in pages
            if page.startswith(('develop/mqtt/', 'develop/message-queue/')) or page == 'get-started/feature.md'
        ]:
            root = REPO / locale
            with self.subTest(locale=locale, page=name):
                path = root / name
                original = path.read_bytes()
                text = expand_markdown(path, root, project_root=root).text
                self.assertNotIn("<!-- include:", text)
                self.assertEqual(len([h for h in _headings(text) if h.level == 1]), 1)
                # Preserved overview content predates this batch and is not
                # silently repaired by the new-content link check.
                text = text.split("::: details EMQX Overview and Use Cases", 1)[0]
                def check(url, **kwargs):
                    parts = urlsplit(url)
                    if parts.scheme or parts.netloc:
                        return url
                    target = (path.parent / unquote(parts.path)).resolve() if parts.path else path
                    self.assertTrue(target.is_relative_to(root.resolve()), (name, url))
                    self.assertTrue(target.is_file(), (name, url))
                    if parts.fragment and target.suffix == ".md":
                        body = expand_markdown(target, root, project_root=root).text
                        self.assertIn(unquote(parts.fragment), anchor_ids(body), (name, url))
                    return url
                _rewrite_links(text, text, check)
                self.assertEqual(path.read_bytes(), original)


if __name__ == "__main__":
    unittest.main()
