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
    'develop/mqtt/basics.md',
    'get-started/topics-and-wildcards.md',
    'get-started/qos.md',
    'develop/mqtt/wildcard-subscriptions.md',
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
    'develop/integrations/alloydb/send.md',
    'develop/integrations/apache-doris/send.md',
    'develop/integrations/azure-blob/send.md',
    'develop/integrations/azure-event-grid/receive.md',
    'develop/integrations/azure-event-grid/reference.md',
    'develop/integrations/azure-event-grid/send.md',
    'develop/integrations/azure-event-hubs/send.md',
    'develop/integrations/bigquery/send.md',
    'develop/integrations/bigtable/send.md',
    'develop/integrations/cassandra/send.md',
    'develop/integrations/clickhouse/send.md',
    'develop/integrations/cockroachdb/send.md',
    'develop/integrations/confluent/send.md',
    'develop/integrations/couchbase/send.md',
    'develop/integrations/databricks/send.md',
    'develop/integrations/datalayers/send.md',
    'develop/integrations/delivery.md',
    'develop/integrations/disk-log/send.md',
    'develop/integrations/dynamodb/send.md',
    'develop/integrations/elasticsearch/send.md',
    'develop/integrations/emqx-tables/send.md',
    'develop/integrations/gcp-pubsub/receive.md',
    'develop/integrations/gcp-pubsub/reference.md',
    'develop/integrations/gcp-pubsub/send.md',
    'develop/integrations/greptimedb/send.md',
    'develop/integrations/http/send.md',
    'develop/integrations/http/webhook.md',
    'develop/integrations/index.md',
    'develop/integrations/influxdb/send.md',
    'develop/integrations/iotdb/send.md',
    'develop/integrations/kafka/receive.md',
    'develop/integrations/kafka/reference.md',
    'develop/integrations/kafka/send.md',
    'develop/integrations/kinesis/send.md',
    'develop/integrations/lindorm/send.md',
    'develop/integrations/manage-connectors.md',
    'develop/integrations/manage-rules.md',
    'develop/integrations/mongodb/send.md',
    'develop/integrations/mqtt/receive.md',
    'develop/integrations/mqtt/reference.md',
    'develop/integrations/mqtt/send.md',
    'develop/integrations/mysql/send.md',
    'develop/integrations/opentsdb/send.md',
    'develop/integrations/oracle/send.md',
    'develop/integrations/postgresql/send.md',
    'develop/integrations/pulsar/send.md',
    'develop/integrations/quasardb/send.md',
    'develop/integrations/rabbitmq/receive.md',
    'develop/integrations/rabbitmq/reference.md',
    'develop/integrations/rabbitmq/send.md',
    'develop/integrations/redis/send.md',
    'develop/integrations/redshift/send.md',
    'develop/integrations/rocketmq/send.md',
    'develop/integrations/rule-engine.md',
    'develop/integrations/rule-sql/events-and-fields.md',
    'develop/integrations/rule-sql/functions.md',
    'develop/integrations/rule-sql/syntax.md',
    'develop/integrations/rules/create.md',
    'develop/integrations/s3-tables/send.md',
    'develop/integrations/s3/send.md',
    'develop/integrations/snowflake/send.md',
    'develop/integrations/sqlserver/send.md',
    'develop/integrations/syskeeper/send.md',
    'develop/integrations/tablestore/send.md',
    'develop/integrations/tdengine/send.md',
    'develop/integrations/timescaledb/send.md',
    'develop/integrations/timestream-influxdb/send.md',
    'develop/integrations/data-quality/index.md',
    'develop/integrations/data-quality/validate.md',
    'develop/integrations/data-quality/transform.md',
    'develop/integrations/data-quality/avro.md',
    'develop/integrations/data-quality/protobuf.md',
    'develop/integrations/data-quality/json-schema.md',
    'develop/integrations/data-quality/external-http-schema.md',
    'develop/integrations/data-quality/sparkplug.md',
    'develop/integrations/data-quality/schema-registry.md',
    'develop/integrations/rules/jq.md',
)


class DocumentationLinkTests(unittest.TestCase):
    def test_udf_rule_test_links_target_the_new_sql_test_section(self):
        for locale, anchor in (("en_US", "test-the-sql-before-adding-an-action"),
                               ("zh_CN", "添加动作前测试-sql")):
            with self.subTest(locale=locale):
                root = REPO / locale
                plugin = root / "guides/extensions/plugin-catalog/6.3/emqx-rule-udf.md"
                target = root / "develop/integrations/rules/create.md"
                self.assertIn(f"](../../../../develop/integrations/rules/create.md#{anchor})",
                              plugin.read_text(encoding="utf-8"))
                self.assertIn(anchor, anchor_ids(target.read_text(encoding="utf-8")))

    def test_batch_pages_expand_and_local_links_resolve(self):
        root = REPO / "en_US"
        for name in PAGES:
            with self.subTest(page=name):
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
