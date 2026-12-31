"""Protect the batch4 task journeys and mixed new/legacy publication boundary."""
from pathlib import Path
import hashlib
from functools import lru_cache
import json
import re
import subprocess
import sys
import unittest
from urllib.parse import unquote, urlsplit

import yaml

REPO = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO / '.github/scripts'))
from markdown_sections import _rewrite_links
from test_documentation_links import PAGES, anchor_ids

BASELINE = json.loads((REPO / 'tests/fixtures/batch4-baseline.json').read_text())
BATCH4 = tuple(BASELINE['pages'])

def restored_path(path):
    suffix = '.md' if path.endswith('.md') else ''
    key = path.removesuffix(suffix) if suffix else path
    return BASELINE['restored_paths'][key] + suffix


def code_hashes(text):
    bodies = re.findall(r'^\s*```[^\n]*\n(.*?)^\s*```\s*$', text, re.M | re.S)
    return [hashlib.sha256('\n'.join(s.rstrip() for s in body.splitlines()).strip().encode()).hexdigest()
            for body in bodies]


def entries(value):
    if isinstance(value, dict):
        if 'path' in value:
            yield value['path'], value.get('title', '')
        for child in value.values():
            if isinstance(child, (dict, list)):
                yield from entries(child)
    elif isinstance(value, list):
        for child in value:
            yield from entries(child)


@lru_cache(maxsize=1)
def generated_navigation():
    return {
        edition: json.loads(subprocess.check_output(
            [sys.executable, str(REPO / 'gen.py'), edition], cwd=REPO, text=True))
        for edition in ('ce', 'ee')
    }


class IntegrationTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.generated = generated_navigation()

    def guide(self, name):
        return (REPO / 'en_US' / name).read_text()

    def test_exact_scope_and_reviewed_code_examples(self):
        self.assertEqual(len(BATCH4), 77)
        integration_pages = {name for name in PAGES
                             if name.startswith(('develop/data-integration/', 'develop/flow-designer/'))}
        self.assertEqual(integration_pages, set(BATCH4))
        self.assertTrue(all(name.startswith(('develop/data-integration/', 'develop/flow-designer/')) for name in BATCH4))
        for name, expected in BASELINE['pages'].items():
            with self.subTest(page=name):
                self.assertEqual(code_hashes(self.guide(name)), expected['code_blocks'])
                self.assertNotIn('../../reference/integrations/', self.guide(name))

    def test_all_new_routes_generate_and_legacy_entries_remain(self):
        for edition, config in self.generated.items():
            en = dict(entries(config['en']))
            for name in BATCH4:
                self.assertIn(name.removesuffix('.md'), en, (edition, name))
            for old in BASELINE['legacy']:
                self.assertIn(old.removeprefix('en_US/').removesuffix('.md'), en)
            self.assertEqual(en['develop/data-integration/data-bridge-kafka'], 'Send from EMQX')
            self.assertEqual(en['develop/data-integration/rule-sql-builtin-functions'], 'SQL Functions')
            nav = dict(entries(config['nav']['en']))
            self.assertIn('develop/developer-guide', nav)
            self.assertNotIn('operate/integrations/connectors', nav)
            self.assertNotIn('reference/integrations/rule-engine', nav)
            self.assertIn('guides/user-guide', nav)
            self.assertIn('release-notes/all-changes-ee', nav)

    def test_all_batch4_internal_targets_survive_navigation_pruning(self):
        root = REPO / 'en_US'
        published = {str((root / (path + '.md')).resolve())
                     for path, title in entries(self.generated['ee']['en'])}
        for name in BATCH4:
            path = root / name
            text = path.read_text()
            def check(url, **kwargs):
                parts = urlsplit(url)
                if not parts.scheme and not parts.netloc:
                    target = (path.parent / unquote(parts.path)).resolve() if parts.path else path.resolve()
                    if target.suffix == '.md':
                        self.assertIn(str(target), published, (name, url))
                elif parts.netloc == 'docs.emqx.com':
                    self.assertNotIn('/en/emqx/latest/', url, (name, url))
                return url
            _rewrite_links(text, text, check)

    def test_shared_lab_setup_and_cleanup_are_reachable(self):
        http = self.guide('develop/data-integration/data-bridge-webhook.md')
        self.assertIn('docker stop emqx-quickstart', http)
        self.assertIn('docker start emqx-quickstart', http)
        self.assertIn('127.0.0.1:1883:1883', http)
        self.assertIn('127.0.0.1:18083:18083', http)
        self.assertIn('EMQX_SECURITY_PROFILE=legacy', http)
        self.assertIn('do not need to start the HTTP receiver', self.guide('develop/data-integration/data-bridge-pgsql.md'))
        for name in ('postgresql', 'mysql', 'redis', 'kafka', 'mqtt'):
            page = self.guide(restored_path('develop/integrations/' + name + '/send.md'))
            self.assertIn('data-bridge-webhook.md#before-you-begin', page)
            self.assertIn('data-bridge-webhook.md#clean-up', page)
        self.assertIn('does not inherit authentication or authorization settings',
                      self.guide('develop/data-integration/data-bridge-mysql.md'))

    def test_destination_checks_and_direction_boundaries(self):
        for name, markers in {
            'http/send': ('http-001', 'http-002', 'docker logs docs-di-http'),
            'postgresql/send': ('pg-001', 'pg-002', 'SELECT event_id'),
            'mysql/send': ('mysql-001', 'mysql-002', 'JSON_EXTRACT'),
            'redis/send': ('redis-001', 'redis-002', 'HGETALL', 'not a message history'),
            'kafka/send': ('kafka-001', 'kafka-002', 'kafka-console-consumer.sh'),
            'kafka/receive': ('kafka-in-001', 'kafka-in-002', '$sources/kafka_consumer:kafka-in', 'Stable'),
            'mqtt/send': ('mqtt-out-001', 'mqtt-out-002', '-p 1884', 'pub/t/1'),
            'mqtt/receive': ('mqtt-in-001', 'mqtt-in-002', '$sources/mqtt:mqtt-in', 'sub/f/1'),
        }.items():
            text = self.guide(restored_path('develop/integrations/' + name + '.md'))
            for marker in markers:
                self.assertIn(marker, text, name)
            self.assertIn('**Save** on the main rule page', text, name)

    def test_complete_catalog_and_processing_dependencies(self):
        text = self.guide('develop/data-integration/data-bridges.md')
        for old in ('schema-validation', 'message-transformation'):
            self.assertIn(old + '.md', text)
        for name in ('mongodb', 'influxdb', 'clickhouse', 'rabbitmq', 'redshift', 'quasardb'):
            self.assertIn('](' + restored_path('develop/integrations/' + name + '/send.md').rsplit('/', 1)[-1] + ')', text)
        self.assertIn('develop/data-integration/rule-sql-syntax.md', (REPO / 'en_US/index.md').read_text())
        self.assertIn('develop/data-integration/data-bridges.md', (REPO / 'en_US/index.md').read_text())

    def test_complete_connector_sidebar_is_owned_by_develop(self):
        tree = yaml.safe_load((REPO / 'dir.yaml').read_text())
        groups = {x.get('title_en'): x for x in tree['/develop/']
                  if isinstance(x, dict) and x.get('lang', 'en') == 'en'}
        rules = groups['Rules and Transformations']
        connectors = groups['Connectors']
        self.assertEqual(len(connectors['children']), 49)
        for lang, title, count in (('en', 'Connectors', 59), ('cn', '连接器', 58), ('ja', 'コネクター', 59)):
            sidebar = generated_navigation()['ee'][lang]['/develop/']
            connector_group, = [item for item in sidebar if item['title'] == title]
            self.assertEqual(len(list(entries(connector_group))), count)
        self.assertTrue(all(path.startswith('develop/data-integration/') for path, _ in entries(connectors)))
        self.assertEqual(len([x for x in connectors['children'] if 'children' in x]), 5)
        for group in connectors['children']:
            if 'children' in group:
                self.assertEqual([x['title_en'] for x in group['children']],
                                 ['Send from EMQX', 'Receive into EMQX', 'Reference'])
        self.assertIn('Manage Connectors', [x['title_en'] for x in rules['children']])
        self.assertIn('Rule SQL Reference', [x['title_en'] for x in rules['children']])
        self.assertNotIn('/operate/', tree)
        self.assertNotIn('/reference/', tree)

    def test_nested_connector_reference_links_use_restored_paths(self):
        for locale, anchor in (
            ('en_US', 'authentication-method'),
            ('ja_JP', '認証方式'),
        ):
            text = (REPO / locale / 'develop/data-integration/confluent-sink.md').read_text()
            self.assertIn(f'](data-bridge-kafka-reference.md#{anchor})', text)
            self.assertNotIn('../kafka/reference.md', text)
        text = (REPO / 'zh_CN/develop/data-integration/bigquery.md').read_text()
        for link in ('connector.md#配置出站-tls', 'connector.md#排查连接测试失败',
                     'rule-get-started.md#添加动作前测试-sql'):
            self.assertIn('](' + link + ')', text)
        for locale in ('en_US', 'zh_CN', 'ja_JP'):
            text = (REPO / locale / 'develop/data-integration/snowflake.md').read_text()
            self.assertIn('](../../guides/configuration/secret-from-file.md)', text)
            self.assertNotIn('../../../guides/configuration/secret-from-file.md', text)

    def test_unaccepted_runtime_evidence_is_not_promoted(self):
        for name in ('redshift', 'quasardb'):
            self.assertEqual(BASELINE['pages'][restored_path('develop/integrations/' + name + '/send.md')]['delivery_state'], 'draft')

    def test_rules_navigation_follows_the_confirmed_reader_journey(self):
        tree = yaml.safe_load((REPO / 'dir.yaml').read_text())
        rules = next(x for x in tree['/develop/']
                     if isinstance(x, dict) and x.get('title_en') == 'Rules and Transformations')
        self.assertEqual([x['title_en'] for x in rules['children']], [
            'Choose an Integration', 'How Rules Work', 'Create a Rule', 'Create a Flow Visually',
            'Manage Connectors', 'Manage and Troubleshoot Rules', 'Delivery and Failures',
            'Validate and Transform Data', 'Rule SQL Reference',
        ])
        for config in self.generated.values():
            develop = config['en']['/develop/']
            group = next(node for node in develop if node['title'] == 'Rules and Transformations')
            flow = next(node for node in group['children'] if node['title'] == 'Create a Flow Visually')
            self.assertNotIn('children', flow)
            ai = next(node for node in develop if node['title'] == 'AI Integrations')
            self.assertEqual(ai['path'], 'develop/emqx-ai/overview')
            llm = ai['children'][0]
            legacy = 'develop/flow-designer/'
            self.assertEqual(llm['path'], legacy + 'llm-based-data-processing')
            self.assertEqual([node['path'] for node in llm['children']], [
                legacy + name + '-node-quick-start' for name in ('openai', 'anthropic', 'gemini')
            ] + [legacy + 'llm-processing-reference'])
            routes = [path for path, _ in entries(develop)]
            for path, _ in entries([llm]):
                self.assertEqual(routes.count(path), 1, path)

    def test_rule_task_and_management_keep_their_distinct_responsibilities(self):
        task = self.guide('develop/data-integration/rule-get-started.md')
        management = self.guide('develop/data-integration/manage-rules.md')
        mechanism = self.guide('develop/data-integration/rules.md')
        self.assertIn('manage-rules.md#trace-a-rule-execution', task)
        self.assertIn('manage-rules.md#inspect-console-output', task)
        self.assertIn('resets the rule\'s statistics', management)
        self.assertNotIn('resets the rule\'s statistics', task)
        self.assertIn('## Manage Associated Sinks and Sources', management)
        self.assertNotIn('**Actions (Sink)** and **Sources** tabs', task)
        self.assertIn('execution context (`Envs`)', management)
        self.assertIn('Input Simulated Data', management)
        self.assertIn('**Stop Test**', management)
        self.assertIn('**Rule ID**', task)
        self.assertIn('rule-003', task)
        self.assertGreater(task.index('## Clean Up'), task.index('## Other Action Settings'))
        self.assertIn('rules.md#namespace-behavior', task)
        for setting in ('rule_engine.limit_selects_in_namespace', 'mqtt.namespace_as_mountpoint'):
            self.assertIn(setting, mechanism)

    def test_rule_task_retains_anchors_and_relocated_code_examples(self):
        from collections import Counter
        task = self.guide('develop/data-integration/rule-get-started.md')
        self.assertTrue({
            '1-select-and-filter-fields', 'add-republish-action', '2-add-a-republish-action',
            'test-the-rule', 'verify-the-result',
            '3-verify-the-result', 'inspect-the-whole-rule', 'mqtt-50-properties',
            'namespace-behavior', 'find-and-maintain-rules', 'generate-sql-from-a-description',
        }.issubset(anchor_ids(task)))
        original, migrated = Counter(), Counter()
        for name in ('rules/create.md', 'manage-rules.md'):
            key = restored_path('develop/integrations/' + name)
            original.update(BASELINE['pages'][key]['rebuild_code_blocks'])
            guide = self.guide(key)
            if name == 'rules/create.md':
                # The added input field makes SQL projection observable.
                guide = guide.replace(',"unit":"C"', '')
            migrated.update(code_hashes(guide))
        self.assertFalse(original - migrated, 'A reviewed example was lost during relocation')

    def test_data_quality_navigation_uses_the_migrated_pages(self):
        tree = yaml.safe_load((REPO / 'dir.yaml').read_text())
        rules = next(x for x in tree['/develop/']
                     if isinstance(x, dict) and x.get('title_en') == 'Rules and Transformations')
        quality = next(x for x in rules['children']
                       if x.get('title_en') == 'Validate and Transform Data')
        self.assertEqual(quality['path'], 'develop/data-integration/smart-data-hub')
        self.assertNotIn('Data Quality Overview',
                         [child['title_en'] for child in quality['children']])
        paths = {path for path, _ in entries(quality)}
        expected = {restored_path('develop/integrations/data-quality/' + name)
                    for name in ('index', 'validate', 'transform', 'schema-registry',
                                 'avro', 'protobuf', 'json-schema', 'external-http-schema', 'sparkplug')}
        expected.add('develop/data-integration/rule-sql-jq')
        self.assertEqual(paths, expected)

    def test_sparkplug_preserves_the_current_release_restrictions(self):
        text = self.guide('develop/data-integration/sparkplug.md')
        for statement in (
            'Starting with EMQX 6.3.0',
            'only for messages published directly by MQTT clients',
            'Messages ingested through an MQTT bridge or another internal path do not create or use alias mappings',
            'When a client disconnects, its associated alias mappings are removed',
            'must reconnect and publish NBIRTH / DBIRTH again',
        ):
            self.assertIn(statement, text)

    def test_schema_and_pipeline_boundaries_are_preserved(self):
        registry = self.guide('develop/data-integration/schema-registry.md')
        self.assertIn('it is not an encoding format', registry)
        self.assertIn('omitting it uses draft-06', registry)
        protobuf = self.guide('develop/data-integration/schema-registry-example-protobuf.md')
        self.assertIn('entry file must be at the root of the bundle', protobuf)
        schema = self.guide('develop/data-integration/schema-registry-example-json.md')
        self.assertIn('it does not reject the original MQTT message', schema)
        for keyword in ('$recursiveRef', '$dynamicRef', 'remote schema references'):
            self.assertIn(keyword, schema)
        for name in ('validate', 'transform'):
            text = self.guide(restored_path('develop/integrations/data-quality/' + name + '.md'))
            self.assertIn('QoS 2 uses PUBREC', text)
        transformation = self.guide('develop/data-integration/message-transformation.md')
        self.assertIn('../../guides/configuration/configuration.md', transformation)
        self.assertIn('../../guides/api.md#access-api-specification-endpoints', transformation)
        self.assertNotIn('/admin/api-docs.html', transformation)
        index = self.guide('develop/data-integration/smart-data-hub.md')
        self.assertIn('Validation checks the incoming payload before any transformations run', index)
        for feature in ('schema_validation', 'message_transformation', 'data_integration'):
            self.assertIn(feature, index)

    def test_data_quality_python_examples_parse(self):
        import ast
        for name in ('avro', 'protobuf', 'external-http-schema', 'sparkplug'):
            text = self.guide(restored_path('develop/integrations/data-quality/' + name + '.md'))
            for block in re.findall(r'^```python\n(.*?)^```', text, re.M | re.S):
                with self.subTest(page=name):
                    ast.parse(block)

    def test_explicit_compatibility_anchors_are_recognized_not_code_examples(self):
        text = '<a id="retained-anchor"></a>\n\n## A Heading\n\n```html\n<a id="not-rendered"></a>\n```\n'
        self.assertIn('retained-anchor', anchor_ids(text))
        self.assertIn('a-heading', anchor_ids(text))
        self.assertNotIn('not-rendered', anchor_ids(text))

    def test_ci_covers_new_topics_and_existing_dependencies(self):
        config = yaml.load((REPO / '.github/workflows/docs-regression.yaml').read_text(), Loader=yaml.BaseLoader)
        paths = config['on']['pull_request']['paths']
        for name in ('en_US/develop/flow-designer/**',
                     'en_US/develop/data-integration/**', 'en_US/guides/dashboard/**'):
            self.assertIn(name, paths)


class IntegrationMigrationCompatibilityTests(unittest.TestCase):
    def test_legacy_sources_are_unchanged(self):
        for name, expected in BASELINE['legacy'].items():
            self.assertEqual(hashlib.sha256((REPO / name).read_bytes()).hexdigest(), expected, name)

    def test_navigation_is_unchanged_outside_chinese_migration_groups(self):
        def child_paths(group):
            result = []
            for child in group.get('children', []):
                if child.get('path'):
                    result.append(child['path'])
                result.extend(child_paths(child))
            return result

        chinese_groups = {
            '/': {'快速开始': [],
                  'MQTT 基础教程': ['get-started/' + name for name in
                                      ('connect-client', 'publish-subscribe', 'topics-and-wildcards', 'qos')],
                  '保护客户端访问': ['get-started/password-authentication', 'get-started/topic-permissions',
                              'get-started/connect-over-tls']},
            '/develop/': {'客户端连接': ['develop/clients/overview', 'develop/clients/test-clients'] + [
                              'develop/tls/' + name for name in (
                                  'index', 'enable', 'client-examples', 'certificates', 'crl', 'ocsp', 'psk',
                              )],
                          'MQTT 消息': ['develop/mqtt/core-concepts', 'develop/mqtt/basics',
                                      'develop/mqtt/message-ordering', 'develop/mqtt/wildcard-subscriptions',
                                      'develop/mqtt/shared-subscriptions', 'develop/mqtt/exclusive-subscriptions',
                                      'develop/mqtt/retained-messages', 'develop/mqtt/will-messages',
                                      'develop/mqtt/delayed-publish', 'develop/mqtt/auto-subscribe',
                                      'develop/mqtt/topic-rewrite', 'develop/mqtt/advanced-messaging',
                                      'develop/mqtt/backend-consumers'],
                          '规则与转换': [restored_path('develop/integrations/' + name) for name in (
                              'index', 'rule-engine', 'rules/create', 'flow-designer/create',
                              'manage-connectors', 'manage-rules', 'delivery', 'data-quality/index',
                              'data-quality/validate', 'data-quality/transform',
                              'data-quality/schema-registry', 'data-quality/json-schema',
                              'data-quality/avro', 'data-quality/protobuf',
                              'data-quality/external-http-schema', 'data-quality/sparkplug', 'rules/jq',
                              'rule-sql/syntax', 'rule-sql/events-and-fields', 'rule-sql/functions',
                          )],
                          '连接器': [restored_path('develop/integrations/' + name) for name in (
                              'alloydb/send', 'timestream-influxdb/send', 'apache-doris/send', 'iotdb/send', 'kafka/send', 'kafka/receive', 'kafka/reference', 'pulsar/send', 'kinesis/send', 'redshift/send',
                              's3/send', 's3-tables/send', 'aveva-pi-system/send', 'azure-blob/send', 'azure-event-grid/send', 'azure-event-grid/receive',
                              'azure-event-grid/reference', 'azure-event-hubs/send', 'bigquery/send', 'bigtable/send', 'cassandra/send',
                              'clickhouse/send', 'cockroachdb/send', 'confluent/send', 'couchbase/send', 'databricks/send', 'datalayers/send', 'disk-log/send', 'dynamodb/send', 'elasticsearch/send',
                              'gcp-pubsub/send', 'gcp-pubsub/receive', 'gcp-pubsub/reference',
                              'greptimedb/send', 'http/send', 'influxdb/send', 'lindorm/send', 'sqlserver/send', 'mongodb/send', 'mqtt/send', 'mqtt/receive', 'mqtt/reference',
                              'mysql/send', 'opentsdb/send', 'oracle/send', 'postgresql/send', 'quasardb/send', 'rabbitmq/send', 'rabbitmq/receive', 'rabbitmq/reference', 'redis/send', 'rocketmq/send', 'snowflake/send', 'syskeeper/send', 'tablestore/send', 'tdengine/send', 'timescaledb/send', 'http/webhook',
                          )]},
        }
        versions = dict(
            line.split('=', 1) for line in (REPO / 'current-version.env').read_text().splitlines() if line
        )
        for edition, config in generated_navigation().items():
            for lang in ('cn', 'ja'):
                value = {'sidebar': {k: v for k, v in config[lang].items() if v}, 'nav': config['nav'][lang]}
                for section in ('/develop/authentication/', '/develop/authorization/'):
                    self.assertEqual(value['sidebar'].pop(section), value['sidebar']['/guides/'])
                locale = 'zh' if lang == 'cn' else lang
                manual_prefix = f'https://docs.emqx.com/{locale}/enterprise/'
                configuration = next(item for item in value['sidebar']['/guides/']
                                     if item.get('path') == 'guides/configuration/configuration')
                manual = next(item for item in configuration['children']
                              if item.get('path', '').startswith(manual_prefix))
                self.assertEqual(manual['path'], f"{manual_prefix}v{versions['EE_VERSION']}/hocon/")
                # Compare the navigation with the version used by the migration snapshot.
                manual['path'] = f'{manual_prefix}v6.3.3/hocon/'
                security_group = next(item for item in value['sidebar']['/guides/']
                                      if item.get('path') == 'guides/security-guide')
                network = next(item for item in security_group['children']
                               if item.get('path') == 'guides/network/overview')
                pq = next(item for item in network['children']
                          if item.get('path') == 'guides/network/post-quantum-cryptography')
                # The release branch added this entry after the migration snapshot.
                network['children'].remove(pq)
                # Client guides added after the migration snapshot are shared across locales.
                added_client_paths = {
                    'develop/connect-emqx/apache-airflow',
                    'develop/connect-emqx/apache-nifi', 'develop/connect-emqx/aveva-pi-system',
                }
                develop = value['sidebar']['/develop/']
                ai = next(item for item in develop if item.get('path') == 'develop/emqx-ai/overview')
                self.assertEqual(ai['title'], {'cn': 'AI 集成', 'ja': 'AI 連携'}[lang])
                llm = ai['children'][0]
                expected_llm = ['llm-based-data-processing', 'openai-node-quick-start',
                                'anthropic-node-quick-start', 'gemini-node-quick-start']
                expected_llm.append('llm-processing-reference')
                paths = ['develop/flow-designer/' + name for name in expected_llm]
                self.assertEqual([path for path, _ in entries([llm])], paths)
                routes = [path for path, _ in entries(develop)]
                for path in paths:
                    self.assertEqual(routes.count(path), 1, path)
                tools_title = {'cn': '客户端工具与应用', 'ja': 'クライアントツールとアプリケーション'}[lang]
                tools_index = next(i for i, item in enumerate(develop)
                                   if item['title'] == tools_title)
                tools = develop[tools_index]
                self.assertTrue(tools['collapsed'])
                self.assertEqual(develop[tools_index - 1].get('path'), 'develop/connect-emqx/introduction')
                self.assertEqual([item['path'] for item in tools['children']], [
                    'develop/connect-emqx/curl', 'develop/connect-emqx/node-red',
                    'develop/connect-emqx/apache-airflow', 'develop/connect-emqx/apache-nifi',
                    'develop/connect-emqx/aveva-pi-system',
                ])
                self.assertFalse({item.get('path') for item in develop} &
                                 {item['path'] for item in tools['children']})
                # Restore the two historical entries only for the snapshot comparison.
                develop[tools_index:tools_index + 1] = [
                    item for item in tools['children'] if item['path'] not in added_client_paths
                ]
                if lang == 'cn':
                    retired_network = [
                        (0, '开启 SSL/TLS 连接', 'guides/network/emqx-mqtt-tls'),
                        (1, '客户端 TLS 接入示例', 'guides/network/mqtt-client-tls'),
                        (3, 'CRL 检查', 'guides/network/crl'),
                        (4, 'OCSP Stapling', 'guides/network/ocsp'),
                    ]
                    for index, title, path in retired_network:
                        self.assertFalse(any(item.get('path') == path for item in network['children']))
                        network['children'].insert(index, {'title': title, 'path': path})
                    authn = next(group for group in security_group['children']
                                 if group.get('path') == 'guides/access-control/authn/authn')
                    index = next(i for i, item in enumerate(authn['children'])
                                 if item.get('path') == 'guides/access-control/authn/user_management')
                    authn['children'].insert(index, {'title': 'PSK 认证', 'path': 'guides/network/psk-authentication'})
                    messaging = next(item for item in value['sidebar']['/']
                                     if item.get('path') == 'get-started/messaging/introduction')
                    messaging['children'].insert(1, {'title': 'MQTT 客户端工具演示',
                                                      'path': 'get-started/messaging/publish-and-subscribe'})
                    security = next(item for item in value['sidebar']['/guides/']
                                    if item.get('path') == 'guides/security-guide')
                    # Keep the historical security tree for comparison with the baseline.
                    for group in security['children']:
                        if group.get('path') in ('guides/access-control/authn/authn',
                                                 'guides/access-control/authz/authz'):
                            group['children'] = [
                                item for item in group['children']
                                if not item.get('path', '').startswith(('develop/authentication/',
                                                                        'develop/authorization/'))
                            ]
                    develop = value['sidebar']['/develop/']
                    self.assertFalse(any(item.get('title') == '数据集成' for item in develop))
                    legacy_integrations = {
                        'title': '数据集成',
                        'path': 'develop/data-integration/data-bridges',
                        'collapsed': True,
                        'children': [
                            {'title': 'AWS Redshift', 'path': 'develop/data-integration/redshift'},
                            {'title': 'QuasarDB', 'path': 'develop/data-integration/quasardb'},
                        ],
                    }
                    advanced = next(item for item in develop if item.get('path') == 'develop/advanced-features')
                    messaging = next(item for item in develop if item.get('path') == 'develop/mqtt/overview')
                    queue = messaging['children'].pop()
                    self.assertEqual(queue['path'], 'develop/message-queue/message-queue-concept')
                    # Restore the historical queue menu for the unrelated navigation baseline.
                    queue['children'] = [
                        {'title': '用户指南', 'path': 'develop/message-queue/message-queue-task'},
                        {'title': '快速开始', 'path': 'develop/message-queue/message-queue-quick-start'},
                    ]
                    advanced['children'].insert(1, queue)
                    develop.insert(develop.index(advanced), legacy_integrations)
                    self.assertFalse(any(item.get('path') == 'develop/data-integration/webhook'
                                         for item in legacy_integrations['children']))
                    self.assertFalse(any(item.get('path') == 'develop/data-integration/connector'
                                         for item in legacy_integrations['children']))
                    legacy_integrations['children'][:0] = [
                        {'title': '连接器', 'path': 'develop/data-integration/connector'},
                        {'title': 'Webhook', 'path': 'develop/data-integration/webhook'},
                    ]
                    for name, title in (('data-bridge-rabbitmq', 'RabbitMQ'), ('tablestore', 'Tablestore'),
                                        ('data-bridge-tdengine', 'TDengine')):
                        path = 'develop/data-integration/' + name
                        self.assertFalse(any(item.get('path') == path for item in legacy_integrations['children']))
                        legacy_integrations['children'].append({'title': title, 'path': path})
                    for name, title, next_name in (
                        ('data-bridge-kafka', 'Apache Kafka', 'redshift'),
                        ('data-bridge-mqtt', 'MQTT', 'quasardb'),
                        ('data-bridge-gcp-pubsub', 'GCP PubSub', 'data-bridge-mqtt'),
                        ('data-bridge-kinesis', 'AWS Kinesis', 'redshift'),
                        ('data-bridge-pulsar', 'Apache Pulsar', 'data-bridge-kinesis'),
                        ('data-bridge-iotdb', 'Apache IoTDB', 'data-bridge-pulsar'),
                        ('elasticsearch', 'Elasticsearch', 'data-bridge-gcp-pubsub'),
                        ('data-bridge-dynamo', 'DynamoDB', 'elasticsearch'),
                        ('databricks', 'Databricks', 'data-bridge-dynamo'),
                        ('data-bridge-datalayers', 'Datalayers', 'databricks'),
                        ('data-bridge-couchbase', 'Couchbase', 'data-bridge-datalayers'),
                        ('confluent-sink', 'Confluent', 'data-bridge-couchbase'),
                        ('cockroachdb', 'CockroachDB', 'confluent-sink'),
                        ('data-bridge-clickhouse', 'ClickHouse', 'cockroachdb'),
                        ('data-bridge-cassa', 'Cassandra', 'data-bridge-clickhouse'),
                        ('bigtable', 'Bigtable', 'data-bridge-cassa'),
                        ('bigquery', 'BigQuery', 'bigtable'),
                        ('data-bridge-azure-event-hub', 'Azure Event Hubs', 'bigquery'),
                        ('azure-event-grid', 'Azure Event Grid', 'data-bridge-azure-event-hub'),
                        ('azure-blob-storage', 'Azure Blob Storage', 'azure-event-grid'),
                        ('timestream-for-influxdb', 'AWS Timestream', 'azure-blob-storage'),
                        ('s3-tables', 'AWS S3 Tables', 'timestream-for-influxdb'),
                        ('s3', 'AWS S3', 's3-tables'),
                        ('disk-log', 'Disk Log', 'data-bridge-dynamo'),
                        ('syskeeper', 'SysKeeper', 'tablestore'),
                        ('apache-doris', 'Apache Doris', 'data-bridge-kafka'),
                        ('alloydb', 'AlloyDB', 'apache-doris'),
                        ('data-bridge-mongodb', 'MongoDB', 'data-bridge-mqtt'),
                        ('data-bridge-sqlserver', 'Microsoft SQL Server', 'data-bridge-mongodb'),
                        ('lindorm', 'Lindorm', 'data-bridge-sqlserver'),
                        ('data-bridge-pgsql', 'PostgreSQL', 'quasardb'),
                        ('data-bridge-oracle', 'Oracle Database', 'data-bridge-pgsql'),
                        ('data-bridge-opents', 'OpenTSDB', 'data-bridge-oracle'),
                        ('data-bridge-mysql', 'MySQL', 'data-bridge-opents'),
                        ('data-bridge-influxdb', 'InfluxDB', 'lindorm'),
                        ('data-bridge-greptimedb', 'GreptimeDB', 'data-bridge-influxdb'),
                        ('data-bridge-webhook', 'HTTP Server', 'data-bridge-influxdb'),
                        ('snowflake', 'Snowflake', 'syskeeper'),
                        ('data-bridge-rocketmq', 'RocketMQ', 'snowflake'),
                        ('data-bridge-redis', 'Redis', 'data-bridge-rocketmq'),
                    ):
                        children = legacy_integrations['children']
                        path = 'develop/data-integration/' + name
                        self.assertFalse(any(item.get('path') == path for item in children))
                        following = next(item for item in children
                                         if item.get('path') == 'develop/data-integration/' + next_name)
                        children.insert(children.index(following), {'title': title, 'path': path})
                    self.assertFalse(any(item.get('path') == 'develop/data-integration/data-bridge-timescale'
                                         for item in legacy_integrations['children']))
                    legacy_integrations['children'].append({
                        'title': 'TimescaleDB', 'path': 'develop/data-integration/data-bridge-timescale',
                    })
                    self.assertFalse(any(item['title'] == '规则引擎' for item in develop))
                    legacy_rules = dict(
                        title='规则引擎',
                        path='develop/data-integration/rules',
                        collapsed=True,
                        children=[
                            {'path': 'develop/data-integration/' + name, 'title': title}
                            for name, title in (
                                ('rule-get-started', '创建规则'),
                                ('rule-sql-syntax', 'SQL 语法与示例'),
                                ('rule-sql-events-and-fields', 'SQL 数据源和字段'),
                                ('rule-sql-builtin-functions', '内置 SQL 函数'),
                                ('rule-sql-jq', 'jq 函数'),
                            )
                        ],
                    )
                    develop.insert(develop.index(legacy_integrations), legacy_rules)
                    self.assertFalse(any(item.get('path') == 'develop/data-integration/smart-data-hub'
                                         for item in develop))
                    retired = {
                        'avro': '编解码举例 - Avro',
                        'protobuf': '编解码举例 - Protobuf',
                        'json': 'Schema Registry 示例 - JSON Schema',
                        'external-http': '编解码举例 - 外部 HTTP',
                    }
                    entries_before_retirement = [
                        {'title': title, 'path': 'develop/data-integration/schema-registry-example-' + name}
                        for name, title in retired.items()
                    ]
                    old_data_integration = 'develop/data-integration/'
                    develop.insert(develop.index(legacy_integrations), {
                        'title': '数据智能中心', 'path': old_data_integration + 'smart-data-hub',
                        'collapsed': True,
                        'children': [
                            {'title': 'Schema Registry', 'path': old_data_integration + 'schema-registry',
                             'collapsed': True, 'children': entries_before_retirement + [
                                 {'title': 'Sparkplug B', 'path': old_data_integration + 'sparkplug'},
                             ]},
                            {'title': 'Schema 验证', 'path': old_data_integration + 'schema-validation'},
                            {'title': '消息转换', 'path': old_data_integration + 'message-transformation'},
                        ],
                    })
                    rules = next(item for item in develop if item['title'] == '规则与转换')
                    flow = next(item for item in rules['children']
                                if item.get('path') == 'develop/flow-designer/introduction')
                    self.assertNotIn('children', flow)
                    self.assertFalse(any(item.get('path') == 'develop/flow-designer/introduction'
                                         for item in develop))
                    # Restore the original nesting before comparing unrelated navigation.
                    advanced = next(item for item in develop if item.get('path') == 'develop/advanced-features')
                    develop.insert(develop.index(advanced), {
                        'title': 'Flow 设计器', 'path': 'develop/flow-designer/introduction',
                        'collapsed': True, 'children': [],
                    })
                    for section, expected in chinese_groups.items():
                        groups = value['sidebar'][section]
                        actual = {item['title']: child_paths(item)
                                  for item in groups if item['title'] in expected}
                        self.assertEqual(actual, expected)
                        value['sidebar'][section] = [
                            item for item in groups if item['title'] not in expected
                        ]
                    home = value['sidebar']['/']
                    self.assertFalse(any(item.get('path') == 'get-started/getting-started' for item in home))
                    # Restore the historical entry for comparison with the pre-migration snapshot.
                    install = next(i for i, item in enumerate(home) if item['title'] == '安装部署')
                    home.insert(install, {'title': '快速开始', 'path': 'get-started/getting-started'})
                else:
                    # Exclude the shared migration entries from the historical Japanese snapshot.
                    shared_titles = {
                        '/develop/': {'Client Connections', 'MQTT Messaging Basics',
                                      'Rules and Transformations', 'Connectors', 'ルールと変換', 'コネクター', 'クライアント接続', 'MQTT メッセージングの基礎'},
                        '/': {'MQTT Essentials', 'Secure Your Clients', 'MQTT 入門', 'クライアントアクセスの保護'},
                    }
                    shared_paths = {'get-started/quick-start'}
                    for section, titles in shared_titles.items():
                        value['sidebar'][section] = [
                            item for item in value['sidebar'][section]
                            if item['title'] not in titles and item.get('path') not in shared_paths
                        ]
                    home = value['sidebar']['/']
                    self.assertFalse(any(item.get('path') == 'get-started/getting-started' for item in home))
                    install = next(i for i, item in enumerate(home)
                                   if item.get('path') == 'get-started/deploy/install')
                    home.insert(install, {'title': 'クイックスタート', 'path': 'get-started/getting-started'})
                    retired_network = [
                        (0, 'SSL/TLS接続の有効化', 'guides/network/emqx-mqtt-tls'),
                        (1, 'クライアントTLS接続コード例', 'guides/network/mqtt-client-tls'),
                        (3, 'CRL チェック', 'guides/network/crl'),
                        (4, 'OCSP Stapling', 'guides/network/ocsp'),
                    ]
                    for index, title, path in retired_network:
                        self.assertFalse(any(item.get('path') == path for item in network['children']))
                        network['children'].insert(index, {'title': title, 'path': path})
                    messaging = next(item for item in home
                                     if item.get('path') == 'get-started/messaging/introduction')
                    self.assertFalse(any(item.get('path') == 'get-started/messaging/publish-and-subscribe'
                                         for item in messaging['children']))
                    messaging['children'].insert(1, {'title': 'MQTTクライアントによるテスト',
                                                      'path': 'get-started/messaging/publish-and-subscribe'})
                    mqtt_guide = next(item for item in home if item.get('path') == 'get-started/mqtt-guide')
                    self.assertFalse(any(item.get('path') == 'get-started/mqtt-basics'
                                         for item in mqtt_guide['children']))
                    mqtt_guide['children'].insert(0, {'title': 'MQTT Basics', 'path': 'get-started/mqtt-basics'})
                    authn = next(group for group in security_group['children']
                                 if group.get('path') == 'guides/access-control/authn/authn')
                    self.assertFalse(any(item.get('path') == 'guides/network/psk-authentication'
                                         for item in authn['children']))
                    index = next(i for i, item in enumerate(authn['children'])
                                 if item.get('path') == 'guides/access-control/authn/user_management')
                    authn['children'].insert(index, {'title': 'PSK認証', 'path': 'guides/network/psk-authentication'})
                    for group in security_group['children']:
                        if group.get('path') in ('guides/access-control/authn/authn',
                                                 'guides/access-control/authz/authz'):
                            group['children'] = [
                                item for item in group['children']
                                if not item.get('path', '').startswith(('develop/authentication/',
                                                                        'develop/authorization/'))
                            ]
                if lang == 'cn':
                    messaging = next(item for item in value['sidebar']['/']
                                     if item.get('path') == 'get-started/messaging/introduction')
                    exclusive = next(item for item in messaging['children']
                                     if item.get('path') == 'get-started/messaging/mqtt-exclusive-subscription')
                    self.assertEqual(exclusive['title'], '排他订阅')
                    exclusive['title'] = '排它订阅'  # Historical spelling in the navigation snapshot.
                # The revised homepage uses localized section labels while retaining its route.
                home = next(item for item in value['sidebar']['/'] if item.get('path') == './')
                current_title, snapshot_title = {
                    'cn': ('产品概览', 'EMQX 概览'),
                    'ja': ('はじめに', 'EMQX 概要'),
                }[lang]
                self.assertEqual(home['title'], current_title)
                self.assertTrue(home['collapsed'])
                home['title'] = snapshot_title
                digest = hashlib.sha256(json.dumps(value, sort_keys=True, ensure_ascii=False).encode()).hexdigest()
                self.assertEqual(digest, BASELINE['locale_navigation'][edition + ':' + lang])


if __name__ == '__main__':
    unittest.main()
