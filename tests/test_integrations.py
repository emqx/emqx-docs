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
        self.assertEqual(set(PAGES[24:]), set(BATCH4))
        self.assertTrue(all(name.startswith('develop/integrations/') for name in BATCH4))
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
            self.assertEqual(en['develop/integrations/kafka/send'], 'Send from EMQX')
            self.assertEqual(en['develop/integrations/rule-sql/functions'], 'SQL Functions')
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
        http = self.guide('develop/integrations/http/send.md')
        self.assertIn('docker stop emqx-quickstart', http)
        self.assertIn('docker start emqx-quickstart', http)
        self.assertIn('127.0.0.1:1883:1883', http)
        self.assertIn('127.0.0.1:18083:18083', http)
        self.assertIn('EMQX_SECURITY_PROFILE=legacy', http)
        self.assertIn('do not need to start the HTTP receiver', self.guide('develop/integrations/postgresql/send.md'))
        for name in ('postgresql', 'mysql', 'redis', 'kafka', 'mqtt'):
            page = self.guide('develop/integrations/' + name + '/send.md')
            self.assertIn('../http/send.md#before-you-begin', page)
            self.assertIn('../http/send.md#clean-up', page)
        self.assertIn('does not inherit authentication or authorization settings',
                      self.guide('develop/integrations/mysql/send.md'))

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
            text = self.guide('develop/integrations/' + name + '.md')
            for marker in markers:
                self.assertIn(marker, text, name)
            self.assertIn('**Save** on the main rule page', text, name)

    def test_complete_catalog_and_processing_dependencies(self):
        text = self.guide('develop/integrations/index.md')
        for old in ('schema-validation', 'message-transformation'):
            self.assertIn('data-quality/' + {'schema-validation': 'validate', 'message-transformation': 'transform'}[old] + '.md', text)
        for name in ('mongodb', 'influxdb', 'clickhouse', 'rabbitmq', 'redshift', 'quasardb'):
            self.assertIn('](' + name + '/send.md)', text)
        self.assertIn('develop/integrations/rule-sql/syntax.md', (REPO / 'en_US/index.md').read_text())
        self.assertIn('develop/integrations/index.md', (REPO / 'en_US/index.md').read_text())

    def test_complete_connector_sidebar_is_owned_by_develop(self):
        tree = yaml.safe_load((REPO / 'dir.yaml').read_text())
        groups = {x.get('title_en'): x for x in tree['/develop/'] if isinstance(x, dict)}
        rules = groups['Rules and Transformations']
        connectors = groups['Connectors']
        self.assertEqual(len(connectors['children']), 48)
        self.assertEqual(len(list(entries(connectors))), 58)
        self.assertTrue(all(path.startswith('develop/integrations/') for path, _ in entries(connectors)))
        self.assertEqual(len([x for x in connectors['children'] if 'children' in x]), 5)
        for group in connectors['children']:
            if 'children' in group:
                self.assertEqual([x['title_en'] for x in group['children']],
                                 ['Send from EMQX', 'Receive into EMQX', 'Reference'])
        self.assertIn('Manage Connectors', [x['title_en'] for x in rules['children']])
        self.assertIn('Rule SQL Reference', [x['title_en'] for x in rules['children']])
        self.assertNotIn('/operate/', tree)
        self.assertNotIn('/reference/', tree)

    def test_unaccepted_runtime_evidence_is_not_promoted(self):
        for name in ('redshift', 'quasardb'):
            self.assertEqual(BASELINE['pages']['develop/integrations/' + name + '/send.md']['delivery_state'], 'draft')

    def test_rules_navigation_follows_the_confirmed_reader_journey(self):
        tree = yaml.safe_load((REPO / 'dir.yaml').read_text())
        rules = next(x for x in tree['/develop/']
                     if isinstance(x, dict) and x.get('title_en') == 'Rules and Transformations')
        self.assertEqual([x['title_en'] for x in rules['children']], [
            'Choose an Integration', 'How Rules Work', 'Create a Rule',
            'Create a Flow Visually', 'Validate and Transform Data', 'Manage Connectors',
            'Manage and Troubleshoot Rules', 'Delivery and Failures', 'Rule SQL Reference',
        ])
        for config in self.generated.values():
            develop = config['en']['/develop/']
            group = next(node for node in develop if node['title'] == 'Rules and Transformations')
            flow = next(node for node in group['children'] if node['title'] == 'Create a Flow Visually')
            llm, = flow['children']
            legacy = 'develop/flow-designer/'
            self.assertEqual(llm['path'], legacy + 'llm-based-data-processing')
            self.assertEqual([node['path'] for node in llm['children']], [
                legacy + name + '-node-quick-start' for name in ('openai', 'anthropic', 'gemini')
            ])
            routes = [path for path, _ in entries(develop)]
            for path, _ in entries([llm]):
                self.assertEqual(routes.count(path), 1, path)

    def test_rule_task_and_management_keep_their_distinct_responsibilities(self):
        task = self.guide('develop/integrations/rules/create.md')
        management = self.guide('develop/integrations/manage-rules.md')
        mechanism = self.guide('develop/integrations/rule-engine.md')
        self.assertIn('../manage-rules.md#trace-a-rule-execution', task)
        self.assertIn('../manage-rules.md#inspect-console-output', task)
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
        self.assertIn('../rule-engine.md#namespace-behavior', task)
        for setting in ('rule_engine.limit_selects_in_namespace', 'mqtt.namespace_as_mountpoint'):
            self.assertIn(setting, mechanism)

    def test_rule_task_retains_anchors_and_relocated_code_examples(self):
        from collections import Counter
        task = self.guide('develop/integrations/rules/create.md')
        self.assertTrue({
            '1-select-and-filter-fields', 'add-republish-action', '2-add-a-republish-action',
            'test-rules', 'test-rule', 'test-the-rule', 'verify-the-result',
            '3-verify-the-result', 'inspect-the-whole-rule', 'mqtt-50-properties',
            'namespace-behavior', 'find-and-maintain-rules', 'generate-sql-from-a-description',
        }.issubset(anchor_ids(task)))
        original, migrated = Counter(), Counter()
        for name in ('rules/create.md', 'manage-rules.md'):
            key = 'develop/integrations/' + name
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
        self.assertEqual(quality['path'], 'develop/integrations/data-quality/index')
        self.assertNotIn('Data Quality Overview',
                         [child['title_en'] for child in quality['children']])
        paths = {path for path, _ in entries(quality)}
        expected = {'develop/integrations/data-quality/' + name
                    for name in ('index', 'validate', 'transform', 'schema-registry',
                                 'avro', 'protobuf', 'json-schema', 'external-http-schema', 'sparkplug')}
        expected.add('develop/integrations/rules/jq')
        self.assertEqual(paths, expected)

    def test_sparkplug_preserves_the_current_release_restrictions(self):
        text = self.guide('develop/integrations/data-quality/sparkplug.md')
        for statement in (
            'Starting with EMQX 6.3.0',
            'only for messages published directly by MQTT clients',
            'Messages ingested through an MQTT bridge or another internal path do not create or use alias mappings',
            'When a client disconnects, its associated alias mappings are removed',
            'must reconnect and publish NBIRTH / DBIRTH again',
        ):
            self.assertIn(statement, text)

    def test_schema_and_pipeline_boundaries_are_preserved(self):
        registry = self.guide('develop/integrations/data-quality/schema-registry.md')
        self.assertIn('it is not an encoding format', registry)
        self.assertIn('omitting it uses draft-06', registry)
        protobuf = self.guide('develop/integrations/data-quality/protobuf.md')
        self.assertIn('entry file must be at the root of the bundle', protobuf)
        schema = self.guide('develop/integrations/data-quality/json-schema.md')
        self.assertIn('it does not reject the original MQTT message', schema)
        for keyword in ('$recursiveRef', '$dynamicRef', 'remote schema references'):
            self.assertIn(keyword, schema)
        for name in ('validate', 'transform'):
            text = self.guide('develop/integrations/data-quality/' + name + '.md')
            self.assertIn('QoS 2 uses PUBREC', text)
        transformation = self.guide('develop/integrations/data-quality/transform.md')
        self.assertIn('../../../guides/configuration/configuration.md', transformation)
        self.assertIn('../../../guides/api.md#access-api-specification-endpoints', transformation)
        self.assertNotIn('/admin/api-docs.html', transformation)
        index = self.guide('develop/integrations/data-quality/index.md')
        self.assertIn('Validation checks the incoming payload before any transformations run', index)
        for feature in ('schema_validation', 'message_transformation', 'data_integration'):
            self.assertIn(feature, index)

    def test_data_quality_python_examples_parse(self):
        import ast
        for name in ('avro', 'protobuf', 'external-http-schema', 'sparkplug'):
            text = self.guide('develop/integrations/data-quality/' + name + '.md')
            for block in re.findall(r'^```python\n(.*?)^```', text, re.M | re.S):
                with self.subTest(page=name):
                    ast.parse(block)

    def test_explicit_compatibility_anchors_are_recognized_not_code_examples(self):
        text = '<a id="retained-anchor"></a>\n\n## A Heading\n\n```html\n<a id="not-rendered"></a>\n```\n'
        self.assertIn('retained-anchor', anchor_ids(text))
        self.assertIn('a-heading', anchor_ids(text))
        self.assertNotIn('not-rendered', anchor_ids(text))

    def test_ci_covers_new_topics_and_existing_dependencies(self):
        config = yaml.load((REPO / '.github/workflows/migration-pilot.yaml').read_text(), Loader=yaml.BaseLoader)
        paths = config['on']['pull_request']['paths']
        for name in ('en_US/develop/integrations/**', 'en_US/develop/flow-designer/**',
                     'en_US/develop/data-integration/**', 'en_US/guides/dashboard/**'):
            self.assertIn(name, paths)


class IntegrationMigrationCompatibilityTests(unittest.TestCase):
    def test_legacy_sources_are_unchanged(self):
        for name, expected in BASELINE['legacy'].items():
            self.assertEqual(hashlib.sha256((REPO / name).read_bytes()).hexdigest(), expected, name)

    def test_chinese_and_japanese_navigation_is_unchanged(self):
        for edition, config in generated_navigation().items():
            for lang in ('cn', 'ja'):
                value = {'sidebar': {k: v for k, v in config[lang].items() if v}, 'nav': config['nav'][lang]}
                digest = hashlib.sha256(json.dumps(value, sort_keys=True, ensure_ascii=False).encode()).hexdigest()
                self.assertEqual(digest, BASELINE['locale_navigation'][edition + ':' + lang])


if __name__ == '__main__':
    unittest.main()
