---
description: "Write MQTT JSON payloads to an Elasticsearch index. Publish two identifiable messages, then search the index and compare their contents to confirm delivery."
---

# Send MQTT Data to Elasticsearch

Write MQTT JSON payloads to an Elasticsearch index. Publish two identifiable messages, then search the index and compare their contents to confirm delivery.

**Tested environment:** EMQX Enterprise 6.3.1, Elasticsearch 8.17.5, and MQTTX CLI 1.13.0 on a macOS ARM64 Docker host. The Connector, Sink, and rule were created in Dashboard. Two documents were read back with the application account, with matching payloads and millisecond timestamps.

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), and EMQX Dashboard access. This tutorial uses EMQX Enterprise 6.3.1 and Elasticsearch 8.17.5 in a disposable local test environment.

If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration. You can also continue from [RabbitMQ](data-bridge-rabbitmq-receive.md) using the same environment.

Elasticsearch has no published host port in this test environment. EMQX reaches it over the shared Docker network. Authentication remains enabled; HTTP without TLS is used only inside this disposable test environment. For another deployment, use an address reachable from every EMQX node, its credentials, and the required TLS settings.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Run on your computer:

```bash
docker run -d --name docs-di-elasticsearch --network emqx-integration-network --network-alias elasticsearch -m 2g -e discovery.type=single-node -e xpack.security.enabled=true -e xpack.security.http.ssl.enabled=false -e ELASTIC_PASSWORD=emqx-root-local-demo -e 'ES_JAVA_OPTS=-Xms512m -Xmx512m' docker.elastic.co/elasticsearch/elasticsearch:8.17.5
docker exec docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo http://127.0.0.1:9200/
```

Repeat the second command until it returns JSON containing `version.number`. The public passwords below are examples for this test environment. Use the administrator only to prepare the index and application account.

Create `device_data` with explicit mappings. Run this complete block on your computer:

```bash
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X PUT http://127.0.0.1:9200/device_data -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{
  "mappings": {
    "properties": {
      "ts": {"type": "date", "format": "epoch_millis"},
      "clientid": {"type": "keyword"},
      "payload": {
        "properties": {
          "event_id": {"type": "keyword"},
          "temp": {"type": "double"},
          "humidity": {"type": "double"}
        }
      }
    }
  }
}
JSON
```

The response should contain `"acknowledged":true`. The mapping accepts the sample fields without allowing the application account to change the index schema.

Create a role and user for the Connector and verification queries:

```bash
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X PUT http://127.0.0.1:9200/_security/role/docs_di_writer -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"cluster":["monitor"],"indices":[{"names":["device_data"],"privileges":["create_doc","read"]}]}
JSON
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X POST http://127.0.0.1:9200/_security/user/emqx -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"password":"emqx-local-demo","roles":["docs_di_writer"]}
JSON
```

`emqx` can create and read documents only in `device_data`, plus read cluster monitoring information. It cannot modify mappings, delete documents, or manage users. Do not rerun the creation steps against existing resources with these names.

<a id="2-create-the-connector"></a>

## Create the Connector

1. Open **Integration -> Connectors**. On an empty list, select **Elasticsearch**. Otherwise select **Create -> Elasticsearch -> Next**. Configure:

   | Setting | Value |
   | --- | --- |
   | Connector Name | `docs_elasticsearch` |
   | Server | `elasticsearch:9200` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | TLS | Disabled for this local test environment |

   Enter a host and port, without an `http://` prefix. `127.0.0.1` here would refer to the EMQX container, not Elasticsearch.

2. Select **Test Connectivity**, then **Create**. In the success dialog, select **Back to Connector List** and confirm the Connector is connected. The destination query below separately checks credentials, document permissions, and the actual write.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Open **Integration -> Rules -> Create**, set **ID** to `docs_elasticsearch_send`, and replace the SQL with:

   ```sql
   SELECT clientid, timestamp AS ts, payload
   FROM "docs/elasticsearch"
   ```

2. Select **Add Action**, set **Type of Action** to **Elasticsearch**, and leave **Action** at **Create Action**. Name the Sink `docs_elasticsearch_sink`, select `docs_elasticsearch` in **Connectors**, and configure:

   | Setting | Value |
   | --- | --- |
   | Action | **Create** |
   | Index Name | `device_data` |
   | Document ID | Leave empty so Elasticsearch generates an ID |
   | Document Template | The template below |
   | Overwrite Document | Disabled for this create-only task |

   ```text
   {
     "clientid": "${clientid}",
     "ts": ${ts},
     "payload": ${payload}
   }
   ```

   Leave other fields unchanged. Select **Create** in the Action form, confirm the Sink appears in **Action Outputs**, then select **Save** on the main rule page. Creating the Sink alone does not save the rule.

   The unquoted `${payload}` inserts the JSON object; quoting it would change the value to a string. `ts` is the MQTT message timestamp in milliseconds, matching the index's `epoch_millis` mapping.

<a id="4-publish-and-verify"></a>

## Publish and Verify

1. Run on your computer:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-001","temp":21.5,"humidity":41}'
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-002","temp":22.5,"humidity":42}'
   ```

2. Query with the application account:

   ```bash
   docker exec -i docs-di-elasticsearch curl -fsS -u emqx:emqx-local-demo 'http://127.0.0.1:9200/device_data/_search?pretty' -H 'Content-Type: application/json' --data-binary @- <<'JSON'
   {
     "query": {"terms": {"payload.event_id": ["elasticsearch-001", "elasticsearch-002"]}},
     "sort": [{"ts": "asc"}]
   }
   JSON
   ```

   Confirm `hits.total.value` is `2`. The two `_source` objects must contain the matching event IDs and temperatures, `clientid` must be `docs-elasticsearch-pub`, and `ts` must be a recent millisecond timestamp. Search visibility can lag a successful write until the index refreshes; wait a few seconds and repeat the query if necessary.

   Use new event IDs when repeating the test. With generated document IDs, sending the same event again creates another document. Dashboard counters help locate a failure, but the matching destination documents are the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Confirm the shared network, `elasticsearch:9200`, server readiness, and TLS settings. Use a host and port without a URL scheme. |
| Rule does not match | Publish to `docs/elasticsearch` on this broker and confirm the rule is enabled. |
| Write returns `401` or `403` | Check the application username/password and its `create_doc` privilege on `device_data`. If setting a Document ID, disable overwrite to retain create-only behavior. |
| Write returns a mapping error | Compare the JSON fields and numeric types with the explicit mapping. The sample account cannot add fields or alter mappings; update the mapping deliberately with an administrator when extending the example. |
| Rule matches but search is empty | Check Sink errors, index name, sample IDs, and refresh delay. Run the query again after a few seconds. |

After correcting the cause, publish a new event ID and confirm it in the index.

## Clean Up

Disable `docs_elasticsearch_send`, inspect any pending writes, then delete the rule and `docs_elasticsearch_sink`. Remove `docs_elasticsearch` only if no other Action uses it.

If you created the disposable Elasticsearch container above and no longer need its data, run:

```bash
docker rm -f -v docs-di-elasticsearch
```

This deletes the test index, user, and role with the container. For a shared Elasticsearch deployment, ask its administrator to remove only the test records and resources instead. Keep `emqx-integration` and `emqx-integration-network` for the next tutorial; use [the shared test environment cleanup in the HTTP tutorial](data-bridge-webhook.md#clean-up) when finished with the entire shared test environment.

## Options and Behavior

**Create** inserts documents; **Update** and **Delete** require a Document ID and different account privileges. For Create with an explicit ID, the overwrite setting determines whether an existing document can be replaced. Disable overwrite for a create-only account; a repeated ID then causes a conflict. If **Upsert** is enabled, Update creates the document when the target ID does not exist.

**Index Name** accepts an index or index alias. **Index Name**, **Document ID**, and **Document Template** support placeholders. The document template must render to a JSON object. If you set custom **Routing**, use the same routing value when updating or deleting that document.

In EMQX 6.3.3, **Max Retries** defaults to `2` and controls retries for failed HTTP requests within a single action query. The action buffer can independently retry recoverable errors. See [Delivery and failure handling](delivery.md) for acknowledgement boundaries, retry behavior, buffering, and fallback Actions.
