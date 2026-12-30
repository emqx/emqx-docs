---
description: "Create a rule that writes MQTT messages to a MongoDB collection. Publish two messages, then query their event IDs to confirm both arrived with the expected field types."
---

# Send MQTT Data to MongoDB

Create a rule that writes MQTT messages to a MongoDB collection. Publish two messages, then query their event IDs to confirm both arrived with the expected field types.

**Tested environment:** EMQX Enterprise 6.3.1 and MongoDB 7.0.17 on a macOS ARM64 Docker host. The Connector, Sink, and rule were created in Dashboard with Write Mode `safe`. Both messages were queried using the application account, with the expected nested payloads, client ID, topic, numeric QoS, and BSON 64-bit integer timestamps.

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), and EMQX Dashboard access. This tutorial uses EMQX Enterprise 6.3.1 and MongoDB 7.0.17 in a disposable local test environment with public sample credentials. For an existing deployment, use an address reachable **from every EMQX node**, an account with the required collection privileges, and TLS as appropriate.

If the shared Docker network `emqx-integration-network` already exists and the EMQX container `emqx-integration` is running on it, reuse this shared test environment and continue to [Prepare the Destination](#1-prepare-the-destination) below. Otherwise, follow the [shared test environment setup](data-bridge-webhook.md#before-you-begin) in the HTTP tutorial, then return here. You do not need to start the HTTP receiver or create an HTTP integration. The setup starts the shared EMQX broker and preserves the data in any existing Quick Start container.

Use [Dashboard](http://127.0.0.1:18083) for this test environment. The separate EMQX node accepts MQTT clients without credentials and does not inherit authentication or authorization settings from Quick Start. Keep it local; use the [security checklist](../../guides/security-guide.md) before exposing a deployment to other computers.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

Run on your computer. MongoDB is reachable inside `emqx-integration-network`; its port is not published to your host. These environment variables create a bootstrap administrator and enable authentication on the first startup of a fresh container:

```bash
docker run -d --name docs-di-mongodb --network emqx-integration-network --network-alias mongodb -e MONGO_INITDB_ROOT_USERNAME=root -e MONGO_INITDB_ROOT_PASSWORD=emqx-root-local-demo mongo:7.0.17
```

Check readiness:

```bash
docker exec docs-di-mongodb mongosh --quiet -u root -p emqx-root-local-demo --authenticationDatabase admin --eval 'db.adminCommand({ping: 1})'
```

Initialization can take a minute. If the connection fails, wait and repeat the check. Continue when it returns `ok: 1`.

Open the shell as the bootstrap administrator:

```bash
docker exec -it docs-di-mongodb mongosh -u root -p emqx-root-local-demo --authenticationDatabase admin emqx_data
```

Create the collection and an application account that can only insert and read documents in this collection:

```javascript
db.createCollection('emqx_messages')
db.createRole({
  role: 'docs_message_writer',
  privileges: [{
    resource: {db: 'emqx_data', collection: 'emqx_messages'},
    actions: ['insert', 'find']
  }],
  roles: []
})
db.createUser({
  user: 'emqx',
  pwd: 'emqx-local-demo',
  roles: [{role: 'docs_message_writer', db: 'emqx_data'}]
})
```

Enter `exit` to leave the shell. Confirm the application account can query the empty collection:

```bash
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.countDocuments({})'
```

Expect `0` before publishing any messages. This account is created in `emqx_data`, so its **Auth Source** is `emqx_data`. The bootstrap administrator uses `admin` as its authentication database and is not used by the Connector. The passwords shown here are public local-demo values; use your normal secret-handling method for a real deployment.

<a id="2-create-the-connector"></a>

## Create the Connector

1. In Dashboard, open **Integration -> Connectors**. On an empty list, select the **MongoDB** card. If Connectors already exist, select **Create -> MongoDB -> Next**. Enter:

   | Setting | Value |
   | --- | --- |
   | Connector Name | `docs_mongodb` |
   | MongoDB Mode | **Single** |
   | Server Host | `mongodb:27017` |
   | Database Name | `emqx_data` |
   | Write Mode | `safe` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | Auth Source | `emqx_data` |
   | Use Legacy Protocol | **Auto** |
   | Srv Record | Off |
   | Enable TLS | Off for this isolated local test environment |

2. Select **Test Connectivity** and confirm it succeeds, then select **Create**. In the **Created Successfully** dialog, select **Back to Connector List**. Confirm `docs_mongodb` is connected before continuing.

`127.0.0.1` inside the EMQX container refers to that container, not MongoDB. Use the network alias `mongodb` in this test environment. This tutorial explicitly selects acknowledged writes with `safe`; it does not use the default `unsafe` write mode.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Open **Integration -> Rules -> Create**. Set **ID** to `docs_mongodb_send` and replace the SQL with:

   ```sql
   SELECT clientid, topic, qos, timestamp, payload
   FROM "docs/mongodb"
   ```

2. Select **Add Action**. Set **Type of Action** to **MongoDB** and leave **Action** at **Create Action**. Set **Name** to `docs_mongodb_sink` and select `docs_mongodb` in **Connectors**. Set **Collection** to `emqx_messages` and replace **Payload template** with:

   ```text
   {
     "clientid": "${clientid}",
     "topic": "${topic}",
     "qos": ${qos},
     "timestamp": ${timestamp},
     "payload": ${payload}
   }
   ```

   Keep the quotes exactly as shown: client ID and topic are strings, QoS and timestamp are numbers, and the JSON payload becomes a nested document. The template is rendered before JSON parsing; it is not standalone JSON. This example expects a JSON object payload.

3. Select **Create** in the Action form. Confirm `docs_mongodb_sink` appears in **Action Outputs**, then select **Save** on the main rule page. Creating the Sink alone does not save the rule. Keep other settings unchanged for the first test.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run on your computer:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mongodb-pub -t docs/mongodb -m '{"event_id":"mongodb-001","temperature":21.5}'
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.find({"payload.event_id": "mongodb-001"}, {_id: 0}).pretty()'
```

The document must contain client ID `docs-mongodb-pub`, topic `docs/mongodb`, QoS `0`, a recent numeric timestamp in milliseconds, and this nested payload:

```json
{"event_id":"mongodb-001","temperature":21.5}
```

`mongosh` can display the timestamp as `Long('...')`. This denotes a BSON 64-bit integer, not a string or a BSON date.

If the document is not visible immediately, wait a few seconds and repeat the query. Publish another event and query both IDs:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-mongodb-pub -t docs/mongodb -m '{"event_id":"mongodb-002","temperature":22.5}'
docker exec docs-di-mongodb mongosh --quiet -u emqx -p emqx-local-demo --authenticationDatabase emqx_data emqx_data --eval 'db.emqx_messages.find({"payload.event_id": {$in: ["mongodb-001", "mongodb-002"]}}, {_id: 0}).sort({"payload.event_id": 1}).pretty()'
```

Confirm both event IDs and their respective temperatures appear. The payload must be an object with numeric `temperature`, not a quoted JSON string. Use new event IDs when repeating the test so an earlier document cannot be mistaken for a new write. This example does not implement deduplication.

In Dashboard, inspect `docs_mongodb_send` and its Sink statistics if a write fails. A connected Connector or an increased matched count is an intermediate check; the matching documents in MongoDB confirm the result.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | MongoDB readiness, `mongodb:27017`, shared Docker network, credentials, Auth Source `emqx_data`, and TLS settings. |
| Rule does not match | Exact topic `docs/mongodb`, rule enabled state, and the EMQX instance receiving the publication. |
| Rule matches but the write fails | Collection name, application account insert privilege, selected rule fields, and valid JSON after the payload template is rendered. |
| Document query is empty | Query `emqx_data.emqx_messages` on the same MongoDB instance. Match the current event ID and allow for asynchronous delivery. |
| Payload or field types differ | Check quotes in the template and any rule transformations. Use an unquoted `${payload}` for the JSON object in this example. |
| Duplicate documents | Check retries and application retransmission. Use a stable business event ID and a deliberate uniqueness strategy when required. |

## Clean Up

Delete this tutorial's rule, then Sink `docs_mongodb_sink`, then Connector `docs_mongodb` in Dashboard. Check linked resources before removing a Connector used by another integration.

The following commands remove the test database, its users, and its data. Run them only for the container created above:

```bash
docker stop docs-di-mongodb
docker rm -v docs-di-mongodb
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with [InfluxDB](data-bridge-influxdb.md) or another integration. When all integration tutorials are finished, follow the [shared test environment cleanup in the HTTP tutorial](data-bridge-webhook.md#clean-up). Skip HTTP-specific resources you did not create.

## Options and Behavior

The template above stores the MQTT timestamp as a number and the JSON payload as a nested document. To store a BSON date and a JSON string instead, use `mongo_date(timestamp) AS timestamp` and `json_encode(payload) AS payload` in the rule SQL. Keep the corresponding placeholders `${timestamp}` and `${payload}` unquoted in the Sink template so the values retain the types produced by the rule.

Select **MongoDB Mode** according to your deployment. Use `single` for a standalone server, `rs` for a replica set, or `sharded` for a sharded cluster. Enable **SRV Record** if you use DNS SRV for server discovery. **Use Legacy Protocol** defaults to `auto`, which selects a wire protocol based on the server version. Set **Auth Source** to the database where the user credentials are defined.

Under **Advanced Settings**, configure Connect Timeout for establishing connections, Socket Timeout for socket operations, and Wait Queue Timeout for acquiring a pooled connection. **Max Overflow Workers** controls how many extra workers can be created when the pool is busy. Heartbeat Period and Minimum Heartbeat Period control the cadence of topology checks.

In **Write Mode**, `safe` waits for a database acknowledgement, while `unsafe` returns without waiting for one. Verify the document in MongoDB to confirm delivery. This tutorial uses a standalone server.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). A successful sample write does not establish a delivery guarantee for failures or restarts.

## Next Steps

- [Write time-series data to InfluxDB](data-bridge-influxdb.md), reusing the shared test environment.
- [Store analytical data in ClickHouse](data-bridge-clickhouse.md).
- [Transform or filter rule output](rule-get-started.md).
- [Choose another integration](data-bridges.md).
