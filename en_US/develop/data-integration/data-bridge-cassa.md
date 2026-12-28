---
description: "Write MQTT messages to a Cassandra table and read back the stored payload."
---

# Send MQTT Data to Cassandra

Write MQTT messages to a Cassandra table and read back the stored payload.

Create a Connector and rule, publish a sample message, then confirm it in the destination.

## Before You Begin

- The Cassandra connector supports Cassandra 3.x. Cassandra 4.x is unsupported.
- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Network access from **every EMQX node** to the destination, including its port, authentication, and TLS requirements. `127.0.0.1` refers to the current process/container; it reaches a different container only when they share that network namespace.
- An MQTT client such as MQTTX CLI and permission to publish to the topic used below. The CLI example uses a plaintext local listener on port `1883`; adapt the host, port, authentication, and TLS options for your broker.
- A dedicated test destination or permission to add test data to an existing one. Create database objects with an administrator, then use an application account for the Connector.

<a id="1-prepare-the-destination"></a>

## Prepare the Destination

If you already have a Cassandra 3.x instance, connect to it directly. For EMQX running on the same host, you can start a disposable Cassandra instance in Docker with its port bound to localhost.

```bash
docker run -d --name cassa --rm -p 127.0.0.1:9042:9042 cassandra:3.11.14
docker exec -it cassa cqlsh
```

If Cassandra is still starting, wait and retry `cqlsh`. If EMQX runs in a separate container, use a shared container network and a Cassandra address reachable from EMQX.

Use a running Cassandra service and open `cqlsh` against it. Create the following test keyspace and table. The single-replica `SimpleStrategy` keyspace is for this example; select a topology-aware replication policy for production.

```sql
CREATE KEYSPACE mqtt WITH REPLICATION = {'class': 'SimpleStrategy', 'replication_factor': 1};
CREATE TABLE mqtt.mqtt_msg (
  msgid text, topic text, qos int, payload text, arrived timestamp,
  PRIMARY KEY (msgid, topic)
);
```

<a id="2-create-the-connector"></a>

## Create the Connector

1. In EMQX Dashboard, go to **Integration -> Connectors -> Create**.
2. Select **Cassandra** and name the Connector `docs_cassandra`.
3. Configure the connection settings.

   | Field | Value for this task |
   | --- | --- |
   | Servers | Cassandra node addresses; local example `127.0.0.1:9042` |
   | Keyspace | `mqtt` |
   | Authentication / TLS | Match your Cassandra deployment. See [Configure Outbound TLS](connector.md#configure-outbound-tls). |

4. Click **Test Connectivity**. If the test fails, follow [Troubleshoot a failed connection test](connector.md#troubleshoot-a-failed-connection-test), then retry.
5. After the test passes, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Go to **Integration -> Rules -> Create** and use `docs_cassandra_send` as the rule ID.
2. Enter this rule SQL:

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. Click **Add Action**, choose **Cassandra**, and create a new Action (Sink). Name it `docs_cassandra_sink` and select the Connector created above.
4. Set **CQL template** to the INSERT below. The keyspace is selected on the connector.

   ```sql
   insert into mqtt_msg(msgid, topic, qos, payload, arrived) values (${id}, ${topic}, ${qos}, ${payload}, ${timestamp})
   ```

5. Create the Sink, then save the rule. The Sink must appear in the rule’s Action Outputs. Keep optional fallback and tuning settings unchanged until the basic write succeeds.

<a id="4-publish-and-verify"></a>

## Publish and Verify

Run this from your MQTT client machine. Set `MQTT_HOST` to your broker’s reachable address; add your listener’s authentication/TLS options when required.

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-cassandra-001 -t t/1 -m '{"sample_id":"docs-cassandra-001","msg":"hello Cassandra"}'
```

In `cqlsh`, run:

```sql
SELECT * FROM mqtt.mqtt_msg;
```

Find `docs-cassandra-001` in `payload`. The key is the EMQX message ID and topic; inspect the new row instead of expecting a fixed row count.

Use a different sample marker or test value when repeating the test so an old result cannot be mistaken for a new write. In EMQX, the rule and Sink statistics help locate a failure, but the destination result is the completion check.

## If the Data Is Missing

| Symptom | What to check |
| --- | --- |
| Connector is disconnected | Test reachability from the EMQX node, then check endpoint, credentials, TLS certificates, and required driver/client libraries. |
| Rule does not match | Confirm the publish reached this broker, the rule is enabled, and its topic filter and namespace include this client. |
| Rule matches but the write fails | Inspect the Sink error; compare selected SQL fields with template variables, destination object names, field types, and account permissions. |
| Write succeeds but query is empty | Confirm the database/table/bucket/index, query time range, read permissions, and sample marker. For indexed systems, allow the relevant index/refresh to catch up. |

## Clean Up

Stop the test publisher. Disable the test rule when it is no longer needed. Check pending requests and delivery results before removing its Sink; remove the Connector only if no other Action or Source uses it. Delete destination records or objects only when they were created for this test and are no longer needed. Removing a rule does not delete previously written destination data.

## Options and Behavior

Choose a [synchronous or asynchronous query mode](delivery.md#synchronous-and-asynchronous-requests) for your workload. Use [fallback actions](delivery.md#fallback-actions) to handle a failed write.

For acknowledgement boundaries, retries, duplicates, buffers, and fallback behavior, see [Delivery and failure handling](delivery.md). Choose a production configuration from measured requirements rather than treating a successful example as a delivery guarantee.
