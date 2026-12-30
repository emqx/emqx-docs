---
description: "Write MQTT payloads to a Confluent Cloud Kafka topic and consume the record from that topic."
---

# Send MQTT Messages to Confluent

Write MQTT payloads to a Confluent Cloud Kafka topic and consume the record from that topic.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Prepare a Confluent Cloud cluster, topic, bootstrap address, and authorized API key or OAuth identity. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

## Prepare Confluent Cloud

Use an existing cluster and create `testtopic-in`. In **Cluster settings**, copy the bootstrap endpoint. Create a service-account API key with permission to write the topic; create or use a separate identity authorized to consume it for verification. An API key for the Cloud management API is not interchangeable with a Kafka cluster API key.

Install the [Confluent CLI](https://docs.confluent.io/confluent-cli/current/install.html), log in, and select your environment and Kafka cluster. Store the cluster API key interactively:

```bash
confluent login
confluent environment list
confluent environment use '<environment-id>'
confluent kafka cluster list
confluent kafka cluster use '<cluster-id>'
confluent api-key store --resource '<cluster-id>'
confluent api-key use '<api-key>' --resource '<cluster-id>'
confluent kafka topic create testtopic-in
```

Replace angle-bracketed values with your cluster details. The key-store command prompts for its key and secret. Skip topic creation when `testtopic-in` already exists.

## Create a Connector

1. Go to the EMQX Dashboard and click **Integration** -> **Connectors**.

2. Click **Create** in the top right corner of the page, select **Confluent Producer** on the connector selection page, and click **Next**.

3. Enter a name and description, such as `my-confluent`. The name is used to associate the Confluent Sink with the connector and must be unique within the cluster.

4. Configure the parameters required to connect to Confluent Cloud:
   - **Bootstrap Hosts**: Enter the endpoint information from the **Endpoints** section on the Confluent Cloud cluster settings page. Starting in EMQX 6.3.3, the Connector supports IPv6-only broker hostnames and brokers that advertise IPv6 addresses. If you supply an IPv6 literal in `bootstrap_hosts`, enclose it in brackets, for example `[2001:db8::5]:9092`.
   - **IP Family** (`socket_opts.ip_family`): Available starting in EMQX 6.3.3.
     - **Auto** (`auto`, default): For an IP address, use its address family. For a hostname, try IPv4 first and fall back to IPv6 if the IPv4 connection fails.
     - **IPv4** (`ipv4`): Connect over IPv4 only.
     - **IPv6** (`ipv6`): Connect over IPv6 only.

   - **Authentication**: Select the authentication method required by your Confluent Cloud cluster:
     - **Basic auth**: Enter the **Username** and **Password**, which correspond to the API Key and API Secret created in Confluent Cloud.

     - **OAuth**: Configure the OAuth parameters according to your Confluent Cloud OAuth/OIDC settings, including the token endpoint, client ID, and client secret.

       The OAuth configuration is the same as for Kafka connectors; see [Authentication Method](data-bridge-kafka-reference.md#authentication-method) for details on each parameter.

   - **Request Timeout**: Specify how long EMQX waits for a reply from Confluent for a pending request. The default is `30` seconds. When the timeout is exceeded, EMQX considers the connection stale and re-establishes it. If this value is too small, Confluent may accept a produce request but delay its acknowledgment. EMQX may then resend the accepted batch after reconnecting, resulting in duplicate messages and excessive downstream data volume.
   - Keep TLS enabled for Confluent Cloud and verify the server certificate.

5. Click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

Once created, the connector will automatically connect to Confluent Cloud. Next, you need to create a rule based on this connector to forward data to the Confluent cluster configured in the connector.

## Create a Rule with Confluent Sink

1. Enter the EMQX Dashboard and click **Integration** -> **Rules**.

2. Click **Create** in the top right corner.

3. Enter a rule ID, such as `my_rule`.

4. If you want to forward MQTT messages from topic `t/#` to Confluent, enter the following statement in the **SQL Editor**.

   Note: If you want to specify your own SQL syntax, ensure that the `SELECT` section contains all the fields required by the Sink.

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. Click the + **Add Action** button to define the action to be triggered by the rule. From the **Type of Action** dropdown list, select `Confluent Producer`, keep the **Action** dropdown box to the default `Create Action` option, or choose a previously created Confluent Producer action from the **Action** dropdown box. This demonstration creates a new rule and adds it to the rule.

6. Enter the name and description of the Sink in the corresponding text boxes below.

7. In the **Connector** dropdown box, select the `my-confluent` connector you just created. You can also click the button next to the dropdown box to quickly create a new connector in the pop-up box, with the required configuration parameters referring to [Create a Connector](#create-a-connector).

8. Configure the data sending method for the Sink, including:

   - **Kafka Topic**: Enter `testtopic-in`. Starting from EMQX v5.7.2, this field also supports dynamic topics configuration. Refer to [Configure Kafka Dynamic Topics](data-bridge-kafka-reference.md#configure-kafka-dynamic-topics) for details.
   - **Kafka Headers**: Enter metadata or context information related to Kafka messages (optional). The value of the placeholder must be an object. You can choose the encoding type for the header value from the **Kafka Header Value Encod Type** dropdown list. You can also add more key-value pairs by clicking **Add**.
   - **Message Key**: The key of the Kafka message. Enter a string here, which can be a pure string or a string containing placeholders (${var}).
   - **Message Value**: Enter `${payload}` for this example.
   - **Partition Strategy**: Select how the producer distributes messages to Kafka partitions.
   - **Compression**: Specify whether to use compression algorithms to compress/decompress records in Kafka messages.

9. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](delivery.md#fallback-actions) for more details.

10. **Advanced Settings (Optional)**: Refer to [Advanced Configuration](confluent-sink.md#advanced-settings).

11. Click the **Create** button to complete the creation of the Sink. Once created, the page will return to **Create Rule**, and the new Sink will be added to the rule actions.

12. Back on the rule creation page, confirm that the Sink appears in **Action Outputs**, then click **Save**.

## Verify Delivery

1. Start the Confluent consumer on the CLI machine:

   ```bash
   confluent kafka topic consume -b testtopic-in
   ```

2. On the MQTT client machine, publish:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"confluent-001","temperature":25.6}'
   ```

   Confirm a consumed record contains `confluent-001`. Historical records may appear because `-b` reads from the beginning.

## Advanced Settings

Confluent uses Kafka producer controls for partition selection, acknowledgments, retries, batching, and buffering. See the [Kafka reference](data-bridge-kafka-reference.md#producer-parameters) for the shared parameter contract, including the [producer buffer](data-bridge-kafka-reference.md#producer-buffer).

The Confluent connector also exposes **Allow Auto Topic Creation**, **Connect Timeout**, **Start Timeout**, **Health Check Interval**, **Min Metadata Refresh Interval**, **Metadata Request Timeout**, socket send/receive buffer sizes, **No Delay**, and **TCP Keepalive**. Configure these for your cluster and network; pre-create the topic for the tutorial.

**Request Timeout** is independent of retry limits. If it expires after Confluent accepted a batch but before EMQX received the response, the batch can be resent. Increasing throughput by allowing more inflight requests can affect ordering. The shared buffer is finite and can discard older records when full.

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at confluent. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
