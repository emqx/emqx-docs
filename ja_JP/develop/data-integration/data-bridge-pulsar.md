---
description: "Write messages from t/# to persistent://public/default/my-topic, then consume a record from Pulsar."
---

# Send MQTT Messages to Apache Pulsar

Write messages from `t/#` to `persistent://public/default/my-topic`, then consume a record from Pulsar.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Prepare a Pulsar service, its authentication details, and permission to produce to the target topic. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

## Prepare Apache Pulsar

Prepare a Pulsar deployment and create the destination topic before configuring EMQX.

### Install Pulsar

Run Pulsar in Docker.

```bash
docker run --rm -it -p 127.0.0.1:6650:6650 --name pulsar apachepulsar/pulsar:2.11.0 bin/pulsar standalone -nfw -nss
```

Refer to the [Quick Start section in Pulsar Documentation](https://pulsar.apache.org/docs/2.11.x/getting-started-home/) for detailed operation steps.

### Create Pulsar Topic

Relevant Pulsar topics should be created before creating the data integration in EMQX. Use the commands below to create a topic called `my-topic` in Pulsar under the `public` tenant, `default` namespace, with 1 partition.

```bash
docker exec -it pulsar bin/pulsar-admin topics create-partitioned-topic persistent://public/default/my-topic -p 1
```

## Create a Connector

The following steps assume that you run both EMQX and Pulsar on the local machine. If you have Pulsar and EMQX running remotely, adjust the settings accordingly.

1. Enter the EMQX Dashboard and click **Integration** -> **Connectors**.
2. Click **Create** in the top right corner of the page.
3. On the **Create Connector** page, select **Pulsar** and then click **Next**.
4. In the **Configuration** step, configure the following information:
   - Enter the connector name, which should be a combination of upper and lower case letters and numbers, for example: `my_pulsar`.
   - **Bridge Role**: `Producer` is selected by default.
   - Configure the information for connecting to the Pulsar server and message writing:
     - **Servers**: Enter `pulsar://localhost:6650` for the **Servers**. If you have Pulsar and EMQX running remotely, adjust the settings accordingly.
     - **Authentication**: Select the authentication method: `none`, `Basic auth`, or `token`. For `Basic auth`, EMQX joins `Username` and `Password` with `:` to make the authentication string.
     - **Enable TLS**: If you want to establish an encrypted connection, click the toggle switch. For more information about TLS connection, see [TLS for External Resource Access](https://docs.emqx.com/en/emqx/latest/guides/network/overview.html#tls-for-external-resource-access).
5. Advanced settings (optional): See [Advanced Configurations](data-bridge-pulsar.md#producer-settings).
6. Before clicking **Create**, you can click **Test Connectivity** to test if the connector can connect to the Pulsar server.
7. Click the **Create** button at the bottom to complete the creation of the connector. In the pop-up dialog, you can click **Back to Connector List** or click **Create Rule** to continue creating rules and Sink to specify the data to be forwarded to Pulsar. For detailed steps, see [Create a Rule with Pulsar Sink](#create-a-rule-with-pulsar-sink).

## Create a Rule with Pulsar Sink

1. Go to EMQX Dashboard, and click **Integration** -> **Rules**.

2. Click **Create** on the top right corner of the page.

3. Enter a rule ID, for example, `my_rule`.

4. Enter the following statement in the **SQL Editor** if you want to save the MQTT messages under topic `t/#` to Pulsar.

   Note: If you want to specify your own SQL syntax, make sure that you have included all fields required by the Sink in the `SELECT` part.

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. Click the **+ Add Action** button to define an action that will be triggered by the rule. With this action, EMQX sends the data processed by the rule to Pulsar.

6. Select `Pulsar` from the **Action Type** dropdown list.

7. Keep the **Action** dropdown with the default `Create Action` value. You can also select a Sink if you have created one. This demonstration will create a new Sink.

8. Enter a name for the Sink. The name should be a combination of upper/lower case letters and numbers.

9. Select the `my_pulsar` just created from the **Connector** dropdown box. You can also create a new Connector by clicking the button next to the dropdown box. For the configuration parameters, see [Create a Connector](#create-a-connector).

10. Configure the following options for the Sink:

    - **Pulsar Topic Name**: Enter `persistent://public/default/my-topic`, the pulsar topic you created before. Note: Variables are not supported here.
    - **Partition Strategy**: Select the way for the producer to dispatch messages to Pulsar partitions: `random`, `roundrobin`, or `key_dispatch`.
    - **Compression**: Specify whether or not to use compression algorithms and which algorithms are used to compress/decompress the records in a Pulsar message. The optional values are: `no_compression`, `snappy`, or `zlib`.
    - **Retention Period**: How long EMQX buffers messages while disconnected from Pulsar. The 6.3.1 default is `infinity`. This does not configure Pulsar topic retention.

    - **Message Key**: Pulsar message key. Insert a string here, either a plain string or a string containing placeholders (${var}).
    - **Message Value**: Enter `${payload}` to send the MQTT payload.

11. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](delivery.md#fallback-actions) for more details.

12. **Advanced settings (optional)**: See [Advanced Configurations](data-bridge-pulsar.md#producer-settings).

13. Before clicking **Create**, you can click **Test Connectivity** to test that the Connector can connect to the Pulsar server.

14. Click the **Create** button to complete the Sink configuration. A new Sink will be added to the **Action Outputs.**

15. Back on the **Create Rule** page, verify the configured information. Click the **Create** button to generate the rule.

## Verify Delivery

1. In a terminal on the Docker host, start the consumer **before** publishing:

   ```bash
   docker exec -it pulsar bin/pulsar-client consume -n 0 -s emqx-docs-check persistent://public/default/my-topic
   ```

2. In another terminal on the MQTT client machine, publish:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"pulsar-001","temperature":25.6}'
   ```

   Confirm the consumer prints `pulsar-001` in the message content. Stop the consumer with Ctrl+C.

## Producer Settings

Starting in EMQX 6.3.3, the Pulsar Connector uses `resource_opts.health_check_timeout` for its internal health-check call. The default is 10 seconds.

The following resource options control the check schedule and startup wait.

| Configuration key | Applies to | Description | Default |
| --- | --- | --- | --- |
| `resource_opts.health_check_interval` | Connector and Sink | Time between health checks. | `15s` |
| `resource_opts.start_timeout` | Connector | Maximum time to wait for the Connector to become healthy at startup. | `5s` |

| Parameter | Meaning | Default |
| --- | --- | --- |
| `batch_size` | Maximum number of individual requests to batch in a Pulsar message. | `100` |
| `buffer` | Configure producer message buffer. Tell Pulsar producer how to buffer messages when EMQX has more messages to send than Pulsar can keep up, or when Pulsar is down. | `—` |
| `compression` | Compression method. | `no_compression` |
| `max_batch_bytes` | Maximum bytes to collect in a Pulsar message batch. Allow room for Pulsar encoding overhead within your broker's message size limit. When a single message is over the limit, it is still sent (as a single element batch). | `900KB` |
| `max_inflight` | The maximum number of message batches that the producer can send to each partition before it must wait for a receipt. Setting a higher number can enhance throughput. | `10` |
| `message` | Template to render a Pulsar message. | `—` |
| `pulsar_topic` | Pulsar topic name | `—` |
| `retention_period` | The amount of time messages will be buffered while there is no connection to the Pulsar broker. Longer times mean that more memory/disk will be used | `infinity` |
| `send_buffer` | Fine tune the socket send buffer. The default value is tuned for high throughput. | `1MB` |
| `strategy` | Partition strategy is to tell the producer how to dispatch messages to Pulsar partitions. random : Randomly pick a partition for each message. roundrobin : Pick each available producer in turn for each message. key_dispatch : Hash Pulsar message key of the first message in a batch to a partition number. | `random` |
| `resource_opts.query_mode` | Use `async` for asynchronous requests or `sync` to wait for a Pulsar receipt. | `async` |
| `sync_timeout` | Maximum wait time for receiving a receipt from Pulsar when publishing synchronously. | `3s` |

| Parameter | Meaning | Default |
| --- | --- | --- |
| `memory_overload_protection` | Applicable when buffer mode is set to memory EMQX will drop old buffered messages under high memory pressure. The high memory threshold is defined in config sysmon.os.sysmem_high_watermark . NOTE: This config only works on Linux. | `false` |
| `mode` | Message buffer mode. memory : Buffer all messages in memory. The messages will be lost in case of EMQX node restart disk : Buffer all messages on disk. The messages on disk are able to survive EMQX node restart. hybrid : Buffer message in memory first, when up to certain limit (see segment_bytes config for more information), then start offloading messages to disk, Like memory mode, the messages will be lost in case of EMQX node restart. | `memory` |
| `per_partition_limit` | Number of bytes allowed to buffer for each Pulsar partition. When this limit is exceeded, old messages will be dropped in a trade for credits for new messages to be buffered. | `256MB` |
| `segment_bytes` | Applicable when buffer mode is set to disk or hybrid . This value is to specify the size of each on-disk buffer file. | `100MB` |

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at pulsar. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
