---
description: "Send MQTT payloads to an Event Hub through its Kafka endpoint, then consume the record with a Kafka client."
---

# Send MQTT Messages to Azure Event Hubs

Send MQTT payloads to an Event Hub through its Kafka endpoint, then consume the record with a Kafka client.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Prepare an Event Hubs namespace with Kafka support, an Event Hub, and a connection string authorized to send. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

## Set Up Azure Event Hub

To use Azure Event Hub data integration, a Namespace and Event Hub must be set up in the Azure account.  The following links to the official documentation provide details on how to do the setup.

- [Quickstart: Create an event hub using Azure portal](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-create)
- [Quickstart: Stream data with Azure Event Hubs and Apache Kafka](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-quickstart-kafka-enabled-event-hubs?tabs=connection-string)
  - Follow the "Connection String" instructions, as that's what EMQX uses for connecting.
- [Get an Event Hubs connection string](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string)
- [What is Azure Event Hubs for Apache Kafka](https://learn.microsoft.com/en-us/azure/event-hubs/azure-event-hubs-kafka-overview)

## Create a Connector

To create the Azure Event Hubs data integration, you need to create a Connector to connect the Azure Event Hubs Sink to the Azure Event Hubs.

1. Go to the EMQX Dashboard and click on **Integrations** -> **Connectors**.
2. Click **Create** in the top right corner of the page.
3. On the **Create Connector** page, select **Azure Event Hubs** as the Connector type then click **Next**.
4. Enter the name and description of the Connector. The name should be a combination of uppercase and lowercase letters and numbers, for example, `my-azure-event-hubs`.
5. Configure the connection details.
   - **Bootstrap Host**: Enter the hostname of your namespace. The default port is `9093`. Starting in EMQX 6.3.3, the Connector supports IPv6-only broker hostnames and brokers that advertise IPv6 addresses. If you supply an IPv6 literal in `bootstrap_hosts`, enclose it in brackets, for example `[2001:db8::5]:9093`.
   - **IP Family** (`socket_opts.ip_family`): Available starting in EMQX 6.3.3.
     - **Auto** (`auto`, default): For an IP address, use its address family. For a hostname, try IPv4 first and fall back to IPv6 if the IPv4 connection fails.
     - **IPv4** (`ipv4`): Connect over IPv4 only.
     - **IPv6** (`ipv6`): Connect over IPv6 only.
   - **Connection String**: Enter the connection string for your namespace, which can be found in the "Connection string - primary key" of the namespace's Shared access policies. For more details, see [Get an Event Hubs connection string](https://learn.microsoft.com/en-us/azure/event-hubs/event-hubs-get-connection-string).
   - **Enable TLS**: TLS is enabled by default when connecting to Azure Event Hub. For detailed TLS connection options, see [TLS for External Resource Access](../../guides/network/overview.md#tls-for-external-resource-access).
   - **Request Timeout**: Specify how long EMQX waits for a reply from Azure Event Hubs for a pending request. The default is `30` seconds. When the timeout is exceeded, EMQX considers the connection stale and re-establishes it. If this value is too small, Azure Event Hubs may accept a produce request but delay its acknowledgment. EMQX may then resend the accepted batch after reconnecting, resulting in duplicate messages and excessive downstream data volume.
6. Click **Create**. In the **Created Successfully** dialog, click **Back to Connector List**.

Now, Azure Event Hubs should be listed in the connector list (**Integration** -> **Connector**) with a **Connection Status** of **Connected**. Next, you need to create a rule and a Sink to specify the data to be streamed into the Azure Event Hubs.

## Create a Rule with Azure Event Hubs Sink

1. Go to EMQX Dashboard, and click **Integration** -> **Rules**.

2. Click **Create** on the top right corner of the page.

3. Enter, for example, `my_rule` as the rule ID.

4. Enter the following statement in the **SQL Editor** if you want to save the MQTT messages under topic `t/#` to Azure Event Hubs.

   Note: If you want to specify your own SQL syntax, make sure that you have included all fields required by the Sink in the `SELECT` part.

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. Click the **+ Add Action** button to define an action to be triggered by the rule. Select `Azure Event Hubs` from the **Type of Action** dropdown list so that EMQX will send the data processed by the rule to Azure Event Hubs.

   Keep the **Action** dropdown box with the value `Create Action`. Or, you also can select an Azure Event Hubs action previously created. In this demonstration, you create a new Sink and add it to the rule.

6. Enter the name and description for the Sink in the **Name** and **Description** text boxes.

7. Select the `my-azure-event-hubs` you just created from the **Connector** dropdown box. You can also create a new Connector by clicking the button next to the dropdown box. For the configuration parameters, see [Create a Connector](#create-a-connector).

8. Configure the Sink information.
   - **Event Hub Name**: Enter the name of the Event Hub to be used. Starting from EMQX v5.7.2, this field also supports dynamic topics configuration. Refer to [Configure Kafka Dynamic Topics](data-bridge-kafka-reference.md#configure-kafka-dynamic-topics) for details.
   - **Azure Event Hub Headers**: Enter a placeholder to be used as headers that will be added to the messages when being published to Azure Event Hub.
   - **Azure Event Hub Header value encode mode**: Select the value encode mode for the header; optional values are `none` or `json`.
   - **Extra Azure Event Hub headers**: You can click **Add** to provide more key-value pairs for Azure Event Hubs headers.
   - **Message Key**: Event hub message key. Insert a string here, either a plain string or a string containing placeholders (${var}).
   - **Message Value**: Enter `${payload}` for this example.
   - **Partition Strategy**: Specify how the producer dispatches messages to Azure Event Hubs partitions.
     - `random`: Randomly pick a partition for each message.
     - `key_dispatch`: Hash Azure Event Hubs message key to a partition number.
   - **Partitions Limit**: Limits the maximum number of partitions to which a producer can send messages. It is disabled by default, which means the producer can send messages to all partitions.

9. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](delivery.md#fallback-actions) for more details.

10. **Advanced settings (optional)**:  Choose whether to use **sync** or **async** query mode as needed. For details, see [Synchronous and Asynchronous Requests](delivery.md#synchronous-and-asynchronous-requests).

11. Click the **Create** button to complete the Sink configuration. Back on the **Create Rule** page, you will see the new Sink appear under the **Action Outputs** tab.

12. On the **Create Rule** page, verify the configured information and click the **Create** button to generate the rule. The rule you created is shown in the rule list.

## Verify Delivery

1. Start a Kafka consumer for the Event Hub before publishing. Configure its bootstrap address as `<namespace>.servicebus.windows.net:9093`, TLS, SASL/PLAIN, username `$ConnectionString`, and a connection string authorized to listen. The producer's send-only credential is not sufficient for the consumer. Use the [Microsoft Kafka CLI example](https://github.com/Azure/azure-event-hubs-for-kafka/tree/master/quickstart/kafka-cli) to create the client properties file.

2. Run this from a Kafka installation after replacing the bootstrap address and Event Hub name:

   ```bash
   bin/kafka-console-consumer.sh --bootstrap-server '<namespace>.servicebus.windows.net:9093' --consumer.config client.properties --topic '<event-hub-name>'
   ```

3. In a second terminal on the MQTT client machine, publish:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"event-hubs-001","temperature":25.6}'
   ```

   Confirm the Kafka consumer receives `event-hubs-001`.

## Advanced Configuration

### Connector Configuration

| Fields                            | Descriptions                                                 | Recommended Values |
| --------------------------------- | ------------------------------------------------------------ | ------------------ |
| Allow Auto Topic Creation         | (For Producer only) When enabled, EMQX allows automatic creation of a Kafka topic if it doesn’t exist when a client sends a metadata fetch request. | `Disabled`         |
| Connect Timeout                   | The maximum time to wait for TCP connection establishment, which includes the authentication time if enabled. | `5` second         |
| Start Timeout                     | Determines the maximum time interval, in seconds, that the Connector will wait for an auto-started resource to reach a healthy state before responding to resource creation requests. This setting helps ensure that the Sink does not proceed with operations until it verifies that the connected resource, such as a Confluent cluster, is fully operational and ready to handle data transactions. | `5` second         |
| Min Metadata Refresh Interval     | The minimum time interval the client must wait before refreshing Azure Event Hubs Kafka broker and topic metadata. Setting this value too small may increase the load on the Kafka server unnecessarily. | `3` second         |
| Metadata Request Timeout          | The maximum duration to wait when the bridge requests metadata from Kafka. | `5` second         |
| Socket Send / Receive Buffer Size | Manages the size of socket buffers to optimize network transmission performance. | `1` MB            |
| No Delay                          | Choose whether to have the system kernel send the TCP socket immediately or with a delay. Turning on the toggle switch enables "No Delay", allowing the system kernel to send immediately. Otherwise, there might be some delay when the content to be sent is minimal (default 40 milliseconds). | `Enabled`          |
| TCP Keepalive                     | This configuration enables TCP keepalive mechanism for Kafka bridge connections to maintain ongoing connection validity, preventing connection disruptions caused by extended periods of inactivity. The value should be provided as a comma-separated list of three numbers in the format `Idle, Interval, Probes`:<br />Idle: This represents the number of seconds a connection must remain idle before the server initiates keep-alive probes. The default value on Linux is 7200 seconds.<br />Interval: The interval specifies the number of seconds between each TCP keep-alive probe. On Linux, the default is 75 seconds.<br />Probes: This parameter defines the maximum number of TCP keep-alive probes to send before considering the connection as closed if there's no response from the other end. The default on Linux is 9 probes.<br />For example, if you set the value to '240,30,5,' it means that TCP keepalive probes will be sent after 240 seconds of idle time, with subsequent probes sent every 30 seconds. If there are no responses for 5 consecutive probe attempts, the connection will be marked as closed. | `none`             |

### Azure Event Hubs Producer Sink Configuration

| Fields              | Descriptions                                                 | Recommended Values |
| ------------------- | ------------------------------------------------------------ | ------------------ |
| Max Batch Age       | Maximum duration a message can remain in the producer buffer before it is dropped instead of sent to Azure Event Hubs. A batch is dropped only when all its messages have exceeded this duration. This applies to queued messages, including messages buffered while disconnected, and messages awaiting acknowledgment when the connection is lost. Each dropped message is counted in the `dropped.expired` metric. The default `infinity` prevents messages from expiring. Messages can still be dropped if the buffer overflows. | `infinity`         |
| Max Retries         | Maximum number of retries after Azure Event Hubs responds with a retryable error, such as a partition leader change. If the initial attempt and all retries fail, the batch is dropped and each message is counted in the `failed` metric. Only explicit Azure Event Hubs error responses increment the retry count. Resends caused by connection loss do not increment it and are bounded by `max_batch_age`. The default `infinity` permits unlimited retries. | `infinity`         |
| Reconnect Delay     | Delay before the producer attempts to reconnect to Azure Event Hubs after a connection loss. While disconnected, messages continue to accumulate in the buffer, subject to the buffer limits and `max_batch_age`. The default is `2` seconds. | `2` seconds        |
| Max Linger Time     | Maximum duration a per-partition producer waits to accumulate more messages into a larger batch. This option applies to all buffer modes. The default `0` means no wait and optimizes messaging latency. If a small delay is acceptable, configuring one can reduce the number of requests sent to Azure Event Hubs. The wait ends early when a full batch accumulates. When messages are buffered on disk, the wait occurs before the batch is written to the buffer; configure at least `5ms` to reduce disk IOPS. | `0` milliseconds   |
| Max Linger Bytes    | Maximum number of bytes a per-partition producer accumulates before it stops waiting and sends the batch. | `10` MB            |

For the producer buffer, acknowledgment, and partition controls, see [Kafka integration settings](data-bridge-kafka-reference.md).

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at azure-event-hubs. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
